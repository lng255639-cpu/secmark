;;;; =====================================================================
;;;; SECMARK.lsp  剖面標示 (橫 / 直 / 斜 皆可)
;;;;
;;;; 載入: APPLOAD 選本檔, 或把本檔拖進 AutoCAD 視窗
;;;;
;;;; 版本: AutoCAD 2021 以後  -> SECMARK.lsp      (UTF-8 編碼)
;;;;       AutoCAD 2020 以前  -> SECMARK_big5.lsp (Big5 編碼, 內容相同)
;;;;       編碼放錯會出現中文亂碼, 程式本身 AutoCAD 2000 以後都能跑
;;;;
;;;; 指令:
;;;;   SEC     畫剖面標示
;;;;           1. 選一條現有的 LINE / PLINE 當剖切線, 或按 Enter 改點兩點
;;;;           2. 移動游標, 箭頭會即時預覽, 在要「看過去」的那一側點一下
;;;;           3. 輸入編號 (Enter = 預設, 每次自動 +1: A->B->C, 1->2, A1->A2)
;;;;           兩端各產生一組: 短邊 + 箭桿 + 半邊三角箭頭 + 編號文字
;;;;   SECSET  設定 (字高 / 箭頭倍數 / 短邊方向 / 箭頭填實 / 文字方向 / 是否刪原線)
;;;;
;;;; 單一標示的樣子 (剖切線為水平, 往下看, 左端):
;;;;
;;;;      P ┌──────      <- 短邊 (沿剖切線, 預設往內)
;;;;        │  A         <- 編號 (跟短邊同一側, 落在短邊與箭桿的角裡)
;;;;       ◥│           <- 半邊三角箭頭 (在編號的另一側), 尖端指向觀看方向
;;;;
;;;; 短邊改「往外」時, 編號跟著到外側, 箭頭換到內側 (整組鏡射)
;;;;
;;;; 大小全部依「字高 H」等比例, 比例在下面「可調整參數」改
;;;; =====================================================================

;;; ---------------- 可調整參數 ----------------
(setq sec:lay-line "SEC-MARK"   ; 線/箭頭圖層, 設 nil = 畫在目前圖層
      sec:col-line 2            ; 線圖層顏色 (2 = 黃)
      sec:lay-text "SEC-TEXT"   ; 文字圖層, 設 nil = 畫在目前圖層
      sec:col-text 3            ; 文字圖層顏色 (3 = 綠)
      sec:k-shaft  1.4          ; 箭桿長     = H x 1.4
      sec:k-stub   1.0          ; 短邊最短長 = H x 1.0 (往內時會自動加長包住文字)
      sec:k-ahl    0.7          ; 箭頭長     = H x 0.7  (再乘 SECSET 的箭頭倍數)
      sec:k-ahw    0.35         ; 箭頭寬     = H x 0.35 (再乘 SECSET 的箭頭倍數)
      sec:k-gap    0.3          ; 文字與箭桿間距 = H x 0.3
)
;;; 第一次執行時的預設 (之後用 SECSET 切換)
(if (not *SEC:STUB*) (setq *SEC:STUB* "I"))   ; 短邊 I=往內 O=往外 N=不要
(if (not *SEC:FILL*) (setq *SEC:FILL* "N"))   ; 箭頭填實 Y/N
(if (not *SEC:AS*)   (setq *SEC:AS*   1.0))   ; 箭頭倍數 (1.0 = 原大小)
(if (not *SEC:TROT*) (setq *SEC:TROT* "U"))   ; 文字 U=永遠水平 A=沿剖切線
(if (not *SEC:DEL*)  (setq *SEC:DEL*  "Y"))   ; 選現有線時, 畫完刪掉原線 Y/N
(if (not *SEC:LBL*)  (setq *SEC:LBL*  "A"))   ; 下一個編號

;;; ---------------- 向量小工具 (2D) ----------------
(defun sec:2d  (p)   (list (car p) (cadr p)))
(defun sec:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun sec:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun sec:mul (v k) (list (* (car v) k) (* (cadr v) k)))
(defun sec:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun sec:unit (v / d)
  (setq d (sqrt (sec:dot v v)))
  (if (> d 1e-10) (list (/ (car v) d) (/ (cadr v) d))))
(defun sec:norm (a)
  (while (< a 0.0) (setq a (+ a pi pi)))
  (while (>= a (+ pi pi)) (setq a (- a pi pi)))
  a)

;;; ---------------- 圖層 / 圖元 ----------------
(defun sec:lay (name col)
  (cond
    ((or (null name) (= name "")) (getvar "CLAYER"))
    (T
     (if (not (tblsearch "LAYER" name))
       (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                      '(100 . "AcDbLayerTableRecord") (cons 2 name)
                      '(70 . 0) (cons 62 col) '(6 . "Continuous"))))
     name)))

(defun sec:pline (pts closed lay z)
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
            '(100 . "AcDbPolyline") (cons 90 (length pts))
            (cons 70 (if closed 1 0)) (cons 38 z))
      (mapcar '(lambda (p) (cons 10 p)) pts))))

(defun sec:solid (pts lay z / a b c)
  (setq a (append (car pts) (list z))
        b (append (cadr pts) (list z))
        c (append (caddr pts) (list z)))
  (entmakex (list '(0 . "SOLID") (cons 8 lay)
                  (cons 10 a) (cons 11 b) (cons 12 c) (cons 13 c))))

(defun sec:wf (/ st)
  (setq st (tblsearch "STYLE" (getvar "TEXTSTYLE")))
  (if (and st (cdr (assoc 41 st)) (> (cdr (assoc 41 st)) 0))
    (cdr (assoc 41 st))
    1.0))

(defun sec:text (str pt h rot lay z / p)
  (setq p (append pt (list z)))
  (entmakex (list '(0 . "TEXT") (cons 8 lay) (cons 10 p) (cons 40 h)
                  (cons 1 str) (cons 50 rot) (cons 41 (sec:wf))
                  (cons 7 (getvar "TEXTSTYLE"))
                  '(72 . 1) (cons 11 p) '(73 . 2))))   ; 正中 (MC)

;;; ---------------- 幾何計算 ----------------
;;; P   : 端點 (WCS 2D)
;;; out : 沿剖切線往外的單位向量,  inn : 往內 (= -out)
;;; n   : 觀看方向單位向量 (垂直剖切線)
;;; 規則: 短邊 + 文字 放同一側 (像 ┌A), 三角箭頭放另一側
;;;       短邊往內/不要 -> 文字在內側;  短邊往外 -> 文字在外側
;;; 回傳 (主線點列  箭頭三點  文字中心  文字寬)
(defun sec:calc (P out inn n H lbl rot / L AL AW G ts bs tip B W tb tw ex ey he S pl tc)
  (setq ts  (if (= *SEC:STUB* "O") out inn)   ; 文字/短邊 那一側
        bs  (sec:mul ts -1.0)                 ; 箭頭那一側
        AL  (* H sec:k-ahl *SEC:AS*)
        AW  (* H sec:k-ahw *SEC:AS*)
        ;; 箭頭放很大時, 箭桿跟著加長 (至少留 0.7H 的桿)
        L   (max (* H sec:k-shaft) (+ AL (* 0.7 H)))
        G   (* H sec:k-gap)
        tip (sec:add P (sec:mul n L))
        B   (sec:add tip (sec:mul n (- AL)))
        W   (sec:add B (sec:mul bs AW))
        tb  (textbox (list (cons 1 lbl) (cons 40 H)
                           (cons 7 (getvar "TEXTSTYLE")) (cons 41 (sec:wf))))
        tw  (if tb (- (car (cadr tb)) (car (car tb))) (* 0.8 H (strlen lbl)))
        ex  (list (cos rot) (sin rot))
        ey  (list (- (sin rot)) (cos rot))
        ;; 文字框在「文字側方向」上的半寬
        he  (+ (* 0.5 tw (abs (sec:dot ts ex))) (* 0.5 H (abs (sec:dot ts ey))))
        tc  (sec:add (sec:add P (sec:mul n (* 0.5 L))) (sec:mul ts (+ G he)))
        ;; 短邊長: 至少 H x k-stub, 並包住文字
        S   (max (* H sec:k-stub) (+ G G (* 2.0 he))))
  (setq pl (if (= *SEC:STUB* "N")
             (list P tip)
             (list (sec:add P (sec:mul ts S)) P tip)))
  (list pl (list tip B W) tc tw))

;;; 文字角度: U = 跟目前 UCS 的水平,  A = 沿剖切線 (自動翻正, 不倒著讀)
(defun sec:rot (u / base a rel)
  (setq base (angle '(0.0 0.0) (sec:2d (trans '(1.0 0.0 0.0) 1 0 T))))
  (if (= *SEC:TROT* "A")
    (progn
      (setq a   (angle '(0.0 0.0) u)
            rel (sec:norm (- a base)))
      (if (and (> rel (+ (* 0.5 pi) 1e-6)) (<= rel (+ (* 1.5 pi) 1e-6)))
        (sec:norm (+ a pi))
        (sec:norm a)))
    (sec:norm base)))

;;; 依游標位置判斷在剖切線哪一側, 回傳觀看方向 n (或 nil = 在線上)
(defun sec:side (p u pt / cr)
  (setq cr (- (* (car u) (- (cadr pt) (cadr p)))
              (* (cadr u) (- (car pt) (car p)))))
  (cond ((> cr 1e-9)  (list (- (cadr u)) (car u)))
        ((< cr -1e-9) (list (cadr u) (- (car u))))))

;;; 兩端的幾何
(defun sec:both (p1 p2 n H lbl / u rot neg)
  (setq u   (sec:unit (sec:sub p2 p1))
        neg (sec:mul u -1.0)
        rot (sec:rot u))
  (list (sec:calc p1 neg u n H lbl rot)      ; 起點: 外 = -u, 內 = +u
        (sec:calc p2 u neg n H lbl rot)      ; 終點: 外 = +u, 內 = -u
        rot))

;;; 真正畫出來. p1 p2 為 WCS 點, n 為觀看方向
(defun sec:make (p1 p2 n lbl / H z gs rot layL layT)
  (setq H    *SEC:H*
        z    (if (caddr p1) (caddr p1) 0.0)
        gs   (sec:both (sec:2d p1) (sec:2d p2) n H lbl)
        rot  (caddr gs)
        layL (sec:lay sec:lay-line sec:col-line)
        layT (sec:lay sec:lay-text sec:col-text))
  (foreach g (list (car gs) (cadr gs))
    (sec:pline (car g) nil layL z)
    (if (= *SEC:FILL* "Y")
      (sec:solid (cadr g) layL z)
      (sec:pline (cadr g) T layL z))
    (sec:text lbl (caddr g) H rot layT z))
  (princ))

;;; ---------------- 預覽 ----------------
(defun sec:segs (pts closed / r)
  (while (cadr pts)
    (setq r (cons (list (car pts) (cadr pts)) r) pts (cdr pts)))
  (if (and closed (cdr r))
    (setq r (cons (list (cadr (car r)) (car (car (reverse r)))) r)))
  r)

(defun sec:pv (p1 p2 n lbl z / gs v ex ey hw hh c rot)
  (setq gs  (sec:both (sec:2d p1) (sec:2d p2) n *SEC:H* lbl)
        rot (caddr gs)
        ex  (list (cos rot) (sin rot))
        ey  (list (- (sin rot)) (cos rot))
        v   nil)
  (foreach g (list (car gs) (cadr gs))
    (setq hw (* 0.5 (cadddr g)) hh (* 0.5 *SEC:H*) c (caddr g))
    (foreach s (append (sec:segs (car g) nil)
                       (sec:segs (cadr g) T))
      (setq v (append v (list 2 (sec:ucs (car s) z) (sec:ucs (cadr s) z)))))
    ;; 文字位置框
    (foreach s (sec:segs
                 (list (sec:add c (sec:add (sec:mul ex (- hw)) (sec:mul ey (- hh))))
                       (sec:add c (sec:add (sec:mul ex hw) (sec:mul ey (- hh))))
                       (sec:add c (sec:add (sec:mul ex hw) (sec:mul ey hh)))
                       (sec:add c (sec:add (sec:mul ex (- hw)) (sec:mul ey hh))))
                 T)
      (setq v (append v (list 3 (sec:ucs (car s) z) (sec:ucs (cadr s) z))))))
  v)

(defun sec:ucs (p z) (trans (list (car p) (cadr p) z) 0 1))

;;; 游標拖曳選方向. 回傳 n 或 nil (取消)
(defun sec:pickside (p1 p2 lbl / u z gr n res done)
  (setq u (sec:unit (sec:sub (sec:2d p2) (sec:2d p1)))
        z (if (caddr p1) (caddr p1) 0.0))
  (princ "\n移動游標到要「看過去」的那一側, 點一下確定 <Enter/右鍵 取消>: ")
  (while (not done)
    (setq gr (grread T 15 0))
    (cond
      ((= (car gr) 5)
       (redraw)
       (grvecs (list 8 (sec:ucs p1 z) (sec:ucs p2 z)))
       (if (setq n (sec:side (sec:2d p1) u (sec:2d (trans (cadr gr) 1 0))))
         (grvecs (sec:pv p1 p2 n lbl z))))
      ((= (car gr) 3)
       (if (setq n (sec:side (sec:2d p1) u (sec:2d (trans (cadr gr) 1 0))))
         (setq res n done T)
         (princ "\n點在剖切線上了, 請點旁邊。")))
      ((or (member (car gr) '(11 25))
           (and (= (car gr) 2) (member (cadr gr) '(13 32))))
       (setq done T))))
  (redraw)
  res)

;;; ---------------- 設定 ----------------
(defun sec:defh (/ s)
  (setq s (getvar "DIMSCALE"))
  (* (getvar "DIMTXT") (if (> s 0) s 1.0)))

(defun sec:askh (/ d h)
  (setq d (if *SEC:H* *SEC:H* (sec:defh)))
  (initget 6)
  (setq h (getdist (strcat "\n剖面標示字高 <" (rtos d 2 2) ">: ")))
  (setq *SEC:H* (if h h d)))

(defun sec:nm (k lst) (cdr (assoc k lst)))

(defun sec:aska (/ a)
  (initget 6)
  (setq a (getreal (strcat "\n箭頭倍數 (1 = 原大小, 1.5 = 放大一半) <" (rtos *SEC:AS* 2 2) ">: ")))
  (if a (setq *SEC:AS* a)))

(defun sec:setup (/ k)
  (if (not *SEC:H*) (sec:askh))
  (while
    (progn
      (initget "H A I F T D")
      (setq k (getkword
                (strcat "\n設定 [字高(H)=" (rtos *SEC:H* 2 2)
                        "/箭頭倍數(A)=" (rtos *SEC:AS* 2 2)
                        "/短邊(I)=" (sec:nm *SEC:STUB* '(("I" . "往內") ("O" . "往外") ("N" . "不要")))
                        "/箭頭填實(F)=" (sec:nm *SEC:FILL* '(("Y" . "是") ("N" . "否")))
                        "/文字(T)=" (sec:nm *SEC:TROT* '(("U" . "水平") ("A" . "沿線")))
                        "/刪原線(D)=" (sec:nm *SEC:DEL* '(("Y" . "是") ("N" . "否")))
                        "] <結束>: "))))
    (cond
      ((= k "H") (sec:askh))
      ((= k "A") (sec:aska))
      ((= k "I") (setq *SEC:STUB* (cond ((= *SEC:STUB* "I") "O") ((= *SEC:STUB* "O") "N") (T "I"))))
      ((= k "F") (setq *SEC:FILL* (if (= *SEC:FILL* "Y") "N" "Y")))
      ((= k "T") (setq *SEC:TROT* (if (= *SEC:TROT* "U") "A" "U")))
      ((= k "D") (setq *SEC:DEL* (if (= *SEC:DEL* "Y") "N" "Y")))))
  (princ))

;;; 編號 +1: A->B, Z->AA, 1->2, A1->A2
(defun sec:next (s / i n)
  (setq n (strlen s) i n)
  (while (and (> i 0) (wcmatch (substr s i 1) "#")) (setq i (1- i)))
  (cond
    ((= n 0) "A")
    ((< i n) (strcat (substr s 1 i) (itoa (1+ (atoi (substr s (1+ i)))))))
    ((wcmatch (substr s n 1) "[A-Y],[a-y]")
     (strcat (substr s 1 (1- n)) (chr (1+ (ascii (substr s n 1))))))
    ((= (substr s n 1) "Z") (strcat (substr s 1 (1- n)) "AA"))
    ((= (substr s n 1) "z") (strcat (substr s 1 (1- n)) "aa"))
    (T s)))

;;; 取 LINE / LWPOLYLINE / POLYLINE 的頭尾點 (WCS)
(defun sec:ends (e / ed typ pts el)
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE") (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))))
    ((= typ "LWPOLYLINE")
     (setq el  (cdr (assoc 38 ed))
           pts nil)
     (foreach x ed (if (= (car x) 10) (setq pts (cons (cdr x) pts))))
     (setq pts (reverse pts))
     (if (not el) (setq el 0.0))
     (list (trans (list (car (car pts)) (cadr (car pts)) el) e 0)
           (trans (list (car (last pts)) (cadr (last pts)) el) e 0)))
    ((= typ "POLYLINE")
     (setq e (entnext e) pts nil)
     (while (and e (= (cdr (assoc 0 (setq ed (entget e)))) "VERTEX"))
       (setq pts (cons (cdr (assoc 10 ed)) pts) e (entnext e)))
     (setq pts (reverse pts))
     (list (car pts) (last pts)))))

;;; ---------------- 主指令 ----------------
(defun c:SEC (/ *error* oce sel ent p1 p2 n lbl go)
  (defun *error* (msg)
    (redraw)
    ;; AutoCAD 2015+ 在 *error* 裡要用 command-s, 舊版沒有就用 command
    (if command-s (command-s "_.UNDO" "_END") (command "_.UNDO" "_END"))
    (if oce (setvar "CMDECHO" oce))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*取消*")))
      (princ (strcat "\n錯誤: " msg)))
    (princ))
  (setq oce (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "_.UNDO" "_BEGIN")
  (if (not *SEC:H*) (sec:askh))
  (setq go T)
  ;; 1. 剖切線
  (while (and go (not p2))
    (setvar "ERRNO" 0)
    (initget "P S")
    (setq sel (entsel "\n選剖切線 (LINE/PLINE) 或 [兩點(P)/設定(S)] <兩點>: "))
    (cond
      ((= sel "S") (sec:setup))
      ((and (null sel) (= (getvar "ERRNO") 7)) (princ "\n沒選到東西。"))
      ((or (null sel) (= sel "P"))
       (if (and (setq p1 (getpoint "\n剖切線第一點: "))
                (setq p2 (getpoint p1 "\n剖切線第二點: ")))
         (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
         (setq go nil p2 nil)))
      ((wcmatch (cdr (assoc 0 (entget (car sel)))) "LINE,LWPOLYLINE,POLYLINE")
       (setq ent (car sel) p1 (sec:ends ent) p2 (cadr p1) p1 (car p1)))
      (T (princ "\n請選 LINE 或 PLINE。")))
    (if (and go p2 (< (distance (sec:2d p1) (sec:2d p2)) 1e-8))
      (progn (princ "\n線長為 0。") (setq p1 nil p2 nil ent nil))))
  ;; 2. 方向  3. 編號  4. 畫
  (if (and go p2 (setq n (sec:pickside p1 p2 *SEC:LBL*)))
    (progn
      (setq lbl (getstring T (strcat "\n剖面編號 <" *SEC:LBL* ">: ")))
      (if (= lbl "") (setq lbl *SEC:LBL*))
      (sec:make p1 p2 n lbl)
      (if (and ent (= *SEC:DEL* "Y")) (entdel ent))
      (setq *SEC:LBL* (sec:next lbl))
      (princ (strcat "\n完成剖面 " lbl "。下一個預設: " *SEC:LBL*))))
  (command "_.UNDO" "_END")
  (setvar "CMDECHO" oce)
  (princ))

(defun c:SECSET () (sec:setup))

(princ "\nSECMARK 已載入. 指令: SEC = 畫剖面標示, SECSET = 設定")
(princ)
