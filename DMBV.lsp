;;; ===================================================================
;;; DMBV.lsp  -  Tu dong lap DANH MUC BAN VE (ZWCAD / AutoCAD)
;;; Lenh: DMBV
;;;   1. Hop thoai thiet lap (luu thong so lan truoc, nut Ve mac dinh)
;;;      - Chon < : pick ATT / TEXT / MTEXT so thu tu (so hieu) tren 1 khung
;;;      - Chon vung < : quet vung chu ten ban ve tren 1 khung
;;;      - Kho + ty le cua khung danh muc
;;;   2. Quet vung ban ve -> Enter xac nhan
;;;   3. Kiem tra STT (thieu, trung, sai thu tu) -> hoi danh lai
;;;   4. Chon diem dat -> tao khung danh muc (sao tu khung cua ban ve) + bang
;;; Chu TCVN3 (ABC) duoc tu nhan va chuyen sang Unicode.
;;; ===================================================================

(vl-load-com)
(setq *dm-pfx* "" *dm-noskip* nil)   ; *dm-pfx* "G" = huong sap xep cua DMBVGOP

;;; ------------------------------------------------------------------
;;; Cau hinh
;;; ------------------------------------------------------------------
(defun dm:default-cfg ()
  (list
    (cons "VER" 5)
    (cons "BLK" "KHUNG LAM VIEC")      ; ten block khung, cho phep * va dau phay
    (cons "TAGSO" "SO")                ; attribute so hieu mac dinh (khi chua co mau)
    (cons "BOQUA" "0000")              ; so hieu cua khung bo qua (khung danh muc)
    (cons "UPM" 0.0)                   ; don vi block / 1 mm giay (0 = hoi khi chay)
    (cons "CHIATL" 1)                  ; 1 = chia kich thuoc cho ty le block
    (cons "UUTIEN" 0)                  ; 0 = theo cot, 1 = theo hang
    (cons "DOC" 0)                     ; 0 = tren xuong, 1 = duoi len
    (cons "NGANG" 0)                   ; 0 = trai sang phai, 1 = phai sang trai
    (cons "GUUTIEN" 0)                 ; huong gop bang (DMBVGOP)
    (cons "GDOC" 0)
    (cons "GNGANG" 0)
    (cons "STTCHUNG" 1)                ; 1 = STT bang chay chung
    (cons "SOCHUSO" 2)                 ; so chu so (01)
    ;; khung danh muc moi
    (cons "KHO" "A3")
    (cons "TYLE" 100.0)                ; ty le 1:100 -> 1 mm giay = 100 don vi
    (cons "TENDM" "DANH M\\U+1EE4C B\\U+1EA2N V\\U+1EBC")
    (cons "SODM" "DMBV:01")            ; so hieu khung danh muc dau tien
    (cons "HMDM" "PH\\U+1EA6N DANH M\\U+1EE4C B\\U+1EA2N V\\U+1EBC")
    (cons "LT1" "DM")                  ; lenh tat cua DMBV
    (cons "LT2" "DMG")                 ; lenh tat cua DMBVGOP
    (cons "XEPKHUNG" 0)                ; 0 = xep khung ngang, 1 = xep doc (sat nhau)
    ;; bang, don vi mm tren giay
    (cons "HHEAD" 10.12)
    (cons "HROW" 7.35)
    (cons "HTEXT" 3.0)
    (cons "HTITLE" 6.0)
    (cons "W1" 9.99)
    (cons "W2" 21.56)
    (cons "W3" 116.88)
    (cons "W4" 15.19)
    (cons "GAP" 14.13)
    (cons "LETRAI" 20.0)
    (cons "LETREN" 16.0)
    (cons "LEDUOI" 10.0)
    (cons "LEPHAI" 50.0)               ; phan khung ten ben phai
    (cons "STYLE" "Thang - Tieu De")
    (cons "LYTEXT" "G-Text")
    (cons "LYVIEN" "G-Thay")
    (cons "LYKE" "G-Nho")
    ;; mau khung: (ten-block vung-ten nguon-so)
    ;;   vung-ten = (x1 y1 x2 y2) toa do trong block
    ;;   nguon-so = ("ATT" tag) hoac ("BOX" x1 y1 x2 y2)
    (cons "MAU" (list (list "KHUNG LAM VIEC" (list 38405.0 -17600.0 42956.0 -15900.0) (list "ATT" "SO"))))
  )
)

(defun dm:cfgfile (/ d)
  (setq d (getenv "APPDATA"))
  (if (not d) (setq d (getvar "TEMPPREFIX")))
  (if (/= (substr d (strlen d)) "\\") (setq d (strcat d "\\")))
  (strcat d "DMBV.cfg")
)

(defun dm:get (k) (cdr (assoc k *dm-cfg*)))
(defun dm:set (k v)
  (if (assoc k *dm-cfg*)
    (setq *dm-cfg* (subst (cons k v) (assoc k *dm-cfg*) *dm-cfg*))
    (setq *dm-cfg* (append *dm-cfg* (list (cons k v))))
  )
)

(defun dm:load-cfg (/ f s l data def)
  (setq def (dm:default-cfg) data nil)
  (if (and (findfile (dm:cfgfile)) (setq f (open (dm:cfgfile) "r")))
    (progn
      (setq s "")
      (while (setq l (read-line f)) (setq s (strcat s l " ")))
      (close f)
      (setq data (vl-catch-all-apply 'read (list s)))
      (if (or (vl-catch-all-error-p data) (not (listp data))) (setq data nil))
    )
  )
  ;; cau hinh ban cu: chi giu cac thong so khong doi y nghia
  (if (/= 5 (cdr (assoc "VER" data)))
    (setq data (vl-remove-if-not
                 '(lambda (p) (member (car p) '("BLK" "TAGSO" "BOQUA" "UPM" "CHIATL" "UUTIEN" "DOC" "NGANG"
                                                "STTCHUNG" "SOCHUSO" "STYLE" "LYTEXT" "LYVIEN" "LYKE" "MAU"
                                                "KHO" "TYLE" "TENDM" "XEPKHUNG" "GUUTIEN" "GDOC" "GNGANG"
                                                "HHEAD" "HROW" "HTEXT" "HTITLE" "W1" "W2" "W3" "W4" "GAP"
                                                "LETRAI" "LETREN" "LEDUOI" "LEPHAI" "LT1" "LT2")))
                 data)))
  ;; chi lay khoa co trong mac dinh va dung kieu du lieu
  (setq *dm-cfg*
    (mapcar '(lambda (p / q)
               (setq q (assoc (car p) data))
               (if (and q (= (type (cdr q)) (type (cdr p)))) q p))
            def))
)

(defun dm:save-cfg (/ f)
  (if (setq f (open (dm:cfgfile) "w"))
    (progn (prin1 *dm-cfg* f) (close f))
  )
)

;;; ------------------------------------------------------------------
;;; Tien ich
;;; ------------------------------------------------------------------
(defun dm:trim (s) (if s (vl-string-trim " \t" s) ""))

(defun dm:split (s sep / p r)
  (while (setq p (vl-string-search sep s))
    (setq r (cons (dm:trim (substr s 1 p)) r) s (substr s (+ p 1 (strlen sep))))
  )
  (reverse (cons (dm:trim s) r))
)

(defun dm:hex4 (n / s d)
  (setq s "")
  (repeat 4
    (setq d (rem n 16) s (strcat (substr "0123456789ABCDEF" (1+ d) 1) s) n (/ n 16))
  )
  s
)

(defun dm:hexval (s / n c)
  (setq n 0)
  (foreach c (vl-string->list (strcase s))
    (setq n (+ (* n 16) (if (>= c 65) (- c 55) (- c 48))))
  )
  n
)

(defun dm:pad (n w / s)
  (setq s (itoa n))
  (while (< (strlen s) w) (setq s (strcat "0" s)))
  s
)

(defun dm:norm (s / r)
  ;; chuan hoa de so sanh: ky tu > 127 thanh \U+XXXX, chu hoa
  (setq r "")
  (foreach c (vl-string->list s)
    (setq r (strcat r (if (> c 127) (strcat "\\U+" (dm:hex4 c)) (chr c)))))
  (strcase (dm:trim r))
)

(defun dm:so-prefix (s / ps)
  ;; tien to cua so hieu neu co so o cuoi (vd "DMBV:"), nguoc lai nil
  (setq ps (dm:parse-so s))
  (if (and (cadr ps) (/= (car ps) "")) (strcase (car ps)))
)

(defun dm:so-k (k / ps)
  ;; so hieu khung danh muc thu k (0, 1, ...): DMBV:01, DMBV:02...
  (setq ps (dm:parse-so (dm:get "SODM")))
  (if (cadr ps)
    (strcat (car ps) (dm:pad (+ (cadr ps) k) (max 2 (caddr ps))))
    (dm:get "SODM"))
)

(defun dm:median (l / s n)
  (setq s (vl-sort l '<) n (length s))
  (if (> n 0) (nth (/ n 2) s) 0.0)
)

(defun dm:sortby (lst fn / idx)
  (setq idx (vl-sort-i lst fn))
  (mapcar '(lambda (i) (nth i lst)) idx)
)

;;; CAD co ho tro chuoi Unicode trong LISP khong
(defun dm:uni-p (/ r)
  (setq r (vl-catch-all-apply 'chr '(7908)))
  (and (= 'STR (type r)) (= (strlen r) 1))
)

;;; "\U+1EE4" -> ky tu that (de hien trong hop thoai) neu CAD ho tro
(defun dm:esc->str (s / i r)
  (if (dm:uni-p)
    (progn
      (setq r "")
      (while (setq i (vl-string-search "\\U+" s))
        (setq r (strcat r (substr s 1 i) (chr (dm:hexval (substr s (+ i 4) 4))))
              s (substr s (+ i 8)))
      )
      (strcat r s)
    )
    s
  )
)

;;; ------------------------------------------------------------------
;;; TCVN3 (ABC) -> Unicode : (ma TCVN3  ma-thuong  ma-hoa)
;;; ------------------------------------------------------------------
(setq *dm-tcvn*
  '((161 258 258) (162 194 194) (163 202 202) (164 212 212) (165 416 416)
    (166 431 431) (167 272 272)
    (168 259 258) (169 226 194) (170 234 202) (171 244 212) (172 417 416)
    (173 432 431) (174 273 272)
    (181 224 192) (182 7843 7842) (183 227 195) (184 225 193) (185 7841 7840)
    (187 7857 7856) (188 7859 7858) (189 7861 7860) (190 7855 7854) (198 7863 7862)
    (199 7847 7846) (200 7849 7848) (201 7851 7850) (202 7845 7844) (203 7853 7852)
    (204 232 200) (206 7867 7866) (207 7869 7868) (208 233 201) (209 7865 7864)
    (210 7873 7872) (211 7875 7874) (212 7877 7876) (213 7871 7870) (214 7879 7878)
    (215 236 204) (216 7881 7880) (220 297 296) (221 237 205) (222 7883 7882)
    (223 242 210) (225 7887 7886) (226 245 213) (227 243 211) (228 7885 7884)
    (229 7891 7890) (230 7893 7892) (231 7895 7894) (232 7889 7888) (233 7897 7896)
    (234 7901 7900) (235 7903 7902) (236 7905 7904) (237 7899 7898) (238 7907 7906)
    (239 249 217) (241 7911 7910) (242 361 360) (243 250 218) (244 7909 7908)
    (245 7915 7914) (246 7917 7916) (247 7919 7918) (248 7913 7912) (249 7921 7920)
    (250 7923 7922) (251 7927 7926) (252 7929 7928) (253 253 221) (254 7925 7924))
)

(defun dm:font-of-style (st / tb)
  (if (and st (setq tb (tblsearch "STYLE" st))) (strcase (cdr (assoc 3 tb))) "")
)

(defun dm:vnfont-p (fnt / b)
  (setq b (strcase (vl-filename-base fnt)))
  (wcmatch b ".VN*,VN*,VH*")
)

(defun dm:upfont-p (fnt / b)
  (setq b (strcase (vl-filename-base fnt)))
  (or (wcmatch b "VH*") (wcmatch b "*H") (wcmatch b "*H-*"))
)

(defun dm:has-high (s)
  (vl-some '(lambda (c) (> c 255)) (vl-string->list s))
)

(defun dm:ascii-upper-p (s / up lo)
  (foreach c (vl-string->list s)
    (cond ((and (>= c 65) (<= c 90)) (setq up T))
          ((and (>= c 97) (<= c 122)) (setq lo T)))
  )
  (and up (not lo))
)

;;; doan chu TCVN3 du dat trong style Unicode (vd "CHI TI\xd5T M\xe3NG" go bang TCVN3)
(defun dm:tcvn-guess (s / l)
  (setq l (vl-string->list s))
  (and (not (dm:has-high s))
       (or
         ;; ky tu TCVN3 ma o bang Unicode la ky hieu, khong phai chu (ma 161-190, 215, 247)
         (vl-some '(lambda (c) (and (assoc c *dm-tcvn*) (or (< c 192) (= c 215) (= c 247)))) l)
         ;; chu hoa ASCII lan chu thuong co dau -> chu TCVN3 font hoa
         (and (dm:ascii-upper-p s)
              (vl-some '(lambda (c) (and (assoc c *dm-tcvn*) (>= c 224))) l))))
)

(defun dm:tcvn->uni (s upper / r e)
  (setq r "")
  (foreach c (vl-string->list s)
    (cond
      ((setq e (assoc c *dm-tcvn*))
       (setq r (strcat r "\\U+" (dm:hex4 (if upper (caddr e) (cadr e))))))
      ((and upper (>= c 97) (<= c 122)) (setq r (strcat r (chr (- c 32)))))
      ((< c 128) (setq r (strcat r (chr c))))
      (T (setq r (strcat r "\\U+" (dm:hex4 c))))
    )
  )
  r
)

(defun dm:to-uni (s fnt inlinevn / vn)
  (setq vn (and (not (dm:has-high s))
                (or inlinevn (dm:vnfont-p fnt) (dm:tcvn-guess s))))
  (if vn
    (dm:tcvn->uni s (or (and (dm:vnfont-p fnt) (dm:upfont-p fnt)) (dm:ascii-upper-p s)))
    ;; chu Unicode: sua D gach go nham bang ky tu Eth (U+00D0 / U+00F0)
    (progn
      (while (vl-string-search (chr 208) s) (setq s (vl-string-subst "\\U+0110" (chr 208) s)))
      (while (vl-string-search (chr 240) s) (setq s (vl-string-subst "\\U+0111" (chr 240) s)))
      s)
  )
)

;;; bo ma dinh dang MTEXT -> (chuoi co-font-VN)
(defun dm:mtplain (s / i n c d r vn seg j)
  (setq i 1 n (strlen s) r "" vn nil)
  (while (<= i n)
    (setq c (substr s i 1))
    (cond
      ((= c "\\")
       (setq d (substr s (1+ i) 1))
       (cond
         ((member d '("P" "p" "X" "N")) (setq r (strcat r " ") i (+ i 2))
          (if (= d "p") ;; \pxi..; la dinh dang doan, bo den ;
            (progn (setq j (vl-string-search ";" s (1- i)))
                   (setq r (substr r 1 (1- (strlen r))))
                   (setq i (if j (+ j 2) (1+ n))))))
         ((member d '("\\" "{" "}")) (setq r (strcat r d) i (+ i 2)))
         ((and (member d '("U" "u")) (= (substr s (+ i 2) 1) "+"))
          (setq r (strcat r "\\U+" (substr s (+ i 3) 4)) i (+ i 7)))
         ((member d '("L" "l" "O" "o" "K" "k" "~")) (setq i (+ i 2)))
         ((member d '("S"))
          (setq j (vl-string-search ";" s i))
          (setq seg (substr s (+ i 2) (if j (- j i 1) n)))
          (setq r (strcat r (vl-string-translate "^#" "//" seg)))
          (setq i (if j (+ j 2) (1+ n))))
         (T
          (setq j (vl-string-search ";" s i))
          (setq seg (substr s (+ i 2) (if j (- j i 1) n)))
          (if (and (member d '("f" "F")) (wcmatch (strcase seg) ".VN*,VN*,VH*")) (setq vn T))
          (setq i (if j (+ j 2) (1+ n))))
       ))
      ((member c '("{" "}")) (setq i (1+ i)))
      (T (setq r (strcat r c) i (1+ i)))
    )
  )
  (list (dm:trim r) vn)
)

;;; ------------------------------------------------------------------
;;; Hinh hoc
;;; ------------------------------------------------------------------
(defun dm:rot (p a)
  (list (- (* (car p) (cos a)) (* (cadr p) (sin a)))
        (+ (* (car p) (sin a)) (* (cadr p) (cos a))))
)
(defun dm:w2l (p ins sc a)
  (mapcar '(lambda (v) (/ v sc)) (dm:rot (list (- (car p) (car ins)) (- (cadr p) (cadr ins))) (- a)))
)
(defun dm:l2w (p ins sc a)
  (mapcar '+ (list (car ins) (cadr ins)) (dm:rot (mapcar '(lambda (v) (* v sc)) p) a))
)

(defun dm:bbox (en / o mn mx r)
  (setq o (vlax-ename->vla-object en))
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    nil
    (list (vlax-safearray->list mn) (vlax-safearray->list mx))
  )
)

(defun dm:box-local (p1 p2 ins sc a / l1 l2)
  (setq l1 (dm:w2l p1 ins sc a) l2 (dm:w2l p2 ins sc a))
  (list (min (car l1) (car l2)) (min (cadr l1) (cadr l2))
        (max (car l1) (car l2)) (max (cadr l1) (cadr l2)))
)

(defun dm:box-world (box ins sc a / xs ys q)
  (foreach q (list (list (nth 0 box) (nth 1 box)) (list (nth 2 box) (nth 3 box))
                   (list (nth 0 box) (nth 3 box)) (list (nth 2 box) (nth 1 box)))
    (setq q (dm:l2w q ins sc a) xs (cons (car q) xs) ys (cons (cadr q) ys))
  )
  (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys))
)

(defun dm:effname (en / o r)
  (setq o (vlax-ename->vla-object en))
  (setq r (vl-catch-all-apply 'vla-get-effectivename (list o)))
  (if (vl-catch-all-error-p r) (cdr (assoc 2 (entget en))) r)
)

(defun dm:blk-match-p (nm / ok)
  (foreach p (dm:split (dm:get "BLK") ",")
    (if (and (/= p "") (wcmatch (strcase nm) (strcase p))) (setq ok T))
  )
  ok
)

(defun dm:add-blk (nm)
  (if (not (dm:blk-match-p nm))
    (dm:set "BLK" (if (= (dm:trim (dm:get "BLK")) "") nm (strcat (dm:get "BLK") "," nm))))
)

(defun dm:insert-data (en / ed sc)
  ;; (ins scale rot)
  (setq ed (entget en) sc (cdr (assoc 41 ed)))
  (list (cdr (assoc 10 ed)) (if sc (abs sc) 1.0) (cond ((cdr (assoc 50 ed))) (0.0)))
)

;;; attribute: ((TAG gia-tri ename style x y) ...)
(defun dm:attribs (en / e ed r p)
  (setq e (entnext en))
  (while (and e (= (cdr (assoc 0 (setq ed (entget e)))) "ATTRIB"))
    (setq p (if (and (assoc 11 ed) (or (/= 0 (cond ((cdr (assoc 72 ed))) (0)))
                                       (/= 0 (cond ((cdr (assoc 74 ed))) (0)))))
              (cdr (assoc 11 ed)) (cdr (assoc 10 ed))))
    (setq r (cons (list (strcase (cdr (assoc 2 ed))) (cdr (assoc 1 ed)) e (cdr (assoc 7 ed)) (car p) (cadr p)) r))
    (setq e (entnext e))
  )
  (reverse r)
)

;;; tat ca khung trong ban ve (de tim khung chua mot diem)
(defun dm:all-frames (/ ss i en r)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))) i 0)
  (if ss
    (repeat (sslength ss)
      (setq en (ssname ss i) i (1+ i))
      (if (dm:blk-match-p (dm:effname en)) (setq r (cons en r)))))
  r
)

(defun dm:frame-at (p / best ba bb ar)
  ;; khung (trong danh sach BLK) nho nhat chua diem p
  (foreach en (dm:all-frames)
    (if (and (setq bb (dm:bbox en))
             (<= (car (car bb)) (car p) (car (cadr bb)))
             (<= (cadr (car bb)) (cadr p) (cadr (cadr bb))))
      (progn
        (setq ar (* (- (car (cadr bb)) (car (car bb))) (- (cadr (cadr bb)) (cadr (car bb)))))
        (if (or (not ba) (< ar ba)) (setq best en ba ar)))))
  best
)

;;; ------------------------------------------------------------------
;;; Doc chu trong ban ve: (x y chuoi-unicode ename)
;;; ------------------------------------------------------------------
(defun dm:text-of (en / ed typ p s fnt pl)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (setq fnt (dm:font-of-style (cdr (assoc 7 ed))))
  (if (= typ "MTEXT")
    (progn
      (setq p (cdr (assoc 10 ed)) s "")
      (foreach g ed (if (= (car g) 3) (setq s (strcat s (cdr g)))))
      (setq s (strcat s (cdr (assoc 1 ed))))
      (setq pl (dm:mtplain s))
      (setq s (dm:to-uni (car pl) fnt (cadr pl))))
    (progn
      (setq p (if (and (assoc 11 ed)
                       (or (/= 0 (cond ((cdr (assoc 72 ed))) (0)))
                           (/= 0 (cond ((cdr (assoc 73 ed))) (cond ((cdr (assoc 74 ed))) (0))))))
                (cdr (assoc 11 ed)) (cdr (assoc 10 ed))))
      (setq s (dm:to-uni (dm:trim (cdr (assoc 1 ed))) fnt nil))))
  (list (car p) (cadr p) s en)
)

(defun dm:collect-texts (/ ss i r t1)
  (setq ss (ssget "_X" (list '(0 . "TEXT,MTEXT") (cons 410 (getvar "CTAB")))) i 0)
  (if ss
    (repeat (sslength ss)
      (setq t1 (dm:text-of (ssname ss i)) i (1+ i))
      (if (/= (caddr t1) "") (setq r (cons t1 r)))))
  r
)

(defun dm:region-texts (box ins sc a texts / b hits)
  (if box
    (progn
      (setq b (dm:box-world box ins sc a))
      (foreach t1 texts
        (if (and (<= (nth 0 b) (car t1) (nth 2 b)) (<= (nth 1 b) (cadr t1) (nth 3 b)))
          (setq hits (cons t1 hits))))
      (dm:sortby hits '(lambda (p q) (if (equal (cadr p) (cadr q) (* 0.3 (- (nth 3 b) (nth 1 b))))
                                        (< (car p) (car q)) (> (cadr p) (cadr q)))))
    )
  )
)

(defun dm:join (hits / v)
  (setq v "")
  (foreach h hits (setq v (if (= v "") (caddr h) (strcat v " " (caddr h)))))
  v
)

;;; mau khung da chuan hoa: (ten vung-ten nguon-so)
(defun dm:mau-of (effn / m)
  (setq m (vl-some '(lambda (x) (if (= (strcase (car x)) (strcase effn)) x)) (dm:get "MAU")))
  (cond
    ((not m) nil)
    ((numberp (cadr m)) (list (car m) (cdr m) (list "ATT" (dm:get "TAGSO"))))  ; dang cu 1
    ((or (null (caddr m)) (numberp (car (caddr m))))                         ; dang cu 2
     (list (car m) (cadr m) (if (caddr m) (cons "BOX" (caddr m)) (list "ATT" (dm:get "TAGSO")))))
    (T m)
  )
)

(defun dm:set-mau (effn nbox sospec / old)
  (setq old (dm:mau-of effn))
  (if (not nbox) (setq nbox (if old (cadr old))))
  (if (not sospec) (setq sospec (if old (caddr old) (list "ATT" (dm:get "TAGSO")))))
  (dm:set "MAU" (cons (list effn nbox sospec)
                      (vl-remove-if '(lambda (x) (= (strcase (car x)) (strcase effn))) (dm:get "MAU"))))
  (dm:add-blk effn)
)

;;; ------------------------------------------------------------------
;;; Kho giay
;;; ------------------------------------------------------------------
(setq *dm-paper* '(("A0" 1189.0 841.0) ("A1" 841.0 594.0) ("A2" 594.0 420.0)
                   ("A3" 420.0 297.0) ("A4" 297.0 210.0)))

(defun dm:near (a b) (<= (abs (- a b)) (* 0.05 b)))

(defun dm:paper (w h / L S r n)
  (if (> (dm:get "UPM") 0.0)
    (progn
      (setq L (/ (max w h) (dm:get "UPM")) S (/ (min w h) (dm:get "UPM")))
      (foreach p *dm-paper*
        (if (and (not r) (dm:near L (cadr p)) (dm:near S (caddr p))) (setq r (car p))))
      (foreach p *dm-paper*
        (if (and (not r) (dm:near S (cadr p)))
          (progn
            (setq n (fix (+ 0.5 (/ L (caddr p)))))
            (if (and (>= n 3) (dm:near L (* n (caddr p)))) (setq r (strcat (car p) "x" (itoa n)))))))
      (if (not r) (setq r (strcat (rtos L 2 0) "x" (rtos S 2 0))))
      r
    )
    ""
  )
)

(defun dm:frame-size (rec / sc)
  (setq sc (if (= 1 (dm:get "CHIATL")) (nth 3 rec) 1.0))
  (list (/ (nth 7 rec) sc) (/ (nth 8 rec) sc))
)

(defun dm:calibrate (rec / k p)
  (initget "A0 A1 A2 A3 A4")
  (setq k (getkword (strcat "\nKhung " (nth 9 rec) " la kho giay nao [A0/A1/A2/A3/A4] <A3>: ")))
  (if (not k) (setq k "A3"))
  (setq p (assoc k *dm-paper*))
  (dm:set "UPM" (/ (apply 'max (dm:frame-size rec)) (cadr p)))
)

;;; ------------------------------------------------------------------
;;; Quet khung
;;; rec: (ename effname ins scale rot minx maxy w h sohieu prefix so ndig ten nguon-so name-hits name-att sohieu-unicode)
;;;        0     1      2   3     4   5    6   7 8  9      10    11  12   13  14       15        16       17
;;; sohieu (9) la chuoi goc trong ban ve (de danh lai so), 17 la chuoi da chuyen Unicode (de ghi danh muc)
;;; ------------------------------------------------------------------
(defun dm:parse-so (s / i)
  (setq i (strlen s))
  (while (and (> i 0) (wcmatch (substr s i 1) "#")) (setq i (1- i)))
  (if (< i (strlen s))
    (list (substr s 1 i) (atoi (substr s (1+ i))) (- (strlen s) i))
    (list s nil 0)
  )
)

(defun dm:scan (ss / i en effn id ins sc a bb atts so sodisp src ps texts r skip nm m hits natt v b)
  (setq texts (dm:collect-texts) i 0 r nil *dm-warn* nil)
  (setq skip (mapcar 'strcase (cons (dm:get "SODM") (dm:split (dm:get "BOQUA") ","))))
  (repeat (sslength ss)
    (setq en (ssname ss i) i (1+ i))
    (if (and (= (cdr (assoc 0 (entget en))) "INSERT") (dm:blk-match-p (setq effn (dm:effname en))))
      (progn
        (setq id (dm:insert-data en) ins (car id) sc (cadr id) a (caddr id))
        (setq atts (dm:attribs en) m (dm:mau-of effn))
        (if (not m) (setq m (list effn nil (list "ATT" (dm:get "TAGSO")))))
        ;; so hieu
        (setq so "" src nil sodisp "")
        (if (= (car (caddr m)) "ATT")
          (if (setq v (assoc (strcase (cadr (caddr m))) atts))
            (setq so (dm:trim (cadr v)) src (caddr v)
                  sodisp (dm:to-uni so (dm:font-of-style (nth 3 v)) nil)))
          (if (setq hits (dm:region-texts (cdr (caddr m)) ins sc a texts))
            (setq so (dm:trim (cdr (assoc 1 (entget (cadddr (car hits))))))
                  src (cadddr (car hits))
                  sodisp (dm:trim (caddr (car hits))))))
        (if (or *dm-noskip*
                (not (or (member (strcase so) skip)
                         (and (dm:so-prefix (dm:get "SODM"))
                              (= (dm:so-prefix so) (dm:so-prefix (dm:get "SODM")))))))
          (progn
            ;; ten: chu + attribute khac rong nam trong vung ten, tru nguon so hieu
            (setq hits (vl-remove-if '(lambda (h) (eq (cadddr h) src)) (dm:region-texts (cadr m) ins sc a texts)))
            (setq natt nil)
            (if (cadr m)
              (progn
                (setq b (dm:box-world (cadr m) ins sc a))
                (foreach at atts
                  (if (and (not (eq (caddr at) src)) (/= (dm:trim (cadr at)) "")
                           (<= (nth 0 b) (nth 4 at) (nth 2 b)) (<= (nth 1 b) (nth 5 at) (nth 3 b)))
                    (setq natt (cons at natt))))))
            (setq nm (dm:join hits))
            (foreach at (reverse natt)
              (setq v (dm:to-uni (dm:trim (cadr at)) (dm:font-of-style (nth 3 at)) nil))
              (setq nm (if (= nm "") v (strcat nm " " v))))
            (cond
              ((not (cadr m)) (dm:warn (strcat "Chua chon vung ten cho khung " effn)))
              ((= nm "") (dm:warn (strcat "Khong doc duoc ten ban ve: " so))))
            (setq bb (dm:bbox en))
            (if (not bb) (setq bb (list ins ins)))
            (setq ps (dm:parse-so so))
            (setq r (cons (list en effn ins sc a
                                (car (car bb)) (cadr (cadr bb))
                                (- (car (cadr bb)) (car (car bb)))
                                (- (cadr (cadr bb)) (cadr (car bb)))
                                so (car ps) (cadr ps) (caddr ps) nm src hits natt sodisp) r))
          )
        )
      )
    )
  )
  r
)

(defun dm:warn (s) (if (not (member s *dm-warn*)) (setq *dm-warn* (cons s *dm-warn*))))

;;; ------------------------------------------------------------------
;;; Sap xep theo vi tri
;;; ------------------------------------------------------------------
(defun dm:group-sort (recs keyfn asc tol inner / s g out first)
  (setq s (dm:sortby recs (if asc '(lambda (a b) (< (keyfn a) (keyfn b)))
                                  '(lambda (a b) (> (keyfn a) (keyfn b))))))
  (setq out nil g nil first nil)
  (foreach r s
    (if (and first (> (abs (- (keyfn r) first)) tol))
      (setq out (append out (dm:sortby g inner)) g nil first nil))
    (if (not first) (setq first (keyfn r)))
    (setq g (append g (list r)))
  )
  (if g (setq out (append out (dm:sortby g inner))))
  out
)

(defun dm:dir (k) (dm:get (strcat *dm-pfx* k)))

(defun dm:spatial (recs / tw th left right top bot)
  (setq tw (* 0.3 (dm:median (mapcar '(lambda (r) (nth 7 r)) recs))))
  (setq th (* 0.3 (dm:median (mapcar '(lambda (r) (nth 8 r)) recs))))
  (defun left (r) (nth 5 r))
  (defun right (r) (+ (nth 5 r) (nth 7 r)))
  (defun top (r) (nth 6 r))
  (defun bot (r) (- (nth 6 r) (nth 8 r)))
  (if (= 0 (dm:dir "UUTIEN"))
    (if (= 0 (dm:dir "NGANG"))
      (dm:group-sort recs left T tw
        (if (= 0 (dm:dir "DOC")) '(lambda (a b) (> (top a) (top b))) '(lambda (a b) (< (bot a) (bot b)))))
      (dm:group-sort recs right nil tw
        (if (= 0 (dm:dir "DOC")) '(lambda (a b) (> (top a) (top b))) '(lambda (a b) (< (bot a) (bot b))))))
    (if (= 0 (dm:dir "DOC"))
      (dm:group-sort recs top nil th
        (if (= 0 (dm:dir "NGANG")) '(lambda (a b) (< (left a) (left b))) '(lambda (a b) (> (right a) (right b)))))
      (dm:group-sort recs bot T th
        (if (= 0 (dm:dir "NGANG")) '(lambda (a b) (< (left a) (left b))) '(lambda (a b) (> (right a) (right b))))))
  )
)

(defun dm:prefixes (recs / r)
  (foreach x recs (if (not (member (nth 10 x) r)) (setq r (append r (list (nth 10 x))))))
  r
)

(defun dm:check (recs / msg grp i seen)
  (foreach pf (dm:prefixes recs)
    (setq grp (vl-remove-if-not '(lambda (x) (= (nth 10 x) pf)) recs))
    (setq i 1 seen nil)
    (foreach x grp
      (cond
        ((not (nth 11 x))
         (setq msg (cons (strcat "Khung chua danh so: \"" (nth 9 x) "\" (" (nth 13 x) ")") msg)))
        ((member (nth 11 x) seen)
         (setq msg (cons (strcat "Trung so hieu: " (nth 9 x)) msg)))
        ((/= (nth 11 x) i)
         (setq msg (cons (strcat "Sai thu tu: " (nth 9 x) " dang o vi tri " pf (dm:pad i (max 2 (nth 12 x)))) msg)))
      )
      (if (nth 11 x) (setq seen (cons (nth 11 x) seen)))
      (setq i (1+ i))
    )
  )
  (reverse msg)
)

(defun dm:set-text (en s / ed)
  (setq ed (vl-remove-if '(lambda (g) (= (car g) 3)) (entget en)))
  (entmod (subst (cons 1 s) (assoc 1 ed) ed))
  (entupd en)
)

(defun dm:renumber (recs / grp i new)
  (foreach pf (dm:prefixes recs)
    (setq grp (vl-remove-if-not '(lambda (x) (= (nth 10 x) pf)) recs) i 1)
    (foreach x grp
      (setq new (strcat pf (dm:pad i (max (dm:get "SOCHUSO") (nth 12 x)))))
      (if (nth 14 x)
        (progn (dm:set-text (nth 14 x) new) (entupd (car x)))
        (princ (strcat "\nKhung \"" (nth 13 x) "\" khong co so hieu, bo qua.")))
      (setq i (1+ i))
    )
  )
)

(setq *dm-help*
  '(
    ("H\\U+01AF\\U+1EDANG D\\U+1EAAN S\\U+1EEC D\\U+1EE4NG DMBV" . "HUONG DAN SU DUNG DMBV")
    (" " . " ")
    ("1. N\\U+1EA0P L\\U+1EC6NH: g\\U+00F5 APPLOAD, ch\\U+1ECDn DMBV.lsp (c\\U+00F3 th\\U+1EC3 th\\U+00EAm v\\U+00E0o Startup Suite \\U+0111\\U+1EC3 t\\U+1EF1 n\\U+1EA1p)." . "1. NAP LENH: go APPLOAD, chon DMBV.lsp (co the them vao Startup Suite de tu nap).")
    (" " . " ")
    ("2. L\\U+1EC6NH DMBV - L\\U+1EACP DANH M\\U+1EE4C B\\U+1EA2N V\\U+1EBC" . "2. LENH DMBV - LAP DANH MUC BAN VE")
    (" - G\\U+00F5 DMBV (ho\\U+1EB7c l\\U+1EC7nh t\\U+1EAFt), b\\U+1EA3ng thi\\U+1EBFt l\\U+1EADp hi\\U+1EC7n ra." . " - Go DMBV (hoac lenh tat), bang thiet lap hien ra.")
    (" - T\\U+00EAn block khung: b\\U+1EA5m Ch\\U+1ECDn < r\\U+1ED3i pick m\\U+1ED9t khung b\\U+1EA3n v\\U+1EBD (pick nhi\\U+1EC1u l\\U+1EA7n \\U+0111\\U+1EC3 th\\U+00EAm lo\\U+1EA1i khung)." . " - Ten block khung: bam Chon < roi pick mot khung ban ve (pick nhieu lan de them loai khung).")
    (" - S\\U+1ED1 th\\U+1EE9 t\\U+1EF1 / s\\U+1ED1 hi\\U+1EC7u: b\\U+1EA5m Ch\\U+1ECDn < r\\U+1ED3i pick ch\\U+1EEF s\\U+1ED1 hi\\U+1EC7u (ATT, TEXT ho\\U+1EB7c MTEXT) tr\\U+00EAn m\\U+1ED9t khung." . " - So thu tu / so hieu: bam Chon < roi pick chu so hieu (ATT, TEXT hoac MTEXT) tren mot khung.")
    (" - V\\U+00F9ng ch\\U+1EEF t\\U+00EAn b\\U+1EA3n v\\U+1EBD: b\\U+1EA5m Ch\\U+1ECDn v\\U+00F9ng < r\\U+1ED3i qu\\U+00E9t v\\U+00F9ng ch\\U+1EE9a t\\U+00EAn b\\U+1EA3n v\\U+1EBD tr\\U+00EAn m\\U+1ED9t khung." . " - Vung chu ten ban ve: bam Chon vung < roi quet vung chua ten ban ve tren mot khung.")
    (" - Khung danh m\\U+1EE5c \\U+0111\\U+1EB7t m\\U+1EDBi: ch\\U+1ECDn kh\\U+1ED5 (A0-A4), t\\U+1EF7 l\\U+1EC7 (1:100, 1:50...), t\\U+00EAn v\\U+00E0 s\\U+1ED1 hi\\U+1EC7u khung." . " - Khung danh muc dat moi: chon kho (A0-A4), ty le (1:100, 1:50...), ten va so hieu khung.")
    (" - Nhi\\U+1EC1u khung: ch\\U+1ECDn x\\U+1EBFp ngang ho\\U+1EB7c x\\U+1EBFp d\\U+1ECDc (c\\U+00E1c khung \\U+0111\\U+1EB7t s\\U+00E1t nhau)." . " - Nhieu khung: chon xep ngang hoac xep doc (cac khung dat sat nhau).")
    (" - B\\U+1EA5m OK, qu\\U+00E9t v\\U+00F9ng b\\U+1EA3n v\\U+1EBD r\\U+1ED3i Enter (Enter ngay = to\\U+00E0n b\\U+1ED9 b\\U+1EA3n v\\U+1EBD)." . " - Bam OK, quet vung ban ve roi Enter (Enter ngay = toan bo ban ve).")
    (" - N\\U+1EBFu STT thi\\U+1EBFu, tr\\U+00F9ng ho\\U+1EB7c sai th\\U+1EE9 t\\U+1EF1: l\\U+1EC7nh b\\U+00E1o v\\U+00E0 h\\U+1ECFi \\U+0111\\U+00E1nh l\\U+1EA1i, ch\\U+1ECDn h\\U+01B0\\U+1EDBng \\U+0111\\U+00E1nh s\\U+1ED1." . " - Neu STT thieu, trung hoac sai thu tu: lenh bao va hoi danh lai, chon huong danh so.")
    (" - G\\U+00F5 t\\U+00EAn h\\U+1EA1ng m\\U+1EE5c (vd PH\\U+1EA6N HI\\U+1EC6N TR\\U+1EA0NG) ho\\U+1EB7c Enter \\U+0111\\U+1EC3 b\\U+1ECF qua." . " - Go ten hang muc (vd PHAN HIEN TRANG) hoac Enter de bo qua.")
    (" - Pick \\U+0111i\\U+1EC3m \\U+0111\\U+1EB7t khung danh m\\U+1EE5c (g\\U+00F3c tr\\U+00EAn b\\U+00EAn tr\\U+00E1i)." . " - Pick diem dat khung danh muc (goc tren ben trai).")
    (" " . " ")
    ("3. L\\U+1EC6NH DMBVGOP - G\\U+1ED8P C\\U+00C1C DANH M\\U+1EE4C" . "3. LENH DMBVGOP - GOP CAC DANH MUC")
    (" - G\\U+00F5 DMBVGOP, ch\\U+1ECDn h\\U+01B0\\U+1EDBng g\\U+1ED9p: theo c\\U+1ED9t/h\\U+00E0ng, tr\\U+00EAn xu\\U+1ED1ng/d\\U+01B0\\U+1EDBi l\\U+00EAn, tr\\U+00E1i/ph\\U+1EA3i." . " - Go DMBVGOP, chon huong gop: theo cot/hang, tren xuong/duoi len, trai/phai.")
    (" - Qu\\U+00E9t ch\\U+1ECDn c\\U+00E1c b\\U+1EA3ng danh m\\U+1EE5c c\\U+1EA7n g\\U+1ED9p r\\U+1ED3i Enter." . " - Quet chon cac bang danh muc can gop roi Enter.")
    (" - Nh\\U+1EADp t\\U+00EAn h\\U+1EA1ng m\\U+1EE5c danh m\\U+1EE5c (m\\U+1EB7c \\U+0111\\U+1ECBnh PH\\U+1EA6N DANH M\\U+1EE4C B\\U+1EA2N V\\U+1EBC) v\\U+00E0 s\\U+1ED1 hi\\U+1EC7u (m\\U+1EB7c \\U+0111\\U+1ECBnh DMBV:01)." . " - Nhap ten hang muc danh muc (mac dinh PHAN DANH MUC BAN VE) va so hieu (mac dinh DMBV:01).")
    (" - Pick \\U+0111i\\U+1EC3m \\U+0111\\U+1EB7t (g\\U+00F3c tr\\U+00EAn tr\\U+00E1i). Kh\\U+1ED5 v\\U+00E0 t\\U+1EF7 l\\U+1EC7 l\\U+1EA5y theo khung danh m\\U+1EE5c \\U+0111\\U+00E3 qu\\U+00E9t." . " - Pick diem dat (goc tren trai). Kho va ty le lay theo khung danh muc da quet.")
    (" - Ph\\U+1EA7n danh m\\U+1EE5c b\\U+1EA3n v\\U+1EBD \\U+0111\\U+01B0\\U+1EE3c \\U+0111\\U+01B0a l\\U+00EAn \\U+0111\\U+1EA7u, STT \\U+0111\\U+00E1nh l\\U+1EA1i li\\U+00EAn t\\U+1EE5c, gi\\U+1EEF c\\U+00E1c h\\U+00E0ng h\\U+1EA1ng m\\U+1EE5c." . " - Phan danh muc ban ve duoc dua len dau, STT danh lai lien tuc, giu cac hang hang muc.")
    (" " . " ")
    ("4. L\\U+01AFU \\U+00DD" . "4. LUU Y")
    (" - Ch\\U+1EEF TCVN3 \\U+0111\\U+01B0\\U+1EE3c t\\U+1EF1 chuy\\U+1EC3n sang Unicode theo text style \\U+0111\\U+00E3 ch\\U+1ECDn." . " - Chu TCVN3 duoc tu chuyen sang Unicode theo text style da chon.")
    (" - Kh\\U+1ED5 gi\\U+1EA5y t\\U+00EDnh theo k\\U+00EDch th\\U+01B0\\U+1EDBc khung; l\\U+1EA7n \\U+0111\\U+1EA7u l\\U+1EC7nh h\\U+1ECFi m\\U+1ED9t khung l\\U+00E0 kh\\U+1ED5 g\\U+00EC \\U+0111\\U+1EC3 l\\U+1EA5y chu\\U+1EA9n." . " - Kho giay tinh theo kich thuoc khung; lan dau lenh hoi mot khung la kho gi de lay chuan.")
    (" - Xref khung ph\\U+1EA3i \\U+0111\\U+01B0\\U+1EE3c load \\U+0111\\U+1EC3 l\\U+1EC7nh \\U+0111o \\U+0111\\U+00FAng k\\U+00EDch th\\U+01B0\\U+1EDBc khung." . " - Xref khung phai duoc load de lenh do dung kich thuoc khung.")
    (" - Th\\U+00F4ng s\\U+1ED1 \\U+0111\\U+01B0\\U+1EE3c l\\U+01B0u cho l\\U+1EA7n sau; n\\U+00FAt V\\U+1EC1 m\\U+1EB7c \\U+0111\\U+1ECBnh tr\\U+1EA3 l\\U+1EA1i th\\U+00F4ng s\\U+1ED1 g\\U+1ED1c." . " - Thong so duoc luu cho lan sau; nut Ve mac dinh tra lai thong so goc.")
    (" - M\\U+1ECDi thao t\\U+00E1c c\\U+1EE7a m\\U+1ED9t l\\U+1EA7n ch\\U+1EA1y c\\U+00F3 th\\U+1EC3 ho\\U+00E0n t\\U+00E1c b\\U+1EB1ng l\\U+1EC7nh U." . " - Moi thao tac cua mot lan chay co the hoan tac bang lenh U.")
    (" " . " ")
    ("5. L\\U+1EC6NH T\\U+1EAET" . "5. LENH TAT")
    (" - B\\U+1EA5m L\\U+1EC7nh t\\U+1EAFt... \\U+0111\\U+1EC3 \\U+0111\\U+1EB7t t\\U+00EAn l\\U+1EC7nh t\\U+1EAFt cho DMBV v\\U+00E0 DMBVGOP, c\\U+00F3 n\\U+00FAt V\\U+1EC1 m\\U+1EB7c \\U+0111\\U+1ECBnh." . " - Bam Lenh tat... de dat ten lenh tat cho DMBV va DMBVGOP, co nut Ve mac dinh.")
    (" - L\\U+1EC7nh g\\U+1ED1c DMBV v\\U+00E0 DMBVGOP lu\\U+00F4n d\\U+00F9ng \\U+0111\\U+01B0\\U+1EE3c." . " - Lenh goc DMBV va DMBVGOP luon dung duoc.")))

;;; ------------------------------------------------------------------
;;; DCL
;;; ------------------------------------------------------------------
(defun dm:write-dcl (/ fn f)
  (setq fn (vl-filename-mktemp "dmbv.dcl"))
  (setq f (open fn "w"))
  (foreach l
    '("dmbv : dialog { label = \"DMBV - Thiet lap danh muc ban ve\";"
      ": boxed_column { label = \"Khung ban ve\";"
      "  : row { : edit_box { key = \"BLK\"; label = \"Ten block khung (cho phep * , ):\"; edit_width = 26; }"
      "          : button { key = \"PBLK\"; label = \"Chon <\"; fixed_width = true; } }"
      "  : row { : text { label = \"So thu tu / so hieu (ATT, TEXT, MTEXT):\"; }"
      "          : text { key = \"SOINFO\"; width = 20; }"
      "          : button { key = \"PSO\"; label = \"Chon <\"; fixed_width = true; } }"
      "  : row { : text { label = \"Vung chu ten ban ve:\"; }"
      "          : text { key = \"TENINFO\"; width = 20; }"
      "          : button { key = \"PTEN\"; label = \"Chon vung <\"; fixed_width = true; } }"
      "  : edit_box { key = \"BOQUA\"; label = \"Bo qua khung co so hieu (cach dau ,):\"; edit_width = 20; } }"
      ": boxed_column { label = \"Khung danh muc dat moi\";"
      "  : row { : popup_list { key = \"KHO\"; label = \"Kho:\"; edit_width = 6; }"
      "          : edit_box { key = \"TYLE\"; label = \"Ty le 1:\"; edit_width = 8; } }"
      "  : row { : edit_box { key = \"TENDM\"; label = \"Ten ban ve:\"; edit_width = 26; }"
      "          : edit_box { key = \"SODM\"; label = \"So hieu:\"; edit_width = 8; } }"
      "  : radio_row { key = \"XEPKHUNG\"; label = \"Nhieu khung:\";"
      "                : radio_button { key = \"X0\"; label = \"Xep ngang (sat nhau)\"; }"
      "                : radio_button { key = \"X1\"; label = \"Xep doc (sat nhau)\"; } } }"
      ": boxed_column { label = \"Kho giay cua cac khung (theo kich thuoc khung)\";"
      "  : edit_box { key = \"UPM\"; label = \"Don vi block / 1 mm giay (0 = hoi khi chay):\"; edit_width = 10; }"
      "  : toggle { key = \"CHIATL\"; label = \"Chia cho ty le block (khung scale theo ty le ban ve)\"; } }"
      ": boxed_column { label = \"Huong danh so thu tu\";"
      "  : radio_row { key = \"UUTIEN\"; : radio_button { key = \"UT0\"; label = \"Theo cot\"; }"
      "                : radio_button { key = \"UT1\"; label = \"Theo hang\"; } }"
      "  : radio_row { key = \"DOC\"; : radio_button { key = \"D0\"; label = \"Tren xuong\"; }"
      "                : radio_button { key = \"D1\"; label = \"Duoi len\"; } }"
      "  : radio_row { key = \"NGANG\"; : radio_button { key = \"N0\"; label = \"Trai sang phai\"; }"
      "                : radio_button { key = \"N1\"; label = \"Phai sang trai\"; } }"
      "  : row { : toggle { key = \"STTCHUNG\"; label = \"STT bang chay chung (KT, KC...)\"; }"
      "          : edit_box { key = \"SOCHUSO\"; label = \"So chu so:\"; edit_width = 3; } } }"
      ": boxed_column { label = \"Bang danh muc (mm tren giay)\";"
      "  : row { : edit_box { key = \"HHEAD\"; label = \"Cao hang tieu de:\"; edit_width = 6; }"
      "          : edit_box { key = \"HROW\"; label = \"Cao hang:\"; edit_width = 6; }"
      "          : edit_box { key = \"HTEXT\"; label = \"Cao chu:\"; edit_width = 6; }"
      "          : edit_box { key = \"HTITLE\"; label = \"Chu tieu de:\"; edit_width = 6; } }"
      "  : row { : edit_box { key = \"W1\"; label = \"Rong STT:\"; edit_width = 6; }"
      "          : edit_box { key = \"W2\"; label = \"So hieu:\"; edit_width = 6; }"
      "          : edit_box { key = \"W3\"; label = \"Ten:\"; edit_width = 6; }"
      "          : edit_box { key = \"W4\"; label = \"Kho:\"; edit_width = 6; } }"
      "  : row { : edit_box { key = \"LETRAI\"; label = \"Le trai:\"; edit_width = 6; }"
      "          : edit_box { key = \"LETREN\"; label = \"Le tren:\"; edit_width = 6; }"
      "          : edit_box { key = \"LEDUOI\"; label = \"Le duoi:\"; edit_width = 6; }"
      "          : edit_box { key = \"LEPHAI\"; label = \"Le phai (khung ten):\"; edit_width = 6; } }"
      "  : edit_box { key = \"GAP\"; label = \"Khoang cach giua 2 cot bang:\"; edit_width = 6; }"
      "  : row { : edit_box { key = \"STYLE\"; label = \"Text style (Unicode):\"; edit_width = 16; }"
      "          : button { key = \"PSTYLE\"; label = \"Chon chu <\"; fixed_width = true; }"
      "          : edit_box { key = \"LYTEXT\"; label = \"Layer chu:\"; edit_width = 10; } }"
      "  : row { : edit_box { key = \"LYVIEN\"; label = \"Layer vien:\"; edit_width = 10; }"
      "          : button { key = \"PLYVIEN\"; label = \"Chon <\"; fixed_width = true; }"
      "          : edit_box { key = \"LYKE\"; label = \"Layer ke hang:\"; edit_width = 10; }"
      "          : button { key = \"PLYKE\"; label = \"Chon <\"; fixed_width = true; } } }"
      ": row { : button { key = \"PLT\"; label = \"Lenh tat...\"; }"
      "        : button { key = \"PHD\"; label = \"Huong dan su dung...\"; } }"
      ": row { : button { key = \"accept\"; label = \"OK - Quet ban ve\"; is_default = true; }"
      "        : button { key = \"DEF\"; label = \"Ve mac dinh\"; }"
      "        : button { key = \"cancel\"; label = \"Huy\"; is_cancel = true; } } }"
      "dmhuong : dialog { label = \"DMBV - Huong sap xep (cot/hang, doc, ngang)\";"
      ": boxed_column { label = \"Thu tu\";"
      "  : radio_row { key = \"UUTIEN\"; : radio_button { key = \"UT0\"; label = \"Theo cot\"; }"
      "                : radio_button { key = \"UT1\"; label = \"Theo hang\"; } }"
      "  : radio_row { key = \"DOC\"; : radio_button { key = \"D0\"; label = \"Tren xuong\"; }"
      "                : radio_button { key = \"D1\"; label = \"Duoi len\"; } }"
      "  : radio_row { key = \"NGANG\"; : radio_button { key = \"N0\"; label = \"Trai sang phai\"; }"
      "                : radio_button { key = \"N1\"; label = \"Phai sang trai\"; } } }"
      "ok_cancel; }"
      "dmlt : dialog { label = \"DMBV - Lenh tat\";"
      ": boxed_column { label = \"Lenh tat (luu cho lan sau)\";"
      "  : edit_box { key = \"LT1\"; label = \"Lenh tat cua DMBV (lap danh muc):\"; edit_width = 12; }"
      "  : edit_box { key = \"LT2\"; label = \"Lenh tat cua DMBVGOP (gop danh muc):\"; edit_width = 12; }"
      "  : text { label = \"Lenh goc DMBV va DMBVGOP van luon dung duoc.\"; } }"
      ": row { : button { key = \"LTDEF\"; label = \"Ve mac dinh\"; }"
      "        : button { key = \"accept\"; label = \"OK\"; is_default = true; }"
      "        : button { key = \"cancel\"; label = \"Huy\"; is_cancel = true; } } }"
      "dmhd : dialog { label = \"DMBV - Huong dan su dung\";"
      ": list_box { key = \"HD\"; width = 100; height = 32; }"
      "ok_only; }")
    (write-line l f)
  )
  (close f)
  fn
)

(setq *dm-numkeys* '("UPM" "TYLE" "HHEAD" "HROW" "HTEXT" "HTITLE" "W1" "W2" "W3" "W4" "GAP"
                     "LETRAI" "LETREN" "LEDUOI" "LEPHAI"))
(setq *dm-intkeys* '("SOCHUSO"))
(setq *dm-strkeys* '("BLK" "BOQUA" "SODM" "STYLE" "LYTEXT" "LYVIEN" "LYKE"))
(setq *dm-khos* '("A0" "A1" "A2" "A3" "A4"))

(defun dm:set-dir-tiles ()
  (set_tile "UUTIEN" (if (= 0 (dm:dir "UUTIEN")) "UT0" "UT1"))
  (set_tile "DOC" (if (= 0 (dm:dir "DOC")) "D0" "D1"))
  (set_tile "NGANG" (if (= 0 (dm:dir "NGANG")) "N0" "N1"))
)
(defun dm:get-dir-tiles ()
  (dm:set (strcat *dm-pfx* "UUTIEN") (if (= (get_tile "UUTIEN") "UT1") 1 0))
  (dm:set (strcat *dm-pfx* "DOC") (if (= (get_tile "DOC") "D1") 1 0))
  (dm:set (strcat *dm-pfx* "NGANG") (if (= (get_tile "NGANG") "N1") 1 0))
)

(defun dm:fill-tiles (/ m)
  (foreach k *dm-strkeys* (set_tile k (dm:get k)))
  (foreach k *dm-numkeys* (set_tile k (rtos (dm:get k) 2 2)))
  (foreach k *dm-intkeys* (set_tile k (itoa (dm:get k))))
  (set_tile "TENDM" (dm:esc->str (dm:get "TENDM")))
  (set_tile "CHIATL" (itoa (dm:get "CHIATL")))
  (set_tile "XEPKHUNG" (if (= 1 (dm:get "XEPKHUNG")) "X1" "X0"))
  (set_tile "STTCHUNG" (itoa (dm:get "STTCHUNG")))
  (start_list "KHO") (mapcar 'add_list *dm-khos*) (end_list)
  (set_tile "KHO" (itoa (cond ((vl-position (dm:get "KHO") *dm-khos*)) (3))))
  (dm:set-dir-tiles)
  (setq m (if (dm:get "MAU") (dm:mau-of (car (car (dm:get "MAU"))))))
  (set_tile "SOINFO" (cond ((not m) "Chua chon")
                           ((= (car (caddr m)) "ATT") (strcat "ATT " (cadr (caddr m))))
                           (T "TEXT/MTEXT")))
  (set_tile "TENINFO" (if (and m (cadr m)) (strcat "Da chon (" (car m) ")") "Chua chon"))
)

(defun dm:read-tiles ()
  (foreach k *dm-strkeys* (dm:set k (get_tile k)))
  (foreach k *dm-numkeys* (dm:set k (atof (get_tile k))))
  (foreach k *dm-intkeys* (dm:set k (max 1 (atoi (get_tile k)))))
  (dm:set "TENDM" (get_tile "TENDM"))
  (dm:set "CHIATL" (atoi (get_tile "CHIATL")))
  (dm:set "XEPKHUNG" (if (= (get_tile "XEPKHUNG") "X1") 1 0))
  (dm:set "STTCHUNG" (atoi (get_tile "STTCHUNG")))
  (dm:set "KHO" (nth (atoi (get_tile "KHO")) *dm-khos*))
  (if (<= (dm:get "TYLE") 0.0) (dm:set "TYLE" 100.0))
  (dm:get-dir-tiles)
)

;;; ---- cac nut pick ----
(defun dm:pick-blk (/ s en)
  (if (and (setq s (entsel "\nChon khung ban ve (block) de them vao danh sach: "))
           (= "INSERT" (cdr (assoc 0 (entget (setq en (car s)))))))
    (dm:add-blk (dm:effname en))
    (princ "\nKhong phai block.")
  )
)

(defun dm:pick-so (/ s en ed typ fr id bb m)
  ;; pick ATT, TEXT hoac MTEXT so thu tu tren mot khung
  (setq s (nentsel "\nChon chu SO THU TU / SO HIEU tren mot khung (ATT, TEXT, MTEXT): "))
  (if s
    (progn
      (setq en (car s) ed (entget en) typ (cdr (assoc 0 ed)))
      (cond
        ((= typ "ATTRIB")
         (setq fr (cdr (assoc 330 ed)))
         (dm:set-mau (dm:effname fr) nil (list "ATT" (strcase (cdr (assoc 2 ed)))))
         (dm:set "TAGSO" (strcase (cdr (assoc 2 ed))))
         (princ (strcat "\nSo hieu lay tu attribute " (cdr (assoc 2 ed)) " = \"" (cdr (assoc 1 ed)) "\".")))
        ((and (wcmatch typ "TEXT,MTEXT") (= (length s) 2))
         (setq bb (dm:bbox en))
         (if (setq fr (dm:frame-at (list (/ (+ (car (car bb)) (car (cadr bb))) 2.0)
                                         (/ (+ (cadr (car bb)) (cadr (cadr bb))) 2.0))))
           (progn
             (setq id (dm:insert-data fr))
             ;; noi rong vung chu mot chut
             (setq m (* 0.3 (- (cadr (cadr bb)) (cadr (car bb)))))
             (dm:set-mau (dm:effname fr) nil
                         (cons "BOX" (dm:box-local (list (- (car (car bb)) m) (- (cadr (car bb)) m))
                                                   (list (+ (car (cadr bb)) m) (+ (cadr (cadr bb)) m))
                                                   (car id) (cadr id) (caddr id))))
             (princ (strcat "\nSo hieu lay tu chu trong vung: \"" (caddr (dm:text-of en)) "\".")))
           (princ "\nChu nay khong nam trong khung nao. Hay them block khung truoc (nut Chon < o dong tren).")))
        (T (princ "\nPhai chon ATT, TEXT hoac MTEXT."))
      )
    )
  )
)

(defun dm:pick-ten (/ p1 p2 fr id c)
  (if (setq p1 (getpoint "\nQuet vung TEN BAN VE tren mot khung - goc thu nhat: "))
    (progn
      (setq p2 (getcorner p1 "\nGoc doi dien: "))
      (setq c (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0)))
      (if (setq fr (dm:frame-at c))
        (progn
          (setq id (dm:insert-data fr))
          (dm:set-mau (dm:effname fr) (dm:box-local p1 p2 (car id) (cadr id) (caddr id)) nil)
          (princ (strcat "\nDa luu vung ten cho khung \"" (dm:effname fr) "\".")))
        (princ "\nVung nay khong nam trong khung nao. Hay them block khung truoc (nut Chon < o dong tren).")))
  )
)

(defun dm:pick-style (/ s ed)
  (if (and (setq s (entsel "\nChon mot chu mau (lay text style va layer chu): "))
           (wcmatch (cdr (assoc 0 (setq ed (entget (car s))))) "TEXT,MTEXT"))
    (progn (dm:set "STYLE" (cdr (assoc 7 ed))) (dm:set "LYTEXT" (cdr (assoc 8 ed))))
    (princ "\nKhong phai TEXT/MTEXT.")
  )
)

(defun dm:pick-layer (key what / s)
  (if (setq s (entsel (strcat "\nChon " what " de lay layer: ")))
    (dm:set key (cdr (assoc 8 (entget (car s))))))
)

(defun dm:dialog (/ id r)
  (setq r 99)
  (while (> r 1)
    (setq id (load_dialog *dm-dcl*))
    (if (not (new_dialog "dmbv" id)) (progn (alert "Khong mo duoc hop thoai DMBV.") (exit)))
    (dm:fill-tiles)
    (action_tile "PBLK" "(dm:read-tiles) (done_dialog 4)")
    (action_tile "PSO" "(dm:read-tiles) (done_dialog 5)")
    (action_tile "PTEN" "(dm:read-tiles) (done_dialog 6)")
    (action_tile "PSTYLE" "(dm:read-tiles) (done_dialog 7)")
    (action_tile "PLYVIEN" "(dm:read-tiles) (done_dialog 8)")
    (action_tile "PLYKE" "(dm:read-tiles) (done_dialog 9)")
    (action_tile "PLT" "(dm:read-tiles) (done_dialog 10)")
    (action_tile "PHD" "(dm:read-tiles) (done_dialog 11)")
    (action_tile "DEF" "(done_dialog 3)")
    (action_tile "accept" "(dm:read-tiles) (done_dialog 1)")
    (action_tile "cancel" "(done_dialog 0)")
    (setq r (start_dialog))
    (unload_dialog id)
    (cond
      ((= r 3) (setq *dm-cfg* (dm:default-cfg)))
      ((= r 4) (dm:pick-blk))
      ((= r 5) (dm:pick-so))
      ((= r 6) (dm:pick-ten))
      ((= r 7) (dm:pick-style))
      ((= r 8) (dm:pick-layer "LYVIEN" "duong vien bang"))
      ((= r 9) (dm:pick-layer "LYKE" "duong ke hang"))
      ((= r 10) (dm:dialog-lt))
      ((= r 11) (dm:dialog-hd))
    )
    (if (> r 1) (dm:save-cfg))
  )
  (if (= r 1) (dm:save-cfg))
  (= r 1)
)

(defun dm:alias-ok (nm)
  (and nm (/= nm "") (not (wcmatch (strcase nm) "*[~A-Z0-9_]*"))
       (not (member (strcase nm) '("DMBV" "DMBVGOP"))))
)

(defun dm:def-aliases ()
  ;; tao lenh tat goi DMBV / DMBVGOP
  (if (dm:alias-ok (dm:get "LT1"))
    (eval (list 'defun (read (strcat "C:" (dm:get "LT1"))) '() '(c:DMBV))))
  (if (dm:alias-ok (dm:get "LT2"))
    (eval (list 'defun (read (strcat "C:" (dm:get "LT2"))) '() '(c:DMBVGOP))))
)

(defun dm:dialog-lt (/ id r)
  (setq id (load_dialog *dm-dcl*))
  (if (not (new_dialog "dmlt" id)) (exit))
  (set_tile "LT1" (dm:get "LT1")) (set_tile "LT2" (dm:get "LT2"))
  (action_tile "LTDEF" "(set_tile \"LT1\" \"DM\") (set_tile \"LT2\" \"DMG\")")
  (action_tile "accept" "(setq *dm-a* (strcase (dm:trim (get_tile \"LT1\"))) *dm-b* (strcase (dm:trim (get_tile \"LT2\")))) (done_dialog 1)")
  (action_tile "cancel" "(done_dialog 0)")
  (setq r (start_dialog))
  (unload_dialog id)
  (if (= r 1)
    (if (or (and (/= *dm-a* "") (not (dm:alias-ok *dm-a*)))
            (and (/= *dm-b* "") (not (dm:alias-ok *dm-b*)))
            (and (/= *dm-a* "") (= *dm-a* *dm-b*)))
      (alert "Lenh tat chi gom chu cai, chu so, dau _ va khong duoc trung nhau hoac trung DMBV, DMBVGOP.")
      (progn
        (dm:set "LT1" *dm-a*) (dm:set "LT2" *dm-b*) (dm:save-cfg) (dm:def-aliases)
        (princ (strcat "\nLenh tat: " (if (= *dm-a* "") "-" *dm-a*) " = DMBV, "
                       (if (= *dm-b* "") "-" *dm-b*) " = DMBVGOP.")))))
)

(defun dm:dialog-hd (/ id uni)
  (setq id (load_dialog *dm-dcl*))
  (if (not (new_dialog "dmhd" id)) (exit))
  (setq uni (dm:uni-p))
  (start_list "HD")
  (foreach l *dm-help* (add_list (if uni (dm:esc->str (car l)) (cdr l))))
  (end_list)
  (start_dialog)
  (unload_dialog id)
)

(defun dm:dialog-huong (/ id r)
  (setq id (load_dialog *dm-dcl*))
  (if (not (new_dialog "dmhuong" id)) (exit))
  (dm:set-dir-tiles)
  (action_tile "accept" "(dm:get-dir-tiles) (done_dialog 1)")
  (action_tile "cancel" "(done_dialog 0)")
  (setq r (start_dialog))
  (unload_dialog id)
  (if (= r 1) (dm:save-cfg))
  (= r 1)
)

;;; ------------------------------------------------------------------
;;; Ve bang
;;; ------------------------------------------------------------------
(defun dm:style () (if (tblsearch "STYLE" (dm:get "STYLE")) (dm:get "STYLE") "Standard"))

(defun dm:line (p1 p2 ly)
  (entmake (list '(0 . "LINE") (cons 8 ly) (cons 10 p1) (cons 11 p2)))
)

(defun dm:text (p s h hal ly wmax / e ed tb w)
  (entmake (list '(0 . "TEXT") (cons 8 ly) (cons 7 (dm:style)) (cons 40 h) (cons 1 s)
                 (cons 10 p) (cons 11 p) (cons 72 hal) (cons 73 2)))
  (if (and wmax (setq e (entlast)) (setq tb (textbox (setq ed (entget e)))))
    (progn
      (setq w (- (car (cadr tb)) (car (car tb))))
      (if (> w wmax)
        (entmod (subst (cons 41 (* (cond ((cdr (assoc 41 ed))) (1.0)) (/ wmax w))) (assoc 41 ed) ed))))
  )
)

(defun dm:hm-p (it) (and (listp it) (= (car it) 'HM)))

(defun dm:draw-column (o f items nr / ws xs x y hh hr ht tot i lt lv lk yy flags yt yb xv j)
  ;; o: goc tren-trai (world); f: don vi / 1 mm giay; nr: so hang
  ;; phan tu items: (stt sohieu ten kho) hoac (HM . "ten hang muc")
  (setq ws (mapcar '(lambda (k) (* f (dm:get k))) '("W1" "W2" "W3" "W4")))
  (setq tot (apply '+ ws) hh (* f (dm:get "HHEAD")) hr (* f (dm:get "HROW")) ht (* f (dm:get "HTEXT")))
  (setq lt (dm:get "LYTEXT") lv (dm:get "LYVIEN") lk (dm:get "LYKE"))
  (setq x (car o) y (cadr o) xs (list x))
  (foreach w ws (setq xs (append xs (list (+ (last xs) w)))))
  ;; hang nao la hang hang muc
  (setq flags (mapcar 'dm:hm-p items))
  (while (< (length flags) nr) (setq flags (append flags (list nil))))
  ;; tieu de cot
  (dm:text (list (+ x (/ tot 2.0)) (+ y (* f (dm:get "HTITLE") 0.9))) (dm:get "TENDM") (* f (dm:get "HTITLE")) 1 lt nil)
  ;; khung ngoai + hang tieu de
  (setq yy (- y hh (* nr hr)))
  (dm:line (list (car xs) y) (list (car xs) yy) lv)
  (dm:line (list (last xs) y) (list (last xs) yy) lv)
  (dm:line (list x y) (list (+ x tot) y) lv)
  (dm:line (list x (- y hh)) (list (+ x tot) (- y hh)) lv)
  (dm:line (list x yy) (list (+ x tot) yy) lv)
  ;; duong doc trong: bo qua cac hang hang muc
  (foreach xv (cdr (reverse (cdr (reverse xs))))
    (dm:line (list xv y) (list xv (- y hh)) lv)
    (setq j 0 yt nil)
    (while (< j nr)
      (if (nth j flags)
        (progn (if yt (dm:line (list xv yt) (list xv (- y hh (* j hr))) lv)) (setq yt nil))
        (if (not yt) (setq yt (- y hh (* j hr)))))
      (setq j (1+ j)))
    (if yt (dm:line (list xv yt) (list xv yy) lv)))
  ;; duong ngang giua cac hang: tren/duoi hang hang muc dung layer vien
  (setq i 1)
  (repeat (max 0 (1- nr))
    (dm:line (list x (- y hh (* i hr))) (list (+ x tot) (- y hh (* i hr)))
             (if (or (nth (1- i) flags) (nth i flags)) lv lk))
    (setq i (1+ i)))
  ;; hang tieu de
  (setq i 0)
  (foreach s '("STT" "S\\U+1ED0 HI\\U+1EC6U" "T\\U+00CAN B\\U+1EA2N V\\U+1EBC" "KH\\U+1ED4")
    (dm:text (list (/ (+ (nth i xs) (nth (1+ i) xs)) 2.0) (- y (/ hh 2.0))) s ht 1 lt (* 0.9 (nth i ws)))
    (setq i (1+ i)))
  ;; du lieu
  (setq i 0)
  (foreach it items
    (setq yy (- y hh (* i hr) (/ hr 2.0)))
    (if (dm:hm-p it)
      (dm:text (list (+ x (* 0.6 ht)) yy) (cdr it) ht 0 lt (- tot (* 1.2 ht)))
      (progn
        (dm:text (list (/ (+ (nth 0 xs) (nth 1 xs)) 2.0) yy) (nth 0 it) ht 1 lt (* 0.9 (nth 0 ws)))
        (dm:text (list (+ (nth 1 xs) (* 0.6 ht)) yy) (nth 1 it) ht 0 lt (- (nth 1 ws) (* 1.2 ht)))
        (dm:text (list (+ (nth 2 xs) (* 0.6 ht)) yy) (nth 2 it) ht 0 lt (- (nth 2 ws) (* 1.2 ht)))
        (dm:text (list (/ (+ (nth 3 xs) (nth 4 xs)) 2.0) yy) (nth 3 it) ht 1 lt (* 0.9 (nth 3 ws)))))
    (setq i (1+ i)))
)

;;; ------------------------------------------------------------------
;;; Tao khung danh muc tu khung cua ban ve
;;; ------------------------------------------------------------------
(defun dm:xform-copy (en base fac d / o)
  ;; sao chep, phong theo base voi he so fac, roi doi di d
  (setq o (vla-copy (vlax-ename->vla-object en)))
  (if (not (equal fac 1.0 1e-9)) (vla-scaleentity o (vlax-3d-point base) fac))
  (vla-move o (vlax-3d-point '(0.0 0.0 0.0)) (vlax-3d-point (list (car d) (cadr d) 0.0)))
  (vlax-vla-object->ename o)
)

(defun dm:set-att (ins-en tag val / done)
  (foreach at (dm:attribs ins-en)
    (if (and (not done) (= (car at) (strcase tag))) (progn (dm:set-text (caddr at) val) (setq done T))))
  done
)

(defun dm:fix-style (en / ed)
  ;; chu Unicode khong hien voi font TCVN3 -> doi sang style Unicode
  (setq ed (entget en))
  (if (and (dm:vnfont-p (dm:font-of-style (cdr (assoc 7 ed)))) (tblsearch "STYLE" (dm:get "STYLE")))
    (entmod (subst (cons 7 (dm:get "STYLE")) (assoc 7 ed) ed)))
)

(defun dm:ask-hm (items / s)
  ;; ten hang muc dat o hang dau danh muc (bo trong = khong co)
  (setq s (getstring T "\nTen hang muc (vd: PHAN HIEN TRANG) <khong co>: "))
  (if (/= (dm:trim s) "") (cons (cons 'HM (dm:trim s)) items) items)
)

(defun dm:cap (wmm hmm / nr nc tot gapw)
  ;; (so-hang so-cot) cua bang trong khung kich thuoc wmm x hmm (mm giay)
  (setq nr (fix (/ (- hmm (dm:get "LETREN") (dm:get "LEDUOI") (dm:get "HHEAD")) (dm:get "HROW"))))
  (setq tot (apply '+ (mapcar 'dm:get '("W1" "W2" "W3" "W4"))) gapw (dm:get "GAP"))
  (setq nc (max 1 (fix (/ (+ (- wmm (dm:get "LETRAI") (dm:get "LEPHAI")) gapw) (+ tot gapw)))))
  (list nr nc)
)

(defun dm:make-sheets (recs items srcover dmrows / T1 pp src fac ins base d sheet fen nb fw0 fh0 cps first ed tagso
                                    W H nr nc o tot gapw chunk col k srcw cap ns n new kn)
  (if srcover
    ;; dung dung khung danh muc da quet: giu kho va ty le cua no
    (progn
      (setq src srcover srcw (max (nth 7 src) (nth 8 src)))
      (setq pp (cond ((assoc (apply 'dm:paper (dm:frame-size src)) *dm-paper*))
                     ((assoc (dm:get "KHO") *dm-paper*))))
      (setq fac 1.0 T1 (/ srcw (cadr pp))))
    (progn
      (setq T1 (dm:get "TYLE"))
      (setq pp (assoc (dm:get "KHO") *dm-paper*))
      ;; khung nguon: khung cung kho, neu khong co thi khung dau tien
      (setq src (vl-some '(lambda (r) (if (= (apply 'dm:paper (dm:frame-size r)) (car pp)) r)) recs))
      (if (not src)
        (progn
          (setq src (car recs))
          (princ (strcat "\nKhong co khung kho " (car pp) " trong ban ve, phong to/thu nho khung " (nth 9 src) "."))))
      (setq srcw (max (nth 7 src) (nth 8 src)))
      (setq fac (/ (* (cadr pp) T1) srcw))))
  (setq ins (nth 2 src))
  ;; phan danh muc ban ve o dau: hang muc + cac khung danh muc
  (if dmrows
    (progn
      (setq cap (dm:cap (/ (* fac (nth 7 src)) T1) (/ (* fac (nth 8 src)) T1)) cap (* (car cap) (cadr cap)))
      (setq ns 1)
      (while (and (> cap 0) (> (+ (length items) 1 ns) (* ns cap))) (setq ns (1+ ns)))
      (setq new (list (cons 'HM (dm:get "HMDM"))) kn 0)
      (repeat ns
        (setq new (append new (list (list "" (dm:so-k kn) (dm:get "TENDM") (car pp)))) kn (1+ kn)))
      (setq n 0 items
        (mapcar '(lambda (it) (if (dm:hm-p it) it (progn (setq n (1+ n)) (cons (dm:pad n 2) (cdr it)))))
                (append new items)))))
  (setq base (getpoint (strcat "\nChon diem dat khung danh muc " (car pp) " 1:" (rtos T1 2 0) " (goc TREN TRAI): ")))
  (if (not base) (exit))
  (setq sheet 0 fw0 (* fac (nth 7 src)) fh0 (* fac (nth 8 src)))
  (while items
    ;; vi tri khung thu sheet
    (setq k (if (= 1 (dm:get "XEPKHUNG"))
              (list (car base) (- (cadr base) (* sheet fh0)))
              (list (+ (car base) (* sheet fw0)) (cadr base))))
    ;; sao khung (tam dat tai cho, sau do doi)
    (setq fen (dm:xform-copy (car src) ins fac '(0.0 0.0)))
    (setq nb (dm:bbox fen))
    (setq d (list (- (car k) (car (car nb))) (- (cadr k) (cadr (cadr nb)))))
    (vla-move (vlax-ename->vla-object fen) (vlax-3d-point '(0.0 0.0 0.0)) (vlax-3d-point (list (car d) (cadr d) 0.0)))
    ;; chu ten + so hieu cua khung nguon
    (setq first T)
    (foreach h (nth 15 src)
      (setq cps (dm:xform-copy (cadddr h) ins fac d))
      (if first
        (progn (dm:set-text cps (dm:get "TENDM")) (dm:fix-style cps) (setq first nil))
        (entdel cps)))
    (if first
      (foreach at (nth 16 src) (if first (progn (dm:set-att fen (car at) (dm:get "TENDM")) (setq first nil)))))
    (if (nth 14 src)
      (progn
        (setq ed (entget (nth 14 src)))
        (if (= "ATTRIB" (cdr (assoc 0 ed)))
          (dm:set-att fen (cdr (assoc 2 ed)) (dm:so-k sheet))
          (dm:set-text (dm:xform-copy (nth 14 src) ins fac d) (dm:so-k sheet)))))
    ;; bang trong khung moi
    (setq nb (dm:bbox fen))
    (setq W (/ (- (car (cadr nb)) (car (car nb))) T1) H (/ (- (cadr (cadr nb)) (cadr (car nb))) T1))
    (setq nr (fix (/ (- H (dm:get "LETREN") (dm:get "LEDUOI") (dm:get "HHEAD")) (dm:get "HROW"))))
    (setq tot (apply '+ (mapcar 'dm:get '("W1" "W2" "W3" "W4"))) gapw (dm:get "GAP"))
    (setq nc (max 1 (fix (/ (+ (- W (dm:get "LETRAI") (dm:get "LEPHAI")) gapw) (+ tot gapw)))))
    (if (< nr 1) (progn (alert "Khung qua nho so voi kich thuoc bang. Kiem tra ty le / kich thuoc bang.") (exit)))
    (setq o (list (+ (car (car nb)) (* T1 (dm:get "LETRAI"))) (- (cadr (cadr nb)) (* T1 (dm:get "LETREN")))))
    (setq col 0)
    (while (< col nc)
      (setq chunk nil)
      (repeat (min nr (length items))
        (setq chunk (append chunk (list (car items))) items (cdr items)))
      (dm:draw-column (list (+ (car o) (* col T1 (+ tot gapw))) (cadr o)) T1 chunk nr)
      (setq col (1+ col)))
    (setq sheet (1+ sheet))
  )
  (princ (strcat "\nDa tao " (itoa sheet) " khung danh muc, moi khung " (itoa nc) " cot x " (itoa nr) " hang."))
)

;;; ------------------------------------------------------------------
;;; Lenh chinh
;;; ------------------------------------------------------------------
(defun c:DMBV (/ *error* doc ss recs msg ranks items i pf)
  (defun *error* (m)
    (if doc (vl-catch-all-apply 'vla-endundomark (list doc)))
    (if (and *dm-dcl* (findfile *dm-dcl*)) (vl-file-delete *dm-dcl*))
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*EXIT*,*HUY*,*BREAK*")))
      (princ (strcat "\nLoi DMBV: " m)))
    (princ)
  )
  (dm:load-cfg)
  (setq *dm-dcl* (dm:write-dcl))
  (if (dm:dialog)
    (progn
      (setq doc (vla-get-activedocument (vlax-get-acad-object)))
      (vla-startundomark doc)
      (princ "\nQuet vung ban ve can lap danh muc, Enter de xac nhan <Enter ngay = toan bo ban ve>: ")
      (setq ss (ssget '((0 . "INSERT"))))
      (if (not ss) (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
      (setq recs (if ss (dm:scan ss)))
      (if (not recs)
        (alert (strcat "Khong tim thay khung nao co ten block: " (dm:get "BLK")))
        (progn
          (setq recs (dm:spatial recs))
          (princ (strcat "\nTim thay " (itoa (length recs)) " khung ban ve."))
          (setq msg (dm:check recs))
          (if (or msg *dm-warn*)
            (alert (strcat "Kiem tra ban ve:\n\n"
                           (apply 'strcat (mapcar '(lambda (s) (strcat s "\n")) (append msg (reverse *dm-warn*))))
                           (if msg "" "\nSo thu tu dung, khong can danh lai."))))
          (if msg
            (progn
              (initget "Co Khong")
              (if (/= "Khong" (getkword "\nDanh lai so thu tu? [Co/Khong] <Co>: "))
                (if (dm:dialog-huong)
                  (progn
                    (setq recs (dm:spatial recs))
                    (dm:renumber recs)
                    (setq recs (dm:spatial (dm:scan ss)))
                    (princ "\nDa danh lai so thu tu."))))))
          (if (<= (dm:get "UPM") 0.0) (progn (dm:calibrate (car recs)) (dm:save-cfg)))
          (setq ranks (dm:prefixes recs))
          (setq recs (dm:sortby recs
                       '(lambda (a b)
                          (if (= (nth 10 a) (nth 10 b))
                            (< (if (nth 11 a) (nth 11 a) 99999) (if (nth 11 b) (nth 11 b) 99999))
                            (< (vl-position (nth 10 a) ranks) (vl-position (nth 10 b) ranks))))))
          (setq items nil i 0 pf nil)
          (foreach r recs
            (if (or (= 1 (dm:get "STTCHUNG")) (= pf (nth 10 r))) (setq i (1+ i)) (setq i 1))
            (setq pf (nth 10 r))
            (setq items (append items (list (list (dm:pad i 2) (nth 17 r) (nth 13 r)
                                                  (apply 'dm:paper (dm:frame-size r)))))))
          (setq items (dm:ask-hm items))
          (dm:make-sheets recs items nil nil)
        )
      )
      (vla-endundomark doc)
    )
  )
  (if (and *dm-dcl* (findfile *dm-dcl*)) (vl-file-delete *dm-dcl*))
  (princ)
)

;;; ------------------------------------------------------------------
;;; Doc bang tu duong ke
;;; ------------------------------------------------------------------
(defun dm:segs (en / ed typ r n i p q)
  ;; cac doan thang cua LINE / LWPOLYLINE / POLYLINE: ((x1 y1) (x2 y2))
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE") (list (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))))
    ((wcmatch typ "LWPOLYLINE,POLYLINE")
     (setq n (vl-catch-all-apply 'vlax-curve-getEndParam (list en)))
     (if (numberp n)
       (progn
         (setq i 0 p (vlax-curve-getPointAtParam en 0))
         (while (<= (1+ i) (+ (fix n) 1e-9))
           (setq q (vlax-curve-getPointAtParam en (1+ i)))
           (if (and p q) (setq r (cons (list p q) r)))
           (setq p q i (1+ i)))))
     (reverse r))
  )
)

(defun dm:uniq (l tol / r)
  ;; sap tang dan, gop cac gia tri gan nhau
  (foreach v (vl-sort l '<)
    (if (or (not r) (> (- v (car r)) tol)) (setq r (cons v r))))
  (reverse r)
)

(defun dm:split-gaps (ys / hts med r cur i)
  ;; tach cac bang xep chong len nhau: khoang ho > 2.5 lan hang thuong
  (setq i 0)
  (while (< (1+ i) (length ys)) (setq hts (cons (- (nth i ys) (nth (1+ i) ys)) hts) i (1+ i)))
  (setq med (dm:median hts) cur (list (car ys)) i 1)
  (while (< i (length ys))
    (if (> (- (nth (1- i) ys) (nth i ys)) (* 2.5 med))
      (setq r (cons (reverse cur) r) cur nil))
    (setq cur (cons (nth i ys) cur) i (1+ i)))
  (reverse (cons (reverse cur) r))
)

(defun dm:detect-tables (ens / cand cov xv hs vs s p q dx dy len maxw tol grp found tabs xs ys x1 x2 y1 y2 g)
  ;; tra ve danh sach bang: (xs ys) ; xs tang dan, ys giam dan
  (foreach en ens
    (if (wcmatch (cdr (assoc 0 (entget en))) "LINE,LWPOLYLINE,POLYLINE")
      (foreach s (dm:segs en)
        (setq p (car s) q (cadr s) dx (abs (- (car q) (car p))) dy (abs (- (cadr q) (cadr p))))
        (setq len (max dx dy))
        (if (> len 0.0)
          (cond
            ((< dy (* 0.001 len)) (setq hs (cons (list (/ (+ (cadr p) (cadr q)) 2.0) (min (car p) (car q)) (max (car p) (car q))) hs)))
            ((< dx (* 0.001 len)) (setq vs (cons (list (/ (+ (car p) (car q)) 2.0) (min (cadr p) (cadr q)) (max (cadr p) (cadr q))) vs)))
          )
        )
      )
    )
  )
  ;; gom duong ngang cung do dai (cung mot bang)
  (foreach h hs
    (setq found nil tol (* 0.01 (- (caddr h) (cadr h))))
    (setq grp (mapcar '(lambda (g)
                         (if (and (not found) (equal (car g) (cadr h) tol) (equal (cadr g) (caddr h) tol))
                           (progn (setq found T) (list (car g) (cadr g) (cons (car h) (caddr g))))
                           g)) grp))
    (if (not found) (setq grp (cons (list (cadr h) (caddr h) (list (car h))) grp)))
  )
  (foreach g grp
    (setq x1 (car g) x2 (cadr g) tol (* 0.002 (- x2 x1)))
    (foreach ys (dm:split-gaps (reverse (dm:uniq (caddr g) tol)))
    (if (>= (length ys) 4)  ; it nhat tieu de + 2 hang
      (progn
        (setq y1 (last ys) y2 (car ys) xs nil)
        ;; duong doc: cong do dai cac doan cung x (duong bi ngat o hang hang muc)
        (setq cand nil)
        (foreach v vs
          (if (and (> (car v) (- x1 tol)) (< (car v) (+ x2 tol))) (setq cand (cons (car v) cand))))
        (foreach xv (dm:uniq cand tol)
          (setq cov 0.0)
          (foreach v vs
            (if (equal (car v) xv tol)
              (setq cov (+ cov (max 0.0 (- (min (caddr v) y2) (max (cadr v) y1)))))))
          (if (>= cov (* 0.3 (- y2 y1))) (setq xs (cons xv xs))))
        (setq tabs (cons (list (dm:uniq (append (list x1 x2) xs) tol) ys) tabs))
      )
    ))
  )
  ;; trai sang phai, tren xuong
  (dm:sortby tabs '(lambda (a b) (if (equal (car (car a)) (car (car b)) 1e-6)
                                   (> (car (cadr a)) (car (cadr b))) (< (car (car a)) (car (car b))))))
)

(defun dm:data-rows (ys / hts med i r)
  ;; bo cac hang tieu de (cao hon hang thuong) o dau bang
  (setq i 0)
  (while (< (1+ i) (length ys)) (setq hts (cons (- (nth i ys) (nth (1+ i) ys)) hts) i (1+ i)))
  (setq hts (reverse hts) med (dm:median hts) i 0)
  (while (and (< i (length hts)) (> (nth i hts) (* 1.15 med))) (setq i (1+ i)))
  (if (= i 0) (setq i 1))  ; luon coi hang dau la tieu de
  (setq r nil)
  (while (< (1+ i) (length ys)) (setq r (cons (list (nth i ys) (nth (1+ i) ys)) r) i (1+ i)))
  (reverse r)
)

(defun dm:cols (xs / n ws tot x0 w r)
  ;; ((x1 x2) cho STT, SOHIEU, TEN, KHO)
  (setq n (1- (length xs)))
  (if (>= n 4)
    (list (list (nth 0 xs) (nth 1 xs)) (list (nth 1 xs) (nth 2 xs))
          (list (nth 2 xs) (nth (1- n) xs)) (list (nth (1- n) xs) (nth n xs)))
    ;; khong du duong doc: chia theo ty le do rong cot trong hop thoai
    (progn
      (setq ws (mapcar 'dm:get '("W1" "W2" "W3" "W4")) tot (apply '+ ws))
      (setq x0 (car xs) w (- (last xs) (car xs)))
      (foreach c ws
        (setq r (append r (list (list x0 (+ x0 (* w (/ c tot)))))) x0 (+ x0 (* w (/ c tot)))))
      r)
  )
)

;;; ------------------------------------------------------------------
;;; DMBVGOP - gop cac bang danh muc co san thanh mot danh muc
;;; ------------------------------------------------------------------
(defun dm:read-table (tb texts / rows cs r it cell hits)
  ;; tra ve ((stt sohieu ten kho) ...) cua cac hang co chu
  (setq rows (dm:data-rows (cadr tb)) cs (dm:cols (car tb)))
  (foreach rw rows
    (setq it nil)
    (foreach cl cs
      (setq cell "")
      (if cl
        (progn
          (setq hits (vl-remove-if-not
                       '(lambda (t1) (and (> (car t1) (car cl)) (< (car t1) (cadr cl))
                                          (< (cadr t1) (car rw)) (> (cadr t1) (cadr rw))))
                       texts))
          (setq hits (dm:sortby hits '(lambda (p q) (< (car p) (car q)))))
          (setq cell (dm:join hits))))
      (setq it (append it (list cell))))
    (cond
      ;; hang tieu de bang (STT / SO HIEU / TEN BAN VE / KHO) cua bang ben duoi
      ((or (= (dm:norm (car it)) "STT")
           (= (dm:norm (cadr it)) "S\\U+1ED0 HI\\U+1EC6U")
           (= (dm:norm (caddr it)) "T\\U+00CAN B\\U+1EA2N V\\U+1EBC"))
       nil)
      ;; dong khung danh muc cu (DMBV:..) -> se lap lai
      ((and (dm:so-prefix (dm:get "SODM")) (= (dm:so-prefix (cadr it)) (dm:so-prefix (dm:get "SODM"))))
       nil)
      ;; hang hang muc: co chu nhung STT khong phai so va khong co so hieu
      ((and (vl-some '(lambda (c) (/= c "")) it)
            (not (wcmatch (car it) "#,##,###,####"))
            (= (cadr it) ""))
       (setq hits (vl-remove-if-not
                    '(lambda (t1) (and (> (car t1) (car (car tb))) (< (car t1) (last (car tb)))
                                       (< (cadr t1) (car rw)) (> (cadr t1) (cadr rw)))) texts))
       (setq hits (dm:join (dm:sortby hits '(lambda (p q) (< (car p) (car q))))))
       ;; bo chu tieu de "DANH MUC BAN VE" va hang muc danh muc cu
       (if (not (member (dm:norm hits) (list (dm:norm (dm:get "TENDM")) (dm:norm (dm:get "HMDM"))
                                             "DANH M\\U+1EE4C B\\U+1EA2N V\\U+1EBC")))
         (setq r (cons (cons 'HM hits) r))))
      ((vl-some '(lambda (c) (/= c "")) (cdr it)) (setq r (cons it r))))
  )
  (reverse r)
)

(defun dm:frame-of-table (r / fr ss recs)
  ;; r: "rec" cua bang (minx maxy w h o vi tri 5..8)
  (setq fr (dm:frame-at (list (+ (nth 5 r) (/ (nth 7 r) 2.0)) (- (nth 6 r) (/ (nth 8 r) 2.0)))))
  (if fr
    (progn
      (setq ss (ssadd fr (ssadd)) *dm-noskip* T recs (dm:scan ss) *dm-noskip* nil)
      (car recs)))
)

(defun dm:ask-dm (/ s)
  (setq s (getstring T (strcat "\nTen hang muc danh muc <" (dm:esc->str (dm:get "HMDM")) ">: ")))
  (if (/= (dm:trim s) "") (dm:set "HMDM" (dm:trim s)))
  (setq s (getstring (strcat "\nSo hieu khung danh muc dau tien <" (dm:get "SODM") ">: ")))
  (if (/= (dm:trim s) "") (dm:set "SODM" (dm:trim s)))
  (dm:save-cfg)
)

(defun dm:src-frame (/ ss recs pp r)
  ;; khung nguon de sao: uu tien khung danh muc cu (so hieu = SODM), cung kho
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
  (setq *dm-noskip* T)
  (setq recs (if ss (dm:scan ss)))
  (setq *dm-noskip* nil)
  (if recs
    (progn
      (if (<= (dm:get "UPM") 0.0) (progn (dm:calibrate (car recs)) (dm:save-cfg)))
      (setq pp (dm:get "KHO"))
      (cond
        ((vl-some '(lambda (r) (if (and (= (strcase (nth 9 r)) (strcase (dm:get "SODM")))
                                        (= (apply 'dm:paper (dm:frame-size r)) pp)) r)) recs))
        ((vl-some '(lambda (r) (if (= (apply 'dm:paper (dm:frame-size r)) pp) r)) recs))
        (T (car recs))))
  )
)

(defun c:DMBVGOP (/ *error* doc ss i en ens texts tabs recs items n src tb)
  (defun *error* (m)
    (if doc (vl-catch-all-apply 'vla-endundomark (list doc)))
    (if (and *dm-dcl* (findfile *dm-dcl*)) (vl-file-delete *dm-dcl*))
    (setq *dm-pfx* "" *dm-noskip* nil)
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*EXIT*,*HUY*,*BREAK*")))
      (princ (strcat "\nLoi DMBVGOP: " m)))
    (princ)
  )
  (dm:load-cfg)
  (setq *dm-dcl* (dm:write-dcl))
  (setq *dm-pfx* "G")
  (if (dm:dialog-huong)
    (progn
      (setq doc (vla-get-activedocument (vlax-get-acad-object)))
      (vla-startundomark doc)
      (princ "\nQuet chon cac bang danh muc can gop, Enter de xac nhan: ")
      (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,TEXT,MTEXT"))))
      (if ss
        (progn
          (setq i 0 ens nil texts nil)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i) ens (cons en ens))
            (if (wcmatch (cdr (assoc 0 (entget en))) "TEXT,MTEXT")
              (progn (setq tb (dm:text-of en)) (if (/= (caddr tb) "") (setq texts (cons tb texts))))))
          (setq tabs (dm:detect-tables ens))
          ;; "rec" gia cho dm:spatial: minx maxy w h o vi tri 5 6 7 8, du lieu o vi tri 9
          (foreach tb tabs
            (setq recs (cons (list nil nil nil nil nil (car (car tb)) (car (cadr tb))
                                   (- (last (car tb)) (car (car tb))) (- (car (cadr tb)) (last (cadr tb)))
                                   (dm:read-table tb texts)) recs)))
          (setq recs (dm:spatial recs))
          (setq *dm-pfx* "")
          (setq items nil n 0)
          (foreach r recs
            (foreach it (nth 9 r)
              (if (dm:hm-p it)
                (setq items (append items (list it)))
                (setq n (1+ n) items (append items (list (cons (dm:pad n 2) (cdr it))))))))
          (princ (strcat "\nDoc duoc " (itoa (length recs)) " bang, " (itoa n) " ban ve."))
          (foreach it items
            (princ (if (dm:hm-p it) (strcat "\n  [" (cdr it) "]")
                     (strcat "\n  " (nth 0 it) "  " (nth 1 it) "  " (nth 2 it) "  " (nth 3 it)))))
          (cond
            ((not items) (alert "Khong doc duoc bang danh muc nao trong vung chon."))
            (T
             ;; khung danh muc chua bang dau tien -> lay kho, ty le, block
             (setq src (dm:frame-of-table (car recs)))
             (if (and src (<= (dm:get "UPM") 0.0)) (progn (dm:calibrate src) (dm:save-cfg)))
             (dm:ask-dm)
             (if src
               (dm:make-sheets nil items src T)
               (if (setq src (dm:src-frame))
                 (dm:make-sheets (list src) items nil T)
                 (alert (strcat "Khong tim thay khung nao co ten block: " (dm:get "BLK")))))))
        )
      )
      (vla-endundomark doc)
    )
  )
  (setq *dm-pfx* "")
  (if (and *dm-dcl* (findfile *dm-dcl*)) (vl-file-delete *dm-dcl*))
  (princ)
)

(dm:load-cfg)
(dm:def-aliases)
(princ (strcat "\nDMBV.lsp da nap. Lenh: DMBV" (if (dm:alias-ok (dm:get "LT1")) (strcat " (" (dm:get "LT1") ")") "")
               " lap danh muc, DMBVGOP" (if (dm:alias-ok (dm:get "LT2")) (strcat " (" (dm:get "LT2") ")") "")
               " gop danh muc."))
(princ)
