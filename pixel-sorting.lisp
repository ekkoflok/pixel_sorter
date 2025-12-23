
(defun slice ()
 (print "Please enter the the desired bit-size:")
  (let ((size (read))) (divisible? (bin-read size))
    (print "Please enter one of the options listed above: ")
    (let ((slices (read)))
      (pixel-sort size slices)
      (print "DONE!")
      (print "Opening the GIMP!.....")
      (print "Time to enjoy your freshly sliced pile of pixels!")
      (gimp size slices))))


(defun random-slice ()
  (let*1 (rval (random 1023)
               l (div-test (length (bin-read rval)))
               sval (nth (random (length l)) l))
         (pixel-sort rval sval)
         (gimp rval sval)
         (format t "Slicing your pixels, my Lord.~% Byte size being ~A and slice size ~A"
                 rval sval)))


;; (progn (gimp size slices)
;;            (print "Would you like to keep your masterpiece?")
;;            (print "Please answer with: [Y]es/ [N]o")
;;            (let1 (answer (read))
;;             (print answer)))


;;Macro to generalize the creation of sorting functions
(defmacro gen-sort (size slices filename fn &rest rest)
  `(write-bin (flatten
               (,fn (group (coerce (bin-read ,size)
                                   'list)
                           ,slices)
                    ,@rest))
              ,size ,filename)) 

(defun pixel-sort (size slices)
  (gen-sort size slices (fng size slices) sort #'> :key #'sumlist))

(defun sumlist (lst) (reduce #'+ lst))

(defun random-sort (size slices)
  (gen-sort size (fng size slices) slices nshuffle))


(defun write-bin (seq size filename)
  (with-open-file 
      (s filename
         :direction :output 
         :element-type `(unsigned-byte ,size) 
         :if-exists :supersede) 
    (write-sequence seq s))) 

(defun bin-read (size)
  (with-open-file (s "img.bin"
                     :direction :input 
                     :element-type `(unsigned-byte ,size)) 
    (let ((seq (make-array (file-length s))))
      (read-sequence seq s)
      seq)))


(defun flatten (structure)
  (cond ((null structure) nil)
        ((atom structure) (list structure))
        (t (mapcan #'flatten structure))))

(defun group (seq size)
  (loop for i below (length seq)
        by size
        collect (subseq seq i (+ size i))))

(defun divisible? (seq)
  (let ((lngth (length seq)))
    (format t "~A is divisible by: ~%" lngth)
    (dotimes (n lngth)    
      (if (< (mod lngth (1+ n)) 1)
          (format t "~A, " (1+ n))
            ;(format t "8756 is NOT divisible by ~A!~%" n)
          ))))

(defun div-test (lst)
  (let1 (l nil)
    (dotimes (i lst)
      (if (= (mod lst (1+ i)) 0)
          (setq l (cons (1+ i) l))
          nil))
    l))

(defun nshuffle (sequence)
  (loop for i from (length sequence) downto 2
        do (rotatef (elt sequence (random i))
                    (elt sequence (1- i))))
  sequence)

;;Format name generator
(defun fng (size slices)
  (let ((a (format nil "Sorted_~A_~A.data" size slices))) a))

(defun gimp (size slices)
  (sb-ext:run-program "/usr/bin/gimp-2.10" `(,(fng size slices))))



(defmacro jpg->bin (in out)
  `(sb-ext:run-program "./jpg->bin.sh" '(,in ,out)))

(defmacro bin->jpg (in out)
  `(sb-ext:run-program "./bin->jpg.sh" '(,in ,out)))

(defmacro bin->jpg2 (in depth slices)
  (let ((filename (format nil "~A_~A.jpg" depth slices)))
    `(sb-ext:run-program "./bin->jpg.sh" '(,in ,filename))))



;;Utilities:

(defmacro with-gensyms (syms &body body)
  `(let ,(mapcar #'(lambda (s)
                     `(,s (gensym)))
          syms)
     ,@body))

(defmacro mac (&body body)
  `(pprint (macroexpand-1 ',@body)))

(defmacro macall (&body body)
  `(pprint (macroexpand ',@body)))

(defmacro let1 (vars &body body)
  `(let (,@(group vars 2))
     ,@body))

(defmacro let*1 (vars &body body)
  `(let* (,@(group vars 2))
     ,@body))


(defmacro glet (vars &body body)
  `(with-gensyms 
      ,(mapcar #'(lambda (x) (identity (car x))) (group vars 2))
     (let1 (,@vars)
        ,@body)))

;; (glet (a 10 b 20 c 30)
;;   ...body...
;;   )


;;Work in progress:
(defun move-block (seq)
    (let*
     ((width 6)
      (height 3)
      (block-width 2)
      (block-height 3)
      (offset 4)
      (source 0)
      (destination (+ offset source))
      (start 0)
      (end (length seq)))
      (loop for i from start to (- end width) by width 
          do (dotimes (j block-width)
               (swap-pixels (+ i j) (+ offset i j) seq)))))

(defun swap-it (length)
  (let* ((lst (gen-list length))
         )
    (move-block lst)
    (FORMAT T "\"~%~{~<~%~,40:;~2d ~> ~} ~%\"" LST)))

(defun reference (length)
  (let ((l (gen-list length)))
    (print-table 10 l)))

(defun swap-pixels (from to lst)
  (let ((l lst)) (rotatef (nth from l) (nth to l))
    l))

(defun gen-list (length)
  (loop for i below length collect i))

(defun print-as-table (collumns lst)
  (let ((col (* collumns 4)))
    (format t "~{~<~%~,16:;~2d ~> ~}" lst)))


(defmacro print-table (collumns lst)
    (let ((col (* 4 collumns)))
      `(format t ,(concatenate 'string 
                               "\"~%~{~<~%~,"
                               (format nil "~d"  col)
                               ":;~2d ~> ~} ~%\"")
               ,lst)))

#|


(defun tmpprint ()
  (let ((col 33))
    (princ "\"~{~<~%~,")
    (princ  col)
    (princ ":;~2d~>~}\"")))

(defmacro jpg->bin (in-file out-file)
  `(sb-ext:run-program "./jpg->bin.sh" 
   ,(format t "'(\" ~S.jpg ~S.bin\" )" in-file out-file)))


(defmacro jpg->bin (in-file out-file)
  (let
      ((names (concatenate 'string (string-downcase (string in-file))
                           " " (string out-file))))
    `(sb-ext:run-program "./jpg->bin.sh" '(,names))))

 |#
;;magick -size 800X350 -depth 8 RGB:out.bin sorted-44.jpg
;; (sb-ext:run-program "./convert.sh" '(" "))
       #|
;;---------
;;Sort a list of lists by the sum of each sublist
(sort '((68 26 95) (16 89 33) (17 51 55)) #'<
      :key #'(lambda (lst)
                   (reduce #'+ lst)))

;;TODO: Cons the remainder to the list to use arbitrary list groupings
;; automate the generation of examples
;; automate conversion with imagemagick
;; shuffle the list 


(defun flatten (lst)
  (let ((out '()))
    (cond
      ((null lst) out)
      ((listp lst) (cons (car lst) out))
      ((atom lst)) (cons lst out))
    (flatten (cdr out))))

|# 


#|
(defmacro glettest (andet)
  (glet (name "valdemar" greeting "hej!")
     `(format t "~A ~A og så: ~A" ,greeting ,name ,andet)))


(let1 (name "En ko spiser pik")
           (glet (name "valdemar" greeting "hej!")
    (format t "~A ~A og så: ~A" greeting name andet)))
|#
