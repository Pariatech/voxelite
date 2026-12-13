(in-package #:voxelite)

;;; PNG minimal, sans dépendance : RGBA 8 bits, données zlib en blocs « stockés »
;;; (sans compression). Pour la texture palette des exports (256 × 1).

(defvar *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c) (logxor #xedb88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun crc32 (octets &optional (crc 0))
  (let ((c (logxor crc #xffffffff)))
    (loop for o across octets
          do (setf c (logxor (aref *crc-table* (logand (logxor c o) #xff)) (ash c -8))))
    (logxor c #xffffffff)))

(defun adler32 (octets)
  (let ((a 1) (b 0))
    (loop for o across octets
          do (setf a (mod (+ a o) 65521) b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun octets (&rest values)
  (coerce values '(vector (unsigned-byte 8))))

(defun u32-be (n)
  (octets (ldb (byte 8 24) n) (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n)))

(defun concat-octets (&rest vectors)
  (let ((out (make-array (reduce #'+ vectors :key #'length) :element-type '(unsigned-byte 8)))
        (i 0))
    (dolist (v vectors out)
      (replace out v :start1 i)
      (incf i (length v)))))

(defun png-chunk (type data)
  (let ((type-octets (map '(vector (unsigned-byte 8)) #'char-code type)))
    (concat-octets (u32-be (length data)) type-octets data
                   (u32-be (crc32 (concat-octets type-octets data))))))

(defun zlib-stored (data)
  "DATA dans un flux zlib de blocs non compressés (65 535 octets au plus chacun)."
  (let ((blocks '()))
    (loop for start from 0 by 65535
          for end = (min (length data) (+ start 65535))
          for last = (= end (length data))
          do (let ((n (- end start)))
               (push (concat-octets (octets (if last 1 0) (ldb (byte 8 0) n) (ldb (byte 8 8) n)
                                            (ldb (byte 8 0) (lognot n)) (ldb (byte 8 8) (lognot n)))
                                    (subseq data start end))
                     blocks))
          until last)
    (apply #'concat-octets (octets #x78 #x01) (append (nreverse blocks) (list (u32-be (adler32 data)))))))

(defun png-octets (width height rgba)
  "Fichier PNG d'une image WIDTH × HEIGHT, RGBA (4 octets par pixel, ligne du haut d'abord)."
  (let ((raw (make-array (* height (1+ (* 4 width))) :element-type '(unsigned-byte 8)
                                                    :initial-element 0)))
    ;; Chaque ligne commence par le filtre 0 (aucun).
    (dotimes (y height)
      (replace raw rgba :start1 (1+ (* y (1+ (* 4 width)))) :start2 (* y 4 width) :end2 (* (1+ y) 4 width)))
    (concat-octets (octets 137 80 78 71 13 10 26 10)
                   (png-chunk "IHDR" (concat-octets (u32-be width) (u32-be height) (octets 8 6 0 0 0)))
                   (png-chunk "IDAT" (zlib-stored raw))
                   (png-chunk "IEND" (octets)))))

(defun palette-png (palette)
  "La palette (256 couleurs ARGB) en PNG 256 × 1 ; l'index 0 est transparent."
  (let ((rgba (make-array 1024 :element-type '(unsigned-byte 8))))
    (dotimes (i 256)
      (let ((argb (aref palette i)))
        (setf (aref rgba (* 4 i)) (ldb (byte 8 16) argb)
              (aref rgba (+ 1 (* 4 i))) (ldb (byte 8 8) argb)
              (aref rgba (+ 2 (* 4 i))) (ldb (byte 8 0) argb)
              (aref rgba (+ 3 (* 4 i))) (if (zerop i) 0 255))))
    (png-octets 256 1 rgba)))

(defun write-octets (octets path)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets s))
  path)
