(in-package #:voxelite)

;;; PNG minimal, sans dépendance : RGBA 8 bits, lignes filtrées « Sub », données
;;; zlib compressées par DEFLATE-FIXED (codes de Huffman fixes, LZ77). Pour la
;;; texture palette des exports et les planches de sprites.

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
  (let ((a 1) (b 0) (octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (declare (type (simple-array (unsigned-byte 8) (*)) octets)
             (type (unsigned-byte 32) a b)
             (optimize speed))
    ;; Somme par paquets de 5552 octets : B ne peut pas déborder 32 bits avant le modulo.
    (loop with n = (length octets)
          for start of-type fixnum from 0 below n by 5552
          do (loop for i of-type fixnum from start below (min n (+ start 5552))
                   do (setf a (+ a (aref octets i)) b (+ b a)))
             (setf a (mod a 65521) b (mod b 65521)))
    (logior (ash b 16) a)))

;;; DEFLATE (RFC 1951) en un seul bloc à codes de Huffman fixes : pas de table à
;;; écrire, assez pour les grands aplats et les zones vides des planches. LZ77 :
;;; fenêtre de 32 Kio, chaînes de hachage sur 3 octets (au plus 16 essais).

(defparameter +length-bases+
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter +length-extra+
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter +distance-bases+
  #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
    4097 6145 8193 12289 16385 24577))
(defparameter +distance-extra+
  #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defun reverse-bits (code length)
  (let ((r 0))
    (dotimes (i length r)
      (setf r (logior (ash r 1) (ldb (byte 1 i) code))))))

(defvar *fixed-literal-codes*
  ;; Pour les symboles 0 à 287 : (code inversé . longueur), prêt à écrire bit de poids faible d'abord.
  (let ((table (make-array 288)))
    (dotimes (s 288 table)
      (multiple-value-bind (code length)
          (cond ((< s 144) (values (+ #x30 s) 8))
                ((< s 256) (values (+ #x190 (- s 144)) 9))
                ((< s 280) (values (- s 256) 7))
                (t (values (+ #xc0 (- s 280)) 8)))
        (setf (aref table s) (cons (reverse-bits code length) length))))))

(defvar *length-symbols*
  ;; Pour une longueur 3 à 258 : (symbole, bits en plus, valeur en plus).
  (let ((table (make-array 259 :initial-element nil)))
    (loop for code from 0 below 29
          for base = (aref +length-bases+ code)
          for extra = (aref +length-extra+ code)
          do (loop for length from base below (min 259 (+ base (ash 1 extra)))
                   unless (aref table length)
                     do (setf (aref table length) (list (+ 257 code) extra (- length base)))))
    table))

(defun deflate-fixed (data)
  "DATA (octets) compressé en un flux DEFLATE brut, un seul bloc à codes fixes."
  (let* ((data (coerce data '(simple-array (unsigned-byte 8) (*))))
         (n (length data))
         (out (make-array (+ 64 (ceiling (* 9 n) 8)) :element-type '(unsigned-byte 8)))
         (fill 0) (accumulator 0) (bits 0)
         (head (make-array 32768 :element-type 'fixnum :initial-element -1))
         (prev (make-array 32768 :element-type 'fixnum :initial-element -1))
         (literals *fixed-literal-codes*)
         (lengths *length-symbols*))
    (declare (type (simple-array (unsigned-byte 8) (*)) data out)
             (type (simple-array fixnum (*)) head prev)
             (type simple-vector literals lengths)
             (type fixnum n fill bits)
             (type (unsigned-byte 62) accumulator)
             (optimize speed))
    (labels ((put (value count)
               (declare (type fixnum value count))
               (setf accumulator (logior accumulator (ash value bits)))
               (incf bits count)
               (loop while (>= bits 8)
                     do (setf (aref out fill) (logand accumulator #xff)
                              accumulator (ash accumulator -8))
                        (incf fill)
                        (decf bits 8)))
             (symbol (s)
               (let ((entry (svref literals s)))
                 (put (car entry) (cdr entry))))
             (hash (i)
               (declare (type fixnum i))
               (logand (logxor (ash (aref data i) 10) (ash (aref data (+ i 1)) 5) (aref data (+ i 2)))
                       #x7fff))
             (insert (i)
               (declare (type fixnum i))
               (when (< (+ i 2) n)
                 (let ((h (hash i)))
                   (setf (aref prev (logand i #x7fff)) (aref head h)
                         (aref head h) i)))))
      (put 1 1)                         ; dernier bloc
      (put 1 2)                         ; codes fixes
      (let ((i 0))
        (declare (type fixnum i))
        (loop while (< i n)
              do (let ((best 0) (distance 0))
                   (declare (type fixnum best distance))
                   (when (< (+ i 2) n)
                     (let ((candidate (aref head (hash i)))
                           (limit (min 258 (- n i))))
                       (declare (type fixnum candidate limit))
                       (loop repeat 16
                             while (and (>= candidate 0) (> candidate (- i 32768)) (< best limit))
                             do (let ((length 0))
                                  (declare (type fixnum length))
                                  (loop while (and (< length limit)
                                                   (= (aref data (+ candidate length)) (aref data (+ i length))))
                                        do (incf length))
                                  (when (> length best)
                                    (setf best length distance (- i candidate))))
                                (let ((next (aref prev (logand candidate #x7fff))))
                                  (setf candidate (if (< next candidate) next -1))))))
                   (cond ((>= best 3)
                          (destructuring-bind (s extra value) (svref lengths best)
                            (symbol s)
                            (put value extra))
                          (let ((code (loop for c of-type fixnum from 29 downto 0
                                            when (>= distance (the fixnum (svref +distance-bases+ c)))
                                              return c)))
                            (declare (type fixnum code))
                            (put (reverse-bits code 5) 5)
                            (put (- distance (the fixnum (svref +distance-bases+ code)))
                                 (svref +distance-extra+ code)))
                          (loop repeat best do (insert i) (incf i)))
                         (t (symbol (aref data i))
                            (insert i)
                            (incf i))))))
      (symbol 256)                      ; fin du bloc
      (when (plusp bits) (put 0 (- 8 bits)))
      (subseq out 0 fill))))

(defun zlib-deflate (data)
  "DATA dans un flux zlib compressé (DEFLATE-FIXED)."
  (concat-octets (octets #x78 #x01) (deflate-fixed data) (u32-be (adler32 data))))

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

(defun zlib-deflate (data)
  "DATA dans un flux zlib compressé (DEFLATE-FIXED)."
  (concat-octets (octets #x78 #x01) (deflate-fixed data) (u32-be (adler32 data))))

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
    ;; Filtre 1 (Sub) : chaque octet moins celui du pixel à sa gauche ; un aplat
    ;; devient une suite de zéros.
    (let ((rgba (coerce rgba '(simple-array (unsigned-byte 8) (*))))
          (stride (* 4 width)))
      (declare (type (simple-array (unsigned-byte 8) (*)) rgba raw) (type fixnum stride)
               (optimize speed))
      (dotimes (y height)
        (let ((row (* y (1+ stride))) (source (* y stride)))
          (declare (type fixnum row source))
          (setf (aref raw row) 1)
          (dotimes (x stride)
            (setf (aref raw (+ row 1 x))
                  (if (< x 4)
                      (aref rgba (+ source x))
                      (logand #xff (- (aref rgba (+ source x)) (aref rgba (+ source x -4))))))))))
    (concat-octets (octets 137 80 78 71 13 10 26 10)
                   (png-chunk "IHDR" (concat-octets (u32-be width) (u32-be height) (octets 8 6 0 0 0)))
                   (png-chunk "IDAT" (zlib-deflate raw))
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
