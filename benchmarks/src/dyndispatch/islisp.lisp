(defclass <shape> () ())
(defclass <point> (<shape>) ())
(defclass <line> (<shape>) ())
(defclass <triangle> (<shape>) ())
(defclass <square> (<shape>) ())
(defclass <pentagon> (<shape>) ())
(defclass <group> (<shape>) ((shapes :initarg shapes :reader group-shapes)))
(defclass <transform-context> (<shape>)
    ((shape :initarg shape :reader transformed-shape)
     (scale :initarg scale :reader transformation-scale)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric print (shape))

(defmethod print ((s <point>)) "point")
(defmethod print ((s <line>)) "line")
(defmethod print ((s <triangle>)) "triangle")
(defmethod print ((s <square>)) "square")
(defmethod print ((s <pentagon>)) "pentagon")
(defmethod print ((s <group>))
    (let ((strs (mapcar (lambda (shape) (string-append (print shape) ";")) (group-shapes s))))
        (apply #'string-append "Group: " strs)))
(defmethod print ((s <transform-context>))
    (string-append "Transf x" (convert (transformation-scale s) <string>) ": " (print (transformed-shape s)) ";"))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric compute-area (shape))

(defmethod compute-area ((s <point>))
    0)

(defmethod compute-area ((s <line>))
    0)

(defmethod compute-area ((s <triangle>))
    1)

(defmethod compute-area ((s <square>))
    2)

(defmethod compute-area ((s <pentagon>))
    3)

(defmethod compute-area ((s <group>))
    (fold (group-shapes s) 0 (lambda (sum el) (+ sum (compute-area el)))))

(defmethod compute-area ((s <transform-context>))
    (* (transformation-scale s) (compute-area (transformed-shape s))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric combine (shape1 shape2))

(defmethod combine ((s1 <point>) (s2 <point>))
    s1)

(defmethod combine ((s1 <point>) (s2 <shape>))
    s2)

(defmethod combine ((s1 <shape>) (s2 <point>))
    s1)

(defmethod combine ((s1 <line>) (s2 <line>))
    s1)

(defmethod combine ((s1 <triangle>) (s2 <triangle>))
    (create (class <square>)))

(defmethod combine ((s1 <triangle>) (s2 <square>))
    (create (class <pentagon>)))

(defmethod combine ((s1 <square>) (s2 <triangle>))
    (create (class <pentagon>)))

(defmethod combine ((s1 <transform-context>) (s2 <transform-context>))
    (if (= (transformation-scale s1) (transformation-scale s2))
        (create (class <transform-context>)
            'scale (transformation-scale s1) 
            'shape (combine (transformed-shape s1) 
                            (transformed-shape s2)))
        (call-next-method)))

(defmethod combine ((s1 <shape>) (s2 <shape>))
    (create (class <group>) 'shapes (list s1 s2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric fold (collection init reducer))

(defmethod fold ((collection <list>) init reducer)
  (for ((list collection (cdr list))
        (result init (funcall reducer result (car list))))
       ((null list) result)))

(defmethod fold ((collection <basic-vector>) init reducer)
  (for ((i 0 (+ i 1))
        (result init (funcall reducer result (elt collection i))))
       ((>= i (length collection)) result)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; toy prng impl
(defglobal prev-rand 234567)

;; returns 0 - 99
(defun rand ()
    ;; constants stolen from glibc
    (let ((new-rand (mod (+ (* prev-rand 1103515245) 12345) 2147483648)))
        (setf prev-rand new-rand)
        (mod new-rand 100)))

(defun iota (n)
  (for ((list nil (cons i list))
        (i n (- i 1)))
       ((< i 0) list)))

(defun generate-shape ()
    (let ((n (rand)))
        (cond 
            ((< n 10)
             (create (class <point>)))
            ((< n 20)
             (create (class <line>)))
            ((< n 30)
             (create (class <triangle>)))
            ((< n 50)
             (create (class <square>)))
            ((< n 70)
             (create (class <pentagon>)))
            ((< n 80)
             (let* ((size (+ 1 (mod (rand) 3)))
                    (shapes (mapcar (lambda (ignored) (generate-shape)) (iota size))))
                (create (class <group>) 'shapes shapes)))
            (t
             (let* ((scale (+ 1 (mod (rand) 3))))
                (create (class <transform-context>) 'shape (generate-shape) 'scale scale))))))

(defun generate-vec-of-shapes (n)
    (let ((vec (create-vector n)))
        (for ((i 0 (+ i 1)))
             ((>= i (length vec)) vec)
          (setf (elt vec i) (generate-shape)))))

(defun seq-of-shapes-area (seq)
    (fold seq 0 (lambda (area shape) (+ area (compute-area shape)))))

(defun transpose-vec-of-shapes (shapes)
    (let ((vec (create-vector (div (length shapes) 2))))
        (for ((i 0 (+ i 1)))
             ((>= i (length vec)) vec)
          (let* ((s1 (elt shapes (* 2 i)))
                 (s2 (elt shapes (+ (* 2 i) 1)))
                 (combined (combine s1 s2)))
            (setf (elt vec i) combined)))))

(defun do-main ()
    (let* ((shapes (generate-vec-of-shapes 2000000))
           (area1 (seq-of-shapes-area shapes))
           (area2 (seq-of-shapes-area (transpose-vec-of-shapes shapes))))
        (format (standard-output) "Area1: ~A~%Area2: ~A~%" area1 area2)))

(do-main)
