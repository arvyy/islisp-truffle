(defclass <shape> () ())
(defclass <point> (<shape>) ())
(defclass <line> (<shape>) ())
(defclass <triangle> (<shape>) ())
(defclass <square> (<shape>) ())
(defclass <pentagon> (<shape>) ())
(defclass <group> (<shape>) ((shapes :initarg :shapes :reader group-shapes)))
(defclass <transform-context> (<shape>)
    ((shape :initarg :shape :reader transformed-shape)
     (scale :initarg :scale :reader transformation-scale)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric shape-print (shape))

(defmethod shape-print ((s <point>)) "point")
(defmethod shape-print ((s <line>)) "line")
(defmethod shape-print ((s <triangle>)) "triangle")
(defmethod shape-print ((s <square>)) "square")
(defmethod shape-print ((s <pentagon>)) "pentagon")
(defmethod shape-print ((s <group>))
    (let ((strs (mapcar (lambda (shape) (concatenate 'string (shape-print shape) ";")) (group-shapes s))))
        (apply #'concatenate 'string "Group: " strs)))
(defmethod shape-print ((s <transform-context>))
    (concatenate 'string "Transf x" (princ-to-string (transformation-scale s)) ": " (shape-print (transformed-shape s)) ";"))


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
    (make-instance '<square>))

(defmethod combine ((s1 <triangle>) (s2 <square>))
    (make-instance '<pentagon>))

(defmethod combine ((s1 <square>) (s2 <triangle>))
    (make-instance '<pentagon>))

(defmethod combine ((s1 <transform-context>) (s2 <transform-context>))
    (if (= (transformation-scale s1) (transformation-scale s2))
        (make-instance '<transform-context>
            :scale (transformation-scale s1)
            :shape (combine (transformed-shape s1)
                            (transformed-shape s2)))
        (call-next-method)))

(defmethod combine ((s1 <shape>) (s2 <shape>))
    (make-instance '<group> :shapes (list s1 s2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric fold (collection init reducer))

(defmethod fold ((collection list) init reducer)
  (do ((list collection (cdr list))
        (result init (funcall reducer result (car list))))
       ((null list) result)))

(defmethod fold ((collection vector) init reducer)
  (do ((i 0 (+ i 1))
        (result init (funcall reducer result (elt collection i))))
       ((>= i (length collection)) result)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; toy prng impl
(defparameter prev-rand 234567)

;; returns 0 - 99
(defun rand ()
    ;; constants stolen from glibc
    (let ((new-rand (mod (+ (* prev-rand 1103515245) 12345) 2147483648)))
        (setf prev-rand new-rand)
        (mod new-rand 100)))

(defun iota (n)
  (do ((list nil (cons i list))
        (i n (- i 1)))
       ((< i 0) list)))

(defun generate-shape ()
    (let ((n (rand)))
        (cond
            ((< n 10)
             (make-instance '<point>))
            ((< n 20)
             (make-instance '<line>))
            ((< n 30)
             (make-instance '<triangle>))
            ((< n 50)
             (make-instance '<square>))
            ((< n 70)
             (make-instance '<pentagon>))
            ((< n 80)
             (let* ((size (+ 1 (mod (rand) 3)))
                    (shapes (mapcar (lambda (ignored) (generate-shape)) (iota size))))
                (make-instance '<group> :shapes shapes)))
            (t
             (let* ((scale (+ 1 (mod (rand) 3))))
                (make-instance '<transform-context> :shape (generate-shape) :scale scale))))))

(defun generate-vec-of-shapes (n)
    (let ((vec (make-array n)))
        (do ((i 0 (+ i 1)))
             ((>= i (length vec)) vec)
          (setf (elt vec i) (generate-shape)))))

(defun seq-of-shapes-area (seq)
    (fold seq 0 (lambda (area shape) (+ area (compute-area shape)))))

(defun transpose-vec-of-shapes (shapes)
    (let ((vec (make-array (truncate (length shapes) 2))))
        (do ((i 0 (+ i 1)))
             ((>= i (length vec)) vec)
          (let* ((s1 (elt shapes (* 2 i)))
                 (s2 (elt shapes (+ (* 2 i) 1)))
                 (combined (combine s1 s2)))
            (setf (elt vec i) combined)))))

(defun do-main ()
    (let* ((shapes (generate-vec-of-shapes 2000000))
           (area1 (seq-of-shapes-area shapes))
           (area2 (seq-of-shapes-area (transpose-vec-of-shapes shapes))))
        (format *standard-output* "Area1: ~A~%Area2: ~A~%" area1 area2)))

(do-main)
