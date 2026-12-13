(defclass <shape> () ())
(defclass <group> (<shape>) ((shapes :initarg shapes :reader group-shapes)))
(defclass <transform-context> (<shape>)
    ((shape :initarg shape :reader transformed-shape)
     (scale :initarg scale :reader transformation-scale)))
(defclass <line> (<shape>)
    ((length :initarg length :reader line-length)))
(defclass <surface> (<shape>)
    ((color :initarg color :reader shape-color))
    (:abstractp t))
(defclass <triangle> (<surface>)
    ((side :initarg side :reader triangle-side)))
(defclass <rect> (<surface>) 
    ((width :initarg width :reader rect-width)
     (height :initarg height :reader rect-height)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric compute-area (shape))

(defmethod compute-area ((s <line>))
    0)

(defmethod compute-area ((s <triangle>))
    (let ((l (triangle-side s)))
        (div (* l l) 2)))

(defmethod compute-area ((s <rect>))
    (* (rect-width s) (rect-height s)))

(defmethod compute-area ((s <group>))
    (fold (group-shapes s) 0 (lambda (sum el) (+ sum (compute-area el)))))

(defmethod compute-area ((s <transform-context>))
    (* (transformation-scale s) (compute-area (transformed-shape s))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric combine (shape1 shape2))

(defmethod combine ((s1 <line>) (s2 <line>))
    (create (class <line>)
        'length (+ (line-length s1) (line-length s2))))

(defmethod combine ((s1 <triangle>) (s2 <triangle>))
    (if (and (eq (shape-color s1) (shape-color s2))
             (= (triangle-side s1) (triangle-side s2)))
        (create (class <rect>)
            'width (triangle-side s1)
            'height (triangle-side s1)
            'color (shape-color s1))
        (call-next-method)))

(defmethod combine ((s1 <rect>) (s2 <rect>))
    (cond
        ((not (equal (shape-color s1) (shape-color s2)))
         (call-next-method))
        ((= (rect-width s1) (rect-height s1))
         (create (class <rect>)
            'width (rect-width s1)
            'height (+ (rect-height s1) (rect-height s2))
            'color (shape-color s1)))
        ((= (rect-height s1) (rect-height s1))
         (create (class <rect>)
            'width (+ (rect-width s1) (rect-width s2))
            'height (rect-height s1)
            'color (shape-color s1)))
        (t (call-next-method))))

(defmethod combine ((s1 <transform-context>) (s2 <transform-context>))
    (if (= (transformation-scale s1) (transformation-scale s2))
        (create (class <transform-context>)
            'scale (transformation-scale s1) 
            'shape (combine (transformed-shape s1) 
                            (transformed-shape s2)))
        (call-next-method)))

(defmethod combine ((s1 <group>) (s2 <group>))
    (let* ((lst1 (group-shapes s1))
           (lst2 (group-shapes s2))
           (lst (append lst1 lst2)))
      (create (class <group>)
        'shapes lst)))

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
            ((< n 20)
             (create (class <line>)
                'length (+ 1 (mod (rand) 3))))
            ((< n 40)
             (create (class <triangle>)
                'side (* 2 (+ 1 (mod (rand) 3)))
                'color (if (= 0 (mod (rand) 2)) 'red 'blue)))
            ((< n 60)
             (create (class <rect>)
                'width (* 2 (+ 1 (mod (rand) 3)))
                'height (* 2 (+ 1 (mod (rand) 3)))
                'color (if (= 0 (mod (rand) 2)) 'red 'blue)))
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

(defun do-main (shapes)
    (let* ((area1 (seq-of-shapes-area shapes))
           (shapes2 (transpose-vec-of-shapes shapes))
           (area2 (seq-of-shapes-area shapes2))
           (shapes3 (transpose-vec-of-shapes shapes2))
           (area3 (seq-of-shapes-area shapes3)))
        (format (standard-output) "Area1: ~A~%Area2: ~A~%Area3: ~A~%" area1 area2 area3)))

(let ((shapes (generate-vec-of-shapes 500000)))
    (for ((i 0 (+ i 1)))
     ((> i 10))
     (do-main shapes)))
