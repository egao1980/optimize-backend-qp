(in-package #:optimize-backend-qp)

;;; Exact linear algebra over the rationals, as much as the active-set method
;;; needs. A vector is a simple vector of rationals, a matrix a simple vector
;;; of rows. Zero is tested exactly: there is no tolerance anywhere.

(defun dot (a b)
  "The inner product of the vectors A and B."
  (declare (type simple-vector a b))
  (let ((sum 0))
    (dotimes (i (length a) sum)
      (let ((p (svref a i)))
        (unless (eql p 0)
          (incf sum (* p (svref b i))))))))

(defun along (x step d)
  "The point X + STEP D, a fresh vector."
  (declare (type simple-vector x d) (type rational step))
  (let ((point (copy-seq x)))
    (dotimes (i (length point) point)
      (incf (svref point i) (* step (svref d i))))))

(defun combine (vectors coefficients n)
  "The sum of the VECTORS, a list of vectors of length N, each times its
coefficient in the vector COEFFICIENTS."
  (let ((sum (make-array n :initial-element 0)))
    (loop for vector in vectors
          for coefficient across coefficients
          unless (eql coefficient 0)
            do (dotimes (i n)
                 (incf (svref sum i) (* coefficient (svref vector i)))))
    sum))

(defun row-reduce (matrix columns)
  "Gauss-Jordan elimination on the first COLUMNS columns of MATRIX, in place;
the columns after them follow. Afterwards the rows that are not zero in
those columns come first, in reduced echelon form. Returns the list of their
pivot columns, in order: its length is the rank."
  (declare (type simple-vector matrix) (type (integer 0) columns))
  (let ((rank 0)
        (pivots '()))
    (dotimes (column columns (nreverse pivots))
      (let ((found (position-if (lambda (row) (/= 0 (svref row column)))
                                matrix :start rank)))
        (when found
          (rotatef (svref matrix rank) (svref matrix found))
          (let* ((row (svref matrix rank))
                 (pivot (svref row column)))
            (unless (eql pivot 1)
              (dotimes (j (length row))
                (setf (svref row j) (/ (svref row j) pivot))))
            (dotimes (i (length matrix))
              (unless (= i rank)
                (let* ((other (svref matrix i))
                       (factor (svref other column)))
                  (unless (eql factor 0)
                    (dotimes (j (length row))
                      (let ((entry (svref row j)))
                        (unless (eql entry 0)
                          (decf (svref other j) (* factor entry))))))))))
          (push column pivots)
          (incf rank))))))

(defun kernel-basis (matrix pivots columns)
  "A basis of the vectors that the first COLUMNS columns of MATRIX send to
zero, MATRIX being reduced by ROW-REDUCE with the pivot columns PIVOTS: one
vector of length COLUMNS for each column without a pivot, in order."
  (loop for free below columns
        unless (member free pivots)
          collect (let ((vector (make-array columns :initial-element 0)))
                    (setf (svref vector free) 1)
                    (loop for pivot in pivots
                          for i from 0
                          do (setf (svref vector pivot)
                                   (- (svref (svref matrix i) free))))
                    vector)))

(defun null-space (rows n)
  "A basis, a list of vectors, of the vectors of length N orthogonal to every
one of ROWS, a list of vectors. With no rows it is the unit vectors."
  (let* ((matrix (map 'simple-vector #'copy-seq rows))
         (pivots (row-reduce matrix n)))
    (kernel-basis matrix pivots n)))

(defun independent-subset (vectors n)
  "The positions in VECTORS, a list of vectors of length N, of its first
maximal linearly independent subfamily: a vector is kept when it is not a
combination of the ones before it."
  (let* ((m (length vectors))
         (matrix (make-array n)))
    (dotimes (i n)
      (setf (svref matrix i)
            (map 'simple-vector (lambda (vector) (svref vector i)) vectors)))
    (row-reduce matrix m)))

(defun combination (vectors target)
  "The coefficients, a list, that write the vector TARGET as a combination
of VECTORS, a list of linearly independent vectors that span it."
  (let* ((m (length vectors))
         (n (length target))
         (matrix (make-array n)))
    (dotimes (i n)
      (let ((row (make-array (1+ m))))
        (loop for vector in vectors
              for j from 0
              do (setf (svref row j) (svref vector i)))
        (setf (svref row m) (svref target i)
              (svref matrix i) row)))
    (let ((pivots (row-reduce matrix m)))
      (unless (and (= (length pivots) m)
                   (loop for i from m below n
                         always (eql 0 (svref (svref matrix i) m))))
        (error "optimize-backend-qp: the working rows do not span the gradient."))
      (loop for i below m
            collect (svref (svref matrix i) m)))))

(defun solve-symmetric (matrix rhs)
  "Solve MATRIX u = RHS for a symmetric MATRIX. Two values: a solution and
T; or, when there is none, a vector that MATRIX sends to zero and that is not
orthogonal to RHS, and NIL. MATRIX is not changed."
  (let* ((k (length rhs))
         (augmented (make-array k)))
    (dotimes (i k)
      (let ((row (make-array (1+ k))))
        (replace row (svref matrix i))
        (setf (svref row k) (svref rhs i)
              (svref augmented i) row)))
    (let ((pivots (row-reduce augmented k)))
      (if (loop for i from (length pivots) below k
                always (eql 0 (svref (svref augmented i) k)))
          (let ((solution (make-array k :initial-element 0)))
            (loop for pivot in pivots
                  for i from 0
                  do (setf (svref solution pivot) (svref (svref augmented i) k)))
            (values solution t))
          (values (or (find-if (lambda (vector) (/= 0 (dot vector rhs)))
                               (kernel-basis augmented pivots k))
                      (error "optimize-backend-qp: the reduced system is not symmetric."))
                  nil)))))
