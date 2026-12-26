(in-package :cli-protocol)

(defun %edit-distance (a b)
  "Edits from A to B, case-insensitive: insert, delete or replace a character,
or swap two neighbours."
  (let ((d (make-array (list (1+ (length a)) (1+ (length b))))))
    (dotimes (i (1+ (length a))) (setf (aref d i 0) i))
    (dotimes (j (1+ (length b))) (setf (aref d 0 j) j))
    (loop for i from 1 to (length a)
          do (loop for j from 1 to (length b)
                   do (flet ((same (x y) (char-equal (char a (- i x)) (char b (- j y)))))
                        (setf (aref d i j)
                              (min (1+ (aref d (1- i) j))
                                   (1+ (aref d i (1- j)))
                                   (+ (aref d (1- i) (1- j)) (if (same 1 1) 0 1))))
                        (when (and (> i 1) (> j 1) (same 1 2) (same 2 1))
                          (setf (aref d i j)
                                (min (aref d i j) (1+ (aref d (- i 2) (- j 2)))))))))
    (aref d (length a) (length b))))

(defun closest-name (name names)
  "The one of NAMES a user who typed NAME most likely meant, or NIL when none
is near: NAME itself, else the shortest that begins with NAME (two characters
or more), else the first of the fewest edits away, at most one per three
characters of NAME. Case does not count."
  (flet ((best (candidates key)
           (when candidates
             (first (stable-sort (copy-list candidates) #'< :key key)))))
    (let ((limit (max 1 (floor (length name) 3))))
      (when (> (length name) 1)
        (or (find name names :test #'string-equal)
            (best (remove-if-not (lambda (n) (eql (mismatch name n :test #'char-equal)
                                                  (length name)))
                                 names)
                  #'length)
            (best (remove-if (lambda (n) (> (%edit-distance name n) limit)) names)
                  (lambda (n) (%edit-distance name n))))))))
