(in-package :cli-protocol/tests)

(deftest closest-name-suggests-what-was-meant
  (let ((names '("system" "lisp" "coverage" "coverage-min" "overlay" "os")))
    (flet ((closest (name) (cli-protocol:closest-name name names)))
      (ok (equal "lisp" (closest "lips")) "two characters swapped")
      (ok (equal "system" (closest "sytem")) "one missing")
      (ok (equal "system" (closest "systems")) "one too many")
      (ok (equal "system" (closest "SYSTEM")) "case does not count")
      (ok (equal "coverage" (closest "cov")) "the start of a name: the shortest that begins so")
      (ok (equal "coverage" (closest "coverage")) "the name itself before a longer one")
      (ok (equal "coverage-min" (closest "coverage-mni")))
      (ok (null (closest "jobs")) "nothing near")
      (ok (null (closest "x")) "one letter is near everything short")
      (ok (null (closest ""))))
    (ok (null (cli-protocol:closest-name "lisp" '())))))

(deftest closest-name-prefers-the-nearest-then-the-first
  (ok (equal "bat" (cli-protocol:closest-name "bat" '("cat" "bat"))))
  (ok (equal "cat" (cli-protocol:closest-name "dat" '("cat" "bat")))))
