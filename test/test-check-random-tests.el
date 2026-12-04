;;; test-check-random-tests.el --- Tests for test-check-random -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'test-check-random)

(defun test-check-random-tests--longs (seed n)
  "Return one `test-check-random-long' draw from each of N splits of SEED."
  (mapcar #'test-check-random-long
          (test-check-random-split-n (test-check-random-make seed) n)))

(ert-deftest test-check-random-same-seed-same-value ()
  (should (= (test-check-random-long (test-check-random-make 42))
             (test-check-random-long (test-check-random-make 42))))
  (should-not (= (test-check-random-long (test-check-random-make 42))
                 (test-check-random-long (test-check-random-make 43)))))

(ert-deftest test-check-random-unseeded-generators-differ ()
  (should-not (= (test-check-random-long (test-check-random-make))
                 (test-check-random-long (test-check-random-make)))))

(ert-deftest test-check-random-long-covers-64-bits ()
  (let ((xs (test-check-random-tests--longs 1 1000)))
    (should (seq-every-p (lambda (x) (and (<= 0 x) (< x (ash 1 64)))) xs))
    (should (< 400 (seq-count (lambda (x) (<= (ash 1 63) x)) xs) 600))
    (should (< 400 (seq-count #'cl-oddp xs) 600))))

(ert-deftest test-check-random-split-halves-are-independent ()
  (let* ((rng (test-check-random-make 7))
         (halves (test-check-random-split rng))
         (draws (list (test-check-random-long rng)
                      (test-check-random-long (car halves))
                      (test-check-random-long (cdr halves)))))
    (should (= 3 (length (seq-uniq draws))))))

(ert-deftest test-check-random-split-n ()
  (let ((rng (test-check-random-make 3)))
    (should (null (test-check-random-split-n rng 0)))
    (should (equal (list rng) (test-check-random-split-n rng 1)))
    (should (= 5000 (length (test-check-random-split-n rng 5000)))))
  (let ((xs (test-check-random-tests--longs 3 2000)))
    (should (= 2000 (length (seq-uniq xs))))))

(ert-deftest test-check-random-double-in-unit-interval ()
  (let ((xs (mapcar #'test-check-random-double
                    (test-check-random-split-n (test-check-random-make 5) 2000))))
    (should (seq-every-p (lambda (x) (and (floatp x) (<= 0.0 x) (< x 1.0))) xs))
    (should (< 0.45 (/ (apply #'+ xs) (length xs)) 0.55))))

(ert-deftest test-check-random-uniform-bounds ()
  (let* ((rngs (test-check-random-split-n (test-check-random-make 9) 2000))
         (xs (mapcar (lambda (r) (test-check-random-uniform r -3 3)) rngs)))
    (should (equal (number-sequence -3 3) (sort (seq-uniq xs) #'<))))
  (should (= 5 (test-check-random-uniform (test-check-random-make 1) 5 5)))
  (should-error (test-check-random-uniform (test-check-random-make 1) 3 2)))

(ert-deftest test-check-random-uniform-is-balanced ()
  (let* ((rngs (test-check-random-split-n (test-check-random-make 11) 10000))
         (xs (mapcar (lambda (r) (test-check-random-uniform r 0 9)) rngs)))
    (dotimes (bucket 10)
      (should (< 850 (seq-count (lambda (x) (= x bucket)) xs) 1150)))))

(ert-deftest test-check-random-uniform-beyond-64-bits ()
  (let* ((top (expt 2 100))
         (rngs (test-check-random-split-n (test-check-random-make 13) 200))
         (xs (mapcar (lambda (r) (test-check-random-uniform r 0 top)) rngs)))
    (should (seq-every-p (lambda (x) (<= 0 x top)) xs))
    (should (seq-some (lambda (x) (< (ash 1 64) x)) xs))
    (should (= (1- (ash 1 64))
               (test-check-random-uniform (test-check-random-make 1)
                                          (1- (ash 1 64)) (1- (ash 1 64)))))))

(provide 'test-check-random-tests)
;;; test-check-random-tests.el ends here
