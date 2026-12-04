;;; test-check-rose-tests.el --- Tests for test-check-rose -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'ert)
(require 'test-check-rose)

(defun test-check-rose-tests--nat (n)
  "Rose tree of N whose children are the naturals below N, smallest first."
  (test-check-rose-make
   n (test-check-rose--seq-map #'test-check-rose-tests--nat
                               (test-check-rose--seq-from-list
                                (number-sequence 0 (1- n))))))

(defun test-check-rose-tests--tree (rose &optional depth)
  "Return ROSE as nested lists (ROOT CHILD...) down to DEPTH levels, default 2."
  (let ((depth (or depth 2)))
    (cons (test-check-rose-root rose)
          (and (< 0 depth)
               (mapcar (lambda (child) (test-check-rose-tests--tree child (1- depth)))
                       (test-check-rose-children rose))))))

(defun test-check-rose-tests--roots (rose)
  "Return the roots of the children of ROSE."
  (mapcar #'test-check-rose-root (test-check-rose-children rose)))

(ert-deftest test-check-rose-lazy-seq-is-memoized ()
  (let* ((calls 0)
         (seq (test-check-rose--lazy-seq
                (setq calls (1+ calls))
                (cons 1 nil))))
    (should (equal '(1) (test-check-rose--seq-to-list seq)))
    (should (equal '(1) (test-check-rose--seq-to-list seq)))
    (should (= 1 calls))))

(ert-deftest test-check-rose-lazy-seq-ops ()
  (let ((seq (test-check-rose--seq-from-list '(1 2 3 4))))
    (should (equal '(2 4 6 8)
                   (test-check-rose--seq-to-list (test-check-rose--seq-map (lambda (x) (* 2 x)) seq))))
    (should (equal '(2 4)
                   (test-check-rose--seq-to-list (test-check-rose--seq-filter #'cl-evenp seq))))
    (should (equal '(1 2 3 4 1 2 3 4)
                   (test-check-rose--seq-to-list (test-check-rose--seq-concat seq seq))))
    (should (equal '(1 1 2 1 2 3)
                   (test-check-rose--seq-to-list
                    (test-check-rose--seq-mapcat
                     (lambda (n) (test-check-rose--seq-from-list (number-sequence 1 (1- n))))
                     seq))))
    (should (null (test-check-rose--seq-to-list nil)))))

(ert-deftest test-check-rose-filter-skips-long-runs ()
  (let ((seq (test-check-rose--seq-from-list (number-sequence 1 20000))))
    (should (equal '(20000)
                   (test-check-rose--seq-to-list
                    (test-check-rose--seq-filter (lambda (n) (= n 20000)) seq))))))

(ert-deftest test-check-rose-children-are-lazy ()
  (let* ((made nil)
         (rose (test-check-rose-make
                0 (test-check-rose--seq-map
                   (lambda (n) (setq made (cons n made)) (test-check-rose-pure n))
                   (test-check-rose--seq-from-list '(1 2 3))))))
    (should (null made))
    (should (= 1 (test-check-rose-root
                  (car (test-check-rose--force (test-check-rose-lazy-children rose))))))
    (should (equal '(1) made))))

(ert-deftest test-check-rose-pure-and-fmap ()
  (should (equal '(7) (test-check-rose-tests--tree (test-check-rose-pure 7))))
  (should (equal '(30 (0) (10 (0)) (20 (0) (10)))
                 (test-check-rose-tests--tree
                  (test-check-rose-fmap (lambda (n) (* 10 n)) (test-check-rose-tests--nat 3))))))

(ert-deftest test-check-rose-filter-prunes-subtrees ()
  (should (equal '(4 (1) (3 (1)))
                 (test-check-rose-tests--tree
                  (test-check-rose-filter #'cl-oddp (test-check-rose-tests--nat 4))))))

(ert-deftest test-check-rose-join-puts-outer-shrinks-first ()
  (let ((rose (test-check-rose-bind
               (test-check-rose-tests--nat 1)
               (lambda (n) (test-check-rose-fmap (lambda (m) (list n m))
                                                 (test-check-rose-tests--nat 1))))))
    (should (equal '((1 1) ((0 1) ((0 0))) ((1 0)))
                   (test-check-rose-tests--tree rose)))))

(ert-deftest test-check-rose-zip-shrinks-one-position-at-a-time ()
  (let ((rose (test-check-rose-zip #'identity
                                   (list (test-check-rose-tests--nat 2)
                                         (test-check-rose-tests--nat 1)))))
    (should (equal '(2 1) (test-check-rose-root rose)))
    (should (equal '((0 1) (1 1) (2 0)) (test-check-rose-tests--roots rose)))
    (should (null (test-check-rose-children
                   (test-check-rose-zip #'identity nil))))))

(ert-deftest test-check-rose-shrink-coll-removes-then-shrinks ()
  (let ((rose (test-check-rose-shrink-coll
               #'identity (mapcar #'test-check-rose-pure '(a b c d)))))
    (should (equal '(a b c d) (test-check-rose-root rose)))
    (should (equal '(() (c d) (a b) (b c d) (a c d) (a b d) (a b c))
                   (test-check-rose-tests--roots rose))))
  (let ((rose (test-check-rose-shrink-coll
               #'vconcat (list (test-check-rose-tests--nat 1) (test-check-rose-tests--nat 2)))))
    (should (equal '([] [2] [1] [0 2] [1 0] [1 1])
                   (test-check-rose-tests--roots rose)))))

(ert-deftest test-check-rose-shrink-coll-keeps-min-count ()
  (let ((rose (test-check-rose-shrink-coll
               #'identity (mapcar #'test-check-rose-pure '(a b c d e)) 3)))
    (should (equal '((c d e) (a b e) (b c d e) (a c d e) (a b d e) (a b c e) (a b c d))
                   (test-check-rose-tests--roots rose)))
    (should (seq-every-p (lambda (child) (<= 3 (length (test-check-rose-root child))))
                         (test-check-rose-children rose)))))

(provide 'test-check-rose-tests)
;;; test-check-rose-tests.el ends here
