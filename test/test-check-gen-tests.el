;;; test-check-gen-tests.el --- Tests for test-check-gen -*- lexical-binding: t; -*-

;;; Commentary:

;; Written with the shorthands a user file would have.

;;; Code:

(require 'ert)
(require 'test-check-gen)

(define-error 'test-check-gen-tests-error "Test error")

(defun test-check-gen-tests--values (generator size n &optional seed)
  "Return N values from GENERATOR at SIZE, from SEED (1)."
  (mapcar (lambda (rnd) (rose/root (gen/-call generator rnd size)))
          (test-check-random-split-n (test-check-random-make (or seed 1)) n)))

(defun test-check-gen-tests--rose (generator size seed)
  "Return the rose tree GENERATOR makes at SIZE from SEED."
  (gen/-call generator (test-check-random-make seed) size))

(defun test-check-gen-tests--child-roots (rose)
  "Return the roots of the children of ROSE."
  (mapcar #'rose/root (rose/children rose)))

(defun test-check-gen-tests--error-message (form-fn)
  "Return the message of the error FORM-FN signals."
  (condition-case err (progn (funcall form-fn) nil)
    (error (error-message-string err))))

(ert-deftest test-check-gen-generator-predicate ()
  (should (gen/generator? gen/nat))
  (should-not (gen/generator? 'gen/nat))
  (should-not (gen/generator? 42)))

(ert-deftest test-check-gen-return-fmap-bind ()
  (should (equal '(42 42 42) (gen/sample (gen/return 42) 3)))
  (should (null (rose/children (test-check-gen-tests--rose (gen/return 42) 10 1))))
  (should (seq-every-p #'stringp (gen/sample (gen/fmap #'number-to-string gen/nat))))
  (should (seq-every-p (lambda (v) (= (length v) 3))
                       (gen/sample (gen/bind (gen/return 3)
                                             (lambda (n) (gen/vector gen/boolean n))))))
  (should-error (gen/fmap #'identity 'gen/nat))
  (should-error (gen/generate (gen/bind gen/nat (lambda (n) n)))))

(ert-deftest test-check-gen-choose ()
  (should (equal (number-sequence 5 10)
                 (sort (seq-uniq (test-check-gen-tests--values (gen/choose 5 10) 0 500)) #'<)))
  (should (= 5 (car (test-check-gen-tests--child-roots
                     (test-check-gen-tests--rose (gen/choose 5 10) 0 3)))))
  (should (= -6 (car (test-check-gen-tests--child-roots
                      (test-check-gen-tests--rose (gen/choose -10 -6) 0 3)))))
  (should (= 0 (car (test-check-gen-tests--child-roots
                     (test-check-gen-tests--rose (gen/choose -10 10) 0 4)))))
  (should-error (gen/choose 3 2))
  (should-error (gen/choose 1.5 3)))

(ert-deftest test-check-gen-int-rose-halves-toward-target ()
  (should (equal '(0 50 75 88 94 97 99)
                 (test-check-gen-tests--child-roots (gen/-int-rose 100 0))))
  (should (equal '(0 -50 -75 -88 -94 -97 -99)
                 (test-check-gen-tests--child-roots (gen/-int-rose -100 0))))
  (should (equal '(5 8 9) (test-check-gen-tests--child-roots (gen/-int-rose 10 5)))))

(ert-deftest test-check-gen-large-integer-grows-with-size ()
  (dolist (size '(0 1 2 5 10 30))
    (let ((bound (max 1 (ash 1 (1- size)))))
      (should (seq-every-p (lambda (x) (<= (abs x) bound))
                           (test-check-gen-tests--values gen/large-integer size 300)))))
  (let ((big (test-check-gen-tests--values gen/large-integer 200 300)))
    (should (seq-every-p (lambda (x) (<= (- (ash 1 63)) x (1- (ash 1 63)))) big))
    (should (seq-some (lambda (x) (< (ash 1 62) (abs x))) big))))

(ert-deftest test-check-gen-large-integer-bounds ()
  (let ((gen (gen/large-integer* '(:min 9000 :max 10000))))
    (should (seq-every-p (lambda (x) (<= 9000 x 10000))
                         (test-check-gen-tests--values gen 200 300)))
    (should (seq-every-p (lambda (x) (<= 9000 x 9002))
                         (test-check-gen-tests--values gen 1 50)))
    (should (= 9000 (car (test-check-gen-tests--child-roots
                          (test-check-gen-tests--rose gen 100 2))))))
  (should (seq-every-p (lambda (x) (<= x -5))
                       (test-check-gen-tests--values (gen/large-integer* '(:max -5)) 100 200)))
  (should-error (gen/large-integer* '(:min 2 :max 1))))

(ert-deftest test-check-gen-nat-and-small-integer ()
  (should (seq-every-p (lambda (x) (<= 0 x 7)) (test-check-gen-tests--values gen/nat 7 200)))
  (should (seq-every-p (lambda (x) (<= -7 x 7))
                       (test-check-gen-tests--values gen/small-integer 7 200)))
  (should (memql -7 (test-check-gen-tests--values gen/small-integer 7 500)))
  (should (equal '(0) (seq-uniq (test-check-gen-tests--values gen/nat 0 20)))))

(ert-deftest test-check-gen-boolean ()
  (let ((values (test-check-gen-tests--values gen/boolean 10 100)))
    (should (memq t values))
    (should (memq nil values)))
  (should (equal '(nil) (test-check-gen-tests--child-roots
                         (test-check-gen-tests--rose gen/boolean 0 (seq-find
                                                                    (lambda (seed)
                                                                      (gen/generate gen/boolean 0 seed))
                                                                    (number-sequence 1 50)))))))

(ert-deftest test-check-gen-elements ()
  (should (seq-every-p (lambda (x) (memq x '(:foo :bar :baz)))
                       (gen/sample (gen/elements [:foo :bar :baz]) 50)))
  (should (equal '(?a ?b ?c) (sort (seq-uniq (gen/sample (gen/elements "abc") 100)) #'<)))
  (should (equal '(a b) (sort (seq-uniq (gen/sample (gen/elements '(a b)) 50))
                              (lambda (x y) (string< x y)))))
  (let ((rose (test-check-gen-tests--rose (gen/elements '(:a :b :c :d)) 0 5)))
    (unless (eq :a (rose/root rose))
      (should (eq :a (car (test-check-gen-tests--child-roots rose))))))
  (should (equal "Cannot call elements with an empty collection"
                 (test-check-gen-tests--error-message (lambda () (gen/elements nil))))))

(ert-deftest test-check-gen-one-of ()
  (let ((values (gen/sample (gen/one-of [gen/boolean (gen/return :x)]) 100)))
    (should (memq :x values))
    (should (seq-every-p (lambda (v) (memq v '(nil t :x))) values)))
  (let ((gens (list (gen/return 1) (gen/return 2))))
    (should (equal '(1 2) (sort (seq-uniq (gen/sample (gen/one-of gens) 50)) #'<))))
  (should (equal "Cannot call one-of with an empty collection"
                 (test-check-gen-tests--error-message (lambda () (gen/one-of nil)))))
  (should-error (gen/one-of '(gen/nat))))

(ert-deftest test-check-gen-frequency ()
  (let ((values (gen/sample (gen/frequency [[1 (gen/return :rare)] [9 (gen/return :common)]]) 1000)))
    (should (< 30 (seq-count (lambda (v) (eq v :rare)) values) 200)))
  (should-not (memq :never (gen/sample (gen/frequency [[0 (gen/return :never)]
                                                       [1 (gen/return :always)]])
                                       200)))
  (should (equal '(:a) (seq-uniq (gen/sample (gen/frequency (list (list 2 (gen/return :a)))) 20))))
  (should (equal "Cannot call frequency without a non-zero weight"
                 (test-check-gen-tests--error-message
                  (lambda () (gen/frequency [[0 gen/nat]]))))))

(ert-deftest test-check-gen-such-that ()
  (should (seq-every-p #'cl-evenp (test-check-gen-tests--values (gen/such-that #'cl-evenp gen/nat 100) 30 100)))
  (should (equal '(6 6 6 6 6 6 6 7 8 9)
                 (gen/sample (gen/such-that (lambda (n) (< 5 n)) (gen/sized #'gen/return)))))
  (should (equal "Couldn't satisfy such-that predicate after 10 tries."
                 (test-check-gen-tests--error-message
                  (lambda () (gen/generate (gen/such-that #'ignore gen/nat))))))
  (should (equal "Couldn't satisfy such-that predicate after 3 tries."
                 (test-check-gen-tests--error-message
                  (lambda () (gen/generate (gen/such-that #'ignore gen/nat 3))))))
  (should (equal '(test-check-gen-tests-error 4)
                 (condition-case err
                     (gen/generate (gen/such-that
                                    #'ignore gen/nat
                                    (list :max-tries 4
                                          :ex-fn (lambda (data)
                                                   (list 'test-check-gen-tests-error
                                                         (plist-get data :max-tries))))))
                   (test-check-gen-tests-error err))))
  (let ((rose (test-check-gen-tests--rose (gen/such-that #'cl-evenp gen/large-integer) 100 7)))
    (should (seq-every-p #'cl-evenp (test-check-gen-tests--child-roots rose)))))

(ert-deftest test-check-gen-double ()
  (let ((values (test-check-gen-tests--values gen/double 50 2000)))
    (should (seq-every-p #'floatp values))
    (should (seq-some #'isnan values))
    (should (memql 1.0e+INF values))
    (should (memql -1.0e+INF values)))
  (let ((values (test-check-gen-tests--values (gen/double* '(:NaN? nil :infinite? nil)) 200 2000)))
    (should (seq-every-p #'gen/-finite-p values))
    (should (seq-some (lambda (x) (< 1e100 (abs x))) values)))
  (should (seq-every-p (lambda (x) (< (abs x) 4.0))
                       (seq-filter #'gen/-finite-p (test-check-gen-tests--values gen/double 0 500))))
  (let ((values (test-check-gen-tests--values (gen/double* '(:min 0.3 :max 0.7)) 100 500)))
    (should (seq-some #'isnan values))
    (should (seq-every-p (lambda (x) (<= 0.3 x 0.7)) (seq-remove #'isnan values))))
  (let ((values (test-check-gen-tests--values (gen/double* '(:min 100.0 :NaN? nil)) 100 500)))
    (should (seq-every-p (lambda (x) (<= 100.0 x)) values))
    (should (memql 1.0e+INF values))
    (should-not (memql -1.0e+INF values))))

(ert-deftest test-check-gen-double-shrink-candidates ()
  (should (equal '(0.0 0.5 0.75 0.765625)
                 (test-check-gen-tests--child-roots (gen/-double-rose 0.7734375 0.0))))
  (should (equal '(0.0 511.0 767.0 895.0 959.0 991.0 1007.0 1015.0 1019.0 1021.0
                       1021.5 1021.75)
                 (take 12 (test-check-gen-tests--child-roots (gen/-double-rose 1022.0 0.0)))))
  (should (equal '(0.0 -0.5 -0.75)
                 (take 3 (test-check-gen-tests--child-roots (gen/-double-rose -1.0 0.0)))))
  (should (seq-every-p (lambda (c) (and (< c 1e300) (= c (ftruncate c))))
                       (test-check-gen-tests--child-roots (gen/-double-rose 1e300 0.0))))
  (should (equal '(0.0 1022.0 1022.5 1022.75 1022.875 1022.90625 1022.9140625)
                 (test-check-gen-tests--child-roots (gen/-double-rose 1022.91796875 0.0))))
  (should (equal (list 0.0 gen/-max-double)
                 (test-check-gen-tests--child-roots (gen/-double-rose 1.0e+INF 0.0))))
  (should (equal '(0.0) (test-check-gen-tests--child-roots (gen/-double-rose 0.0e+NaN 0.0))))
  (should (equal '(0.0 1.0e+INF -1.0e+INF)
                 (test-check-gen-tests--child-roots
                  (gen/-double-rose 0.0e+NaN 0.0 '(1.0e+INF -1.0e+INF)))))
  (should (equal '(0.3 0.5 0.625) (test-check-gen-tests--child-roots (gen/-double-rose 0.6875 0.3))))
  (let ((roots (test-check-gen-tests--child-roots (gen/-double-rose 0.55 0.3))))
    (should (equal '(0.3 0.5 0.53125) (take 3 roots)))
    (should (seq-every-p (lambda (x) (and (<= 0.3 x) (< x 0.55))) roots)))
  (should (equal '(0.3 1.0 368.0 551.0)
                 (take 4 (test-check-gen-tests--child-roots (gen/-double-rose 734.0 0.3)))))
  (should (equal '(-0.3 -1.0 -368.0)
                 (take 3 (test-check-gen-tests--child-roots (gen/-double-rose -734.0 -0.3)))))
  (should (null (rose/children (gen/-double-rose 0.0 0.0)))))

(ert-deftest test-check-gen-vector-and-list ()
  (let ((values (test-check-gen-tests--values (gen/vector gen/nat) 6 300)))
    (should (seq-every-p #'vectorp values))
    (should (seq-every-p (lambda (v) (<= (length v) 6)) values))
    (should (seq-some (lambda (v) (= (length v) 6)) values)))
  (should (seq-every-p (lambda (v) (= (length v) 3))
                       (test-check-gen-tests--values (gen/vector gen/nat 3) 50 100)))
  (let ((counts (mapcar #'length (test-check-gen-tests--values (gen/vector gen/nat 3 5) 0 300))))
    (should (equal '(3 4 5) (sort (seq-uniq counts) #'<))))
  (let ((values (test-check-gen-tests--values (gen/list gen/boolean) 5 100)))
    (should (seq-every-p #'listp values))
    (should (seq-some #'consp values))))

(ert-deftest test-check-gen-distinct-collections ()
  (dolist (gen (list (gen/vector-distinct gen/nat) (gen/list-distinct gen/nat) (gen/set gen/nat)))
    (should (seq-every-p (lambda (coll) (= (length coll) (length (seq-uniq coll))))
                         (test-check-gen-tests--values gen 30 200))))
  (should (seq-every-p #'vectorp (gen/sample (gen/vector-distinct gen/nat))))
  (should (seq-every-p #'listp (gen/sample (gen/set gen/nat))))
  (should (seq-every-p (lambda (s) (= 3 (length s)))
                       (test-check-gen-tests--values (gen/set gen/nat '(:num-elements 3)) 5 50)))
  (should (seq-every-p (lambda (s) (<= 2 (length s) 4))
                       (test-check-gen-tests--values
                        (gen/set gen/nat '(:min-elements 2 :max-elements 4)) 50 200)))
  (should (seq-every-p (lambda (s) (<= 5 (length s) 15))
                       (test-check-gen-tests--values
                        (gen/vector-distinct gen/large-integer '(:min-elements 5)) 10 200)))
  (should (equal "Couldn't generate enough distinct elements!"
                 (test-check-gen-tests--error-message
                  (lambda () (gen/generate (gen/set gen/boolean '(:num-elements 5))))))))

(ert-deftest test-check-gen-distinct-shrinks-stay-distinct ()
  (let ((rose (test-check-gen-tests--rose (gen/set gen/small-integer '(:num-elements 4)) 30 5)))
    (should (seq-every-p (lambda (s) (= (length s) (length (seq-uniq s))))
                         (test-check-gen-tests--child-roots rose)))))

(ert-deftest test-check-gen-map-and-hash-map ()
  (let ((tables (test-check-gen-tests--values (gen/map gen/keyword gen/nat) 20 100)))
    (should (seq-every-p #'hash-table-p tables))
    (should (seq-every-p (lambda (h) (eq 'equal (hash-table-test h))) tables))
    (should (seq-some (lambda (h) (< 3 (hash-table-count h))) tables)))
  (should (seq-every-p (lambda (h) (= 3 (hash-table-count h)))
                       (test-check-gen-tests--values (gen/map gen/small-integer gen/boolean '(:num-elements 3)) 5 50)))
  (let ((maps (gen/sample (gen/hash-map :a gen/nat :b gen/boolean))))
    (should (seq-every-p (lambda (m) (and (equal '(:a :b) (list (nth 0 m) (nth 2 m)))
                                          (natnump (plist-get m :a))))
                         maps)))
  (should-error (gen/hash-map :a)))

(ert-deftest test-check-gen-tuple-and-not-empty ()
  (should (seq-every-p (lambda (v) (and (vectorp v) (= 2 (length v))
                                        (natnump (aref v 0)) (booleanp (aref v 1))))
                       (gen/sample (gen/tuple gen/nat gen/boolean))))
  (should (equal [] (gen/generate (gen/tuple))))
  (should (seq-every-p (lambda (v) (< 0 (length v)))
                       (test-check-gen-tests--values (gen/not-empty (gen/vector gen/boolean)) 3 50)))
  (should (seq-every-p (lambda (h) (< 0 (hash-table-count h)))
                       (test-check-gen-tests--values (gen/not-empty (gen/map gen/nat gen/nat)) 3 20))))

(ert-deftest test-check-gen-chars-and-strings ()
  (should (seq-every-p (lambda (c) (<= 0 c 255)) (test-check-gen-tests--values gen/char 0 300)))
  (should (seq-every-p (lambda (c) (<= 32 c 126))
                       (test-check-gen-tests--values gen/char-ascii 0 300)))
  (should (seq-every-p (lambda (s) (string-match-p "\\`[[:alnum:]]*\\'" s))
                       (test-check-gen-tests--values gen/string-alphanumeric 30 100)))
  (should (seq-every-p (lambda (s) (string-match-p "\\`[[:alpha:]]\\'" (string s)))
                       (test-check-gen-tests--values gen/char-alpha 0 100)))
  (let ((strings (test-check-gen-tests--values gen/string 12 200)))
    (should (seq-every-p #'stringp strings))
    (should (seq-every-p (lambda (s) (<= (length s) 12)) strings)))
  (should (seq-every-p (lambda (s) (string-match-p "\\`[ -~]*\\'" s))
                       (test-check-gen-tests--values gen/string-ascii 30 100))))

(ert-deftest test-check-gen-keywords-and-symbols ()
  (should (seq-every-p #'keywordp (test-check-gen-tests--values gen/keyword 30 100)))
  (should (seq-every-p (lambda (k) (and (keywordp k) (string-search "/" (symbol-name k))))
                       (test-check-gen-tests--values gen/keyword-ns 30 100)))
  (should (seq-every-p (lambda (s) (and (symbolp s) (not (keywordp s))))
                       (test-check-gen-tests--values gen/symbol 30 100)))
  (should (seq-every-p (lambda (s) (string-search "/" (symbol-name s)))
                       (test-check-gen-tests--values gen/symbol-ns 30 100)))
  (dolist (size '(0 4 30 200))
    (should (seq-every-p (lambda (k) (<= (1- (length (symbol-name k)))
                                         (1+ (truncate (expt size 0.6)))))
                         (test-check-gen-tests--values gen/keyword size 100)))))

(ert-deftest test-check-gen-uuid ()
  (let ((uuids (gen/sample gen/uuid 50)))
    (should (seq-every-p
             (lambda (u)
               (string-match-p
                "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'" u))
             uuids))
    (should (= 50 (length (seq-uniq uuids)))))
  (should (null (rose/children (test-check-gen-tests--rose gen/uuid 30 1)))))

(ert-deftest test-check-gen-any ()
  (let ((values (test-check-gen-tests--values gen/any 30 300)))
    (should (seq-some #'hash-table-p values))
    (should (seq-some #'vectorp values))
    (should (seq-some #'consp values))
    (should (seq-some #'stringp values))))

(ert-deftest test-check-gen-recursive-gen ()
  (let ((depth (lambda (x)
                 (named-let walk ((x x))
                   (if (vectorp x) (1+ (apply #'max 0 (mapcar #'walk x))) 0)))))
    (should (seq-every-p (lambda (tree) (<= (funcall depth tree) 4))
                         (test-check-gen-tests--values
                          (gen/recursive-gen #'gen/vector gen/boolean) 200 100)))
    (should (seq-some (lambda (tree) (<= 2 (funcall depth tree)))
                      (test-check-gen-tests--values
                       (gen/recursive-gen #'gen/vector gen/boolean) 200 100)))))

(ert-deftest test-check-gen-let ()
  (should (seq-every-p (lambda (pair) (= (car pair) (length (cadr pair))))
                       (gen/sample (gen/let [n gen/nat
                                               v (gen/vector gen/boolean n)]
                                     (list n v))
                                   30)))
  (should (seq-every-p (lambda (x) (and (consp x) (eq :ret (car x))))
                       (gen/sample (gen/let [x gen/nat] (gen/return (cons :ret x))))))
  (should (seq-every-p (lambda (x) (natnump x))
                       (gen/sample (gen/let [[a b] (gen/tuple gen/nat gen/nat)] (+ a b)))))
  (should (equal 42 (gen/generate (gen/let [] 42))))
  (should-error (macroexpand '(gen/let (x gen/nat) x)))
  (should-error (macroexpand '(gen/let [x] x))))

(ert-deftest test-check-gen-sample-and-generate ()
  (should (equal (number-sequence 0 14) (gen/sample (gen/sized #'gen/return) 15)))
  (should (= 10 (length (gen/sample gen/nat))))
  (should (null (gen/sample gen/nat 0)))
  (should (= 30 (gen/generate (gen/sized #'gen/return))))
  (should (= 7 (gen/generate (gen/sized #'gen/return) 7)))
  (should (equal (gen/generate gen/any 30 99) (gen/generate gen/any 30 99))))

(ert-deftest test-check-gen-resize-and-scale ()
  (should (equal '(5 5 5) (gen/sample (gen/resize 5 (gen/sized #'gen/return)) 3)))
  (should (equal '(0 2 4) (gen/sample (gen/scale (lambda (n) (* 2 n)) (gen/sized #'gen/return)) 3))))

(provide 'test-check-gen-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("rose/" . "test-check-rose-"))
;; End:
;;; test-check-gen-tests.el ends here
