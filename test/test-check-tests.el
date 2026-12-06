;;; test-check-tests.el --- Tests for quick-check, for-all and defspec -*- lexical-binding: t; -*-

;;; Commentary:

;; Written with the shorthands a user file would have.  Shrink
;; expectations mirror what test.check 1.1.3 gives for the same property.

;;; Code:

(require 'ert)
(require 'test-check-ert)

(defun test-check-tests--smallest (property &optional seed)
  "Return :smallest of a failing 200-trial run of PROPERTY from SEED (1)."
  (let ((result (tc/quick-check 200 property :seed (or seed 1))))
    (should-not (plist-get result :pass?))
    (plist-get (plist-get result :shrunk) :smallest)))

(defun test-check-tests--smallest-all (property)
  "Return the distinct :smallest values of PROPERTY over seeds 1 to 5."
  (seq-uniq (mapcar (lambda (seed) (test-check-tests--smallest property seed))
                    (number-sequence 1 5))))

(ert-deftest test-check-quick-check-pass ()
  (let ((result (tc/quick-check 50 (prop/for-all [x gen/nat] (<= 0 x)) :seed 42)))
    (should (equal '(:num-tests 50 :pass? t :result t :seed 42)
                   (take 8 result)))
    (should (natnump (plist-get result :time-elapsed-ms))))
  (should (plist-get (tc/quick-check 0 (prop/for-all [_ gen/nat] nil)) :pass?))
  (should (plist-get (tc/quick-check 100 (prop/for-all [x gen/nat] (< x 10)) :max-size 10)
                     :pass?))
  (should (integerp (plist-get (tc/quick-check 1 (prop/for-all [] t)) :seed)))
  (let ((max-lisp-eval-depth 800))
    (should (plist-get (tc/quick-check 3000 (prop/for-all [_ gen/boolean] t)) :pass?))))

(ert-deftest test-check-quick-check-fail ()
  (let* ((result (tc/quick-check 100 (prop/for-all [x gen/nat _y gen/boolean] (< x 5)) :seed 42))
         (shrunk (plist-get result :shrunk)))
    (should (equal '(:fail :failed-after-ms :failing-size :num-tests :pass? :result
                           :result-data :seed :shrunk)
                   (seq-filter #'keywordp result)))
    (should-not (plist-get result :pass?))
    (should (= (1- (plist-get result :num-tests)) (plist-get result :failing-size)))
    (should (<= 5 (aref (plist-get result :fail) 0)))
    (should (equal [5 nil] (plist-get shrunk :smallest)))
    (should (equal '(:depth :pass? :result :result-data :smallest :time-shrinking-ms
                            :total-nodes-visited)
                   (seq-filter #'keywordp shrunk)))
    (should (<= (plist-get shrunk :depth) (plist-get shrunk :total-nodes-visited)))))

(ert-deftest test-check-quick-check-is-reproducible ()
  (let ((prop (prop/for-all [v (gen/vector gen/small-integer)] (equal v (reverse v)))))
    (should (equal (plist-get (tc/quick-check 100 prop :seed 7) :fail)
                   (plist-get (tc/quick-check 100 prop :seed 7) :fail)))))

(ert-deftest test-check-quick-check-errors-are-failures ()
  (let* ((result (tc/quick-check 100 (prop/for-all [x gen/nat]
                                       (if (< x 5) t (error "Boom %d" x)))
                                 :seed 3))
         (shrunk (plist-get result :shrunk)))
    (should (eq 'error (car (plist-get result :result))))
    (should (equal [5] (plist-get shrunk :smallest)))
    (should (equal '(error "Boom 5") (plist-get shrunk :result))))
  (let ((shrunk (plist-get (tc/quick-check 100 (prop/for-all [x gen/nat] (should (< x 7)))
                                           :seed 3)
                           :shrunk)))
    (should (equal [7] (plist-get shrunk :smallest)))
    (should (eq 'ert-test-failed (car (plist-get shrunk :result))))))

(ert-deftest test-check-quick-check-generator-errors-propagate ()
  (should (equal '(error "Couldn't satisfy such-that predicate after 10 tries.")
                 (condition-case err
                     (tc/quick-check 5 (prop/for-all [_ (gen/such-that #'ignore gen/nat)] t))
                   (error err)))))

(ert-deftest test-check-quick-check-reporter ()
  (let* ((events nil)
         (reporter (lambda (m) (setq events (cons (plist-get m :type) events)))))
    (tc/quick-check 3 (prop/for-all [x gen/nat] (< x 1)) :seed 7 :reporter-fn reporter)
    (should (equal :shrunk (car events)))
    (should (memq :failure events))
    (setq events nil)
    (tc/quick-check 3 (prop/for-all [_ gen/nat] t) :reporter-fn reporter)
    (should (equal '(:complete :trial :trial :trial) events))))

(ert-deftest test-check-for-all ()
  (should (plist-get (tc/quick-check 20 (prop/for-all [[a b] (gen/tuple gen/nat gen/nat)
                                                       c gen/nat]
                                          (natnump (+ a b c))))
                     :pass?))
  (let ((count 0))
    (tc/quick-check 5 (prop/for-all [_ gen/nat] (setq count (1+ count)) nil))
    (should (< 0 count)))
  (should (gen/generator? (prop/for-all [x gen/nat] x)))
  (should-error (macroexpand '(prop/for-all (x gen/nat) x)))
  (should-error (macroexpand '(prop/for-all [x] x))))

(ert-deftest test-check-shrink-direction ()
  (should (equal '([7]) (test-check-tests--smallest-all
                         (prop/for-all [x (gen/choose 5 10)] (< x 7)))))
  (should (equal '([-7]) (test-check-tests--smallest-all
                          (prop/for-all [x (gen/choose -10 -5)] (< -7 x)))))
  (should (equal '([5]) (test-check-tests--smallest-all
                         (prop/for-all [x (gen/large-integer* '(:min 5))] (< 50 x)))))
  (should (equal '([-5]) (test-check-tests--smallest-all
                          (prop/for-all [x (gen/large-integer* '(:max -5))] (< x -50)))))
  (should (equal '([:b]) (test-check-tests--smallest-all
                          (prop/for-all [x (gen/elements [:a :b :c :d])] (eq x :a)))))
  (should (equal '([0]) (test-check-tests--smallest-all
                         (prop/for-all [x (gen/one-of [gen/boolean gen/nat gen/string])]
                           (booleanp x)))))
  (should (equal '([0]) (test-check-tests--smallest-all
                         (prop/for-all [x (gen/frequency [[0 gen/boolean] [9 gen/nat]
                                                          [5 gen/string]])]
                           (stringp x)))))
  (should (equal '([t]) (test-check-tests--smallest-all (prop/for-all [b gen/boolean] (not b)))))
  (should (equal '([100]) (test-check-tests--smallest-all
                           (prop/for-all [c gen/char] (< c 100)))))
  (should (equal '(["a"]) (test-check-tests--smallest-all
                           (prop/for-all [s gen/string-alphanumeric] (not (string-search "a" s))))))
  (should (equal '([:A00]) (test-check-tests--smallest-all
                            (prop/for-all [k gen/keyword] (< (length (symbol-name k)) 4))))))

(ert-deftest test-check-shrink-combinators ()
  (should (equal '([[0 0 0 0]])
                 (test-check-tests--smallest-all
                  (prop/for-all [v (gen/bind gen/nat (lambda (n) (gen/vector gen/nat n)))]
                    (< (length v) 4)))))
  (should (equal '([(4 [0 0 0 0])])
                 (test-check-tests--smallest-all
                  (prop/for-all [v (gen/let [n gen/nat xs (gen/vector gen/nat n)] (list n xs))]
                    (< (car v) 4)))))
  (should (seq-every-p (lambda (smallest) (= 10 (seq-reduce #'+ (aref smallest 0) 0)))
                       (test-check-tests--smallest-all
                        (prop/for-all [v (gen/tuple gen/nat gen/nat)]
                          (< (+ (aref v 0) (aref v 1)) 10)))))
  (should (seq-every-p (lambda (smallest) (= 3 (length (aref smallest 0))))
                       (test-check-tests--smallest-all
                        (prop/for-all [s (gen/set gen/small-integer)] (< (length s) 3)))))
  (should (seq-every-p (lambda (smallest) (= 2 (hash-table-count (aref smallest 0))))
                       (test-check-tests--smallest-all
                        (prop/for-all [m (gen/map gen/keyword gen/nat)]
                          (< (hash-table-count m) 2)))))
  (should (seq-every-p (lambda (smallest) (equal '(0 1 2) (sort (append (aref smallest 0) nil) #'<)))
                       (test-check-tests--smallest-all
                        (prop/for-all [v (gen/vector-distinct gen/nat)] (< (length v) 3)))))
  (should (seq-every-p (lambda (smallest) (memql (aref smallest 0) '(10 12 14)))
                       (test-check-tests--smallest-all
                        (prop/for-all [x (gen/such-that #'cl-evenp gen/nat)] (< x 10))))))

(ert-deftest test-check-shrink-doubles ()
  (let ((finite (gen/double* '(:NaN? nil :infinite? nil))))
    (should (equal '([1000.0]) (test-check-tests--smallest-all
                                (prop/for-all [x finite] (< x 1000.0)))))
    (should (equal '(0.5) (seq-uniq (mapcar (lambda (smallest) (abs (aref smallest 0)))
                                            (test-check-tests--smallest-all
                                             (prop/for-all [x finite] (< (abs x) 0.5)))))))
    (should (equal '(2.5) (seq-uniq (mapcar (lambda (smallest) (abs (aref smallest 0)))
                                            (test-check-tests--smallest-all
                                             (prop/for-all [x finite] (< (abs x) 2.5))))))))
  (should (equal '([1000.0]) (test-check-tests--smallest-all
                              (prop/for-all [x (gen/double* '(:NaN? nil))] (< x 1000.0)))))
  (should (equal '([1000.0]) (seq-uniq (mapcar (lambda (seed)
                                                 (test-check-tests--smallest
                                                  (prop/for-all [x gen/double] (< x 1000.0))
                                                  seed))
                                               (number-sequence 1 20)))))
  (should (equal '([0.5]) (test-check-tests--smallest-all
                           (prop/for-all [x (gen/double* '(:min 0.3 :max 0.7 :NaN? nil))]
                             (< x 0.5)))))
  (should (isnan (aref (test-check-tests--smallest
                        (prop/for-all [x gen/double] (not (isnan x))))
                       0)))
  (should (equal '([0.0]) (test-check-tests--smallest-all
                           (prop/for-all [x (gen/double* '(:NaN? nil))] (< 0 x)))))
  (let ((huge (gen/-make (lambda (_rnd _size) (gen/-double-rose 1e300 0.0)))))
    (should (equal [1e300] (test-check-tests--smallest (prop/for-all [x huge] (< x 1e300)))))))

(ert-deftest test-check-shrink-shared-properties ()
  (should (equal '([1000]) (test-check-tests--smallest-all
                            (prop/for-all [n gen/large-integer] (< n 1000)))))
  (should (equal '([50]) (test-check-tests--smallest-all
                          (prop/for-all [n gen/small-integer] (< n 50)))))
  (dolist (smallest (test-check-tests--smallest-all
                     (prop/for-all [v (gen/vector gen/small-integer)] (equal v (reverse v)))))
    (should (= 2 (length (aref smallest 0))))
    (should (seq-every-p (lambda (x) (<= -1 x 1)) (aref smallest 0))))
  (dolist (smallest (test-check-tests--smallest-all
                     (prop/for-all [l (gen/list gen/large-integer)] (equal l (reverse l)))))
    (should (= 2 (length (aref smallest 0))))
    (should (seq-every-p (lambda (x) (<= -1 x 1)) (aref smallest 0))))
  (should (equal '([[[0 0 0]]])
                 (test-check-tests--smallest-all
                  (prop/for-all [v (gen/vector (gen/vector gen/small-integer))]
                    (seq-every-p (lambda (inner) (< (length inner) 3)) v))))))

(ert-deftest test-check-defspec-function-and-test ()
  ;; `intern' keeps the compiler from folding these into calls of functions
  ;; that only exist once the `eval' forms below run.
  (let ((passing (intern "test-check-tests--passing"))
        (failing (intern "test-check-tests--failing"))
        (default (intern "test-check-tests--default")))
    (unwind-protect
        (progn
          (eval '(tc/defspec test-check-tests--passing 20 (prop/for-all [x gen/nat] (<= 0 x))) t)
          (eval '(tc/defspec test-check-tests--failing (:num-tests 50 :seed 4)
                             (prop/for-all [x gen/nat] (< x 8)))
                t)
          (eval '(tc/defspec test-check-tests--default (prop/for-all [_ gen/nat] t)) t)
          (should (equal '(:num-tests 20 :pass? t) (take 4 (funcall passing))))
          (should (equal '(:num-tests 7 :pass? t :result t :seed 3)
                         (take 8 (funcall passing 7 :seed 3))))
          (should (= 100 (plist-get (funcall default) :num-tests)))
          (let ((result (funcall failing)))
            (should (= 4 (plist-get result :seed)))
            (should (equal [8] (plist-get (plist-get result :shrunk) :smallest))))
          (should (ert-test-passed-p (ert-run-test (ert-get-test 'test-check-tests--passing))))
          (let ((outcome (ert-run-test (ert-get-test 'test-check-tests--failing))))
            (should (ert-test-failed-p outcome))
            (should (equal '(:smallest [8] :result nil :seed 4)
                           (take 6 (cadr (ert-test-result-with-condition-condition outcome)))))))
      (dolist (name '(test-check-tests--passing test-check-tests--failing test-check-tests--default))
        (ert-delete-test name)
        (fmakunbound name)))))

;;;; checking

(defmacro test-check-tests--condition (&rest body)
  "Return the condition that BODY signals, or nil.
Call it outside `should': on Emacs 29, an ERT signal raised while a
`should' evaluates its arguments fails the test at once."
  `(condition-case err
       (progn ,@body nil)
     (error err)))

(ert-deftest test-check-checking-passes ()
  (let ((result (tc/checking "naturals" 30 [n gen/nat] (should (<= 0 n)))))
    (should (plist-get result :pass?))
    (should (= 30 (plist-get result :num-tests))))
  (should (plist-get (tc/checking "value ignored" (:num-tests 10 :seed 2) [_n gen/nat] nil) :pass?))
  (should (= 100 (plist-get (tc/checking "default count" (:seed 2) [_n gen/nat]) :num-tests)))
  (should (eq 'test-check-default-test-count
              (indirect-variable 'test-check-ert-default-test-count))))

(ert-deftest test-check-checking-fails-the-ert-test ()
  (let ((under-ten (test-check-tests--condition
                    (tc/checking "under ten" (:num-tests 100 :seed 1) [n gen/nat]
                      (should (< n 10)))))
        (count-lines (test-check-tests--condition
                      (tc/checking "count lines" (:seed 5) [s gen/string-ascii]
                        (should (equal (length (split-string s "\n"))
                                       (with-temp-buffer
                                         (insert s)
                                         (count-lines (point-min) (point-max))))))))
        (boom (test-check-tests--condition
               (tc/checking "boom" (:seed 3) [n gen/nat]
                 (when (< 5 n) (error "Boom %d" n)))))
        (positive (test-check-tests--condition
                   (tc/checking* "positive" '(:seed 4) (prop/for-all [n gen/nat] (< 0 n))))))
    (should (equal '(ert-test-failed (:checking "under ten" :smallest [10] :seed 1 :form (< 10 10)))
                   under-ten))
    (should (eq 'ert-test-failed (car count-lines)))
    (should (equal '(:checking "count lines" :smallest [""] :seed 5 :form (equal 1 0))
                   (take 8 (cadr count-lines))))
    (should (eq 'different-atoms (car (plist-get (cadr count-lines) :explanation))))
    (should (equal '(ert-test-failed (:checking "boom" :smallest [6] :seed 3 :result (error "Boom 6")))
                   boom))
    (should (equal '(ert-test-failed (:checking "positive" :smallest [0] :seed 4 :result nil))
                   positive))))

(ert-deftest test-check-checking-outside-ert ()
  (cl-letf (((symbol-function 'ert-running-test) #'ignore)
            ((get 'buttercup-failed 'error-conditions) nil))
    (let ((under-ten (test-check-tests--condition
                      (tc/checking "under ten" (:num-tests 100 :seed 1) [n gen/nat]
                        (should (< n 10)))))
          (positive (test-check-tests--condition
                     (tc/checking* "positive" '(:seed 4) (prop/for-all [n gen/nat] (< 0 n)))))
          (base64 (test-check-tests--condition
                   (tc/checking "base64" (:seed 7) [s gen/string]
                     (should (equal s (base64-decode-string (base64-encode-string s))))))))
      (should (eq 'error (car under-ten)))
      (should (string-match-p
               "\\`under ten failed after [0-9]+ tests, seed 1\nsmallest: \\[10\\]\nTest failed: ((should (< n 10)) :form (< 10 10) :value nil)\\'"
               (cadr under-ten)))
      (should (string-match-p "\nthe property returned nil\\'" (cadr positive)))
      (should (string-match-p
               "\nsmallest: \\[\"\\\\u0080\"\\]\nMultibyte character in data for base64 encoding\\'"
               (cadr base64)))))
  ;; As buttercup defines it: the data is the message string, not a list.
  (cl-letf (((symbol-function 'ert-running-test) #'ignore)
            ((get 'buttercup-failed 'error-conditions) '(buttercup-failed error)))
    (let ((boom (test-check-tests--condition
                 (tc/checking "boom" (:seed 3) [n gen/nat]
                   (when (< 5 n) (error "Boom %d" n)))))
          (small (test-check-tests--condition
                  (tc/checking "small" (:seed 3) [n gen/nat]
                    (when (< 5 n)
                      (signal 'buttercup-failed (format "Expected %d to be small" n)))))))
      (should (eq 'buttercup-failed (car boom)))
      (should (string-match-p "\\`boom failed after [0-9]+ tests, seed 3\nsmallest: \\[6\\]\nBoom 6\\'"
                              (cdr boom)))
      (should (string-match-p "\nsmallest: \\[6\\]\nExpected 6 to be small\\'" (cdr small))))))

(ert-deftest test-check-report-escapes-control-characters ()
  (should (equal "[\"a\\n\\15\\u0080\\u009f\u00a0é\"]"
                 (test-check--print (vector (string ?a 10 13 128 159 160 233))))))

(provide 'test-check-tests)

;; Local Variables:
;; read-symbol-shorthands: (("tc/" . "test-check-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-"))
;; End:
;;; test-check-tests.el ends here
