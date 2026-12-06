;;; test-check-buttercup.el --- buttercup specs for test-check-checking -*- lexical-binding: t; -*-

;;; Commentary:

;; `make test' runs these under buttercup after the ERT suite; the name
;; keeps them out of the ERT run.

;;; Code:

(require 'buttercup)
(require 'test-check)

(defmacro test-check-buttercup--message (&rest body)
  "Return the message of the `buttercup-failed' that BODY signals, or nil."
  `(condition-case err
       (progn ,@body nil)
     (buttercup-failed (cdr err))))

(describe "tc/checking under buttercup"
  (it "returns the result when every trial passes"
    (expect (plist-get (tc/checking "naturals" 30 [n gen/nat] (expect (natnump n))) :pass?)
            :to-be t))

  (it "fails with the smallest value, the seed and the expect message"
    (expect (test-check-buttercup--message
             (tc/checking "under ten" (:num-tests 100 :seed 1) [n gen/nat]
               (expect n :to-be-less-than 10)))
            :to-match
            "\\`under ten failed after [0-9]+ tests, seed 1\nsmallest: \\[10\\]\nExpected `n' < 10, but `n' was 10\\.\\'"))

  (it "reports a failed should"
    (expect (test-check-buttercup--message
             (tc/checking "under ten" (:num-tests 100 :seed 1) [n gen/nat]
               (should (< n 10))))
            :to-match "\nTest failed: ((should (< n 10)) :form (< 10 10) :value nil)\\'"))

  (it "reports an error from the code under test"
    (expect (test-check-buttercup--message
             (tc/checking "boom" (:seed 3) [n gen/nat]
               (when (< 5 n) (error "Boom %d" n))))
            :to-match "\nsmallest: \\[6\\]\nBoom 6\\'")))

(provide 'test-check-buttercup)

;; Local Variables:
;; read-symbol-shorthands: (("tc/" . "test-check-") ("gen/" . "test-check-gen-"))
;; End:
;;; test-check-buttercup.el ends here
