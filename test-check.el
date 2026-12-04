;;; test-check.el --- Generative testing after Clojure's test.check -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 04, 2026
;; Version: 0.1.0
;; Keywords: lisp tools
;; Homepage: https://github.com/agzam/test-check.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Generative testing with the names and behavior of Clojure's test.check:
;; generators that shrink failing cases, `test-check-quick-check', and
;; `test-check-defspec', which defines an ERT test.  Shorthands such as
;; ("gen/" . "test-check-gen-") let Clojure test code read the same.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'test-check-random)
(require 'test-check-rose)
(require 'test-check-gen)
(require 'test-check-prop)

(defgroup test-check nil
  "Generative testing after Clojure's test.check."
  :group 'lisp
  :prefix "test-check-")

(defun test-check--elapsed-ms (start)
  "Return the milliseconds since START, a `float-time' value."
  (thread-last (- (float-time) start) (* 1000) truncate))

(defun test-check--shrink (rose reporter-fn)
  "Return the :shrunk plist for ROSE, a failing trial, and its smallest failure.
The walk takes the first failing child until none fails.  REPORTER-FN gets
a :shrink-step plist for each smaller failure."
  (let ((start (float-time)))
    (named-let walk ((best rose)
                     (children (test-check-rose-lazy-children rose))
                     (visited 0)
                     (depth 0))
      (if-let* ((cell (test-check-rose--force children)))
          (let* ((child (car cell))
                 (outcome (test-check-rose-root child)))
            (if (plist-get outcome :pass?)
                (walk best (cdr cell) (1+ visited) depth)
              (funcall reporter-fn
                       (list :type :shrink-step
                             :shrinking (list :args (plist-get outcome :args)
                                              :depth (1+ depth)
                                              :pass? nil
                                              :result (plist-get outcome :result)
                                              :result-data nil
                                              :smallest (plist-get outcome :args)
                                              :total-nodes-visited (1+ visited))))
              (walk child (test-check-rose-lazy-children child) (1+ visited) (1+ depth))))
        (let ((outcome (test-check-rose-root best)))
          (list :depth depth
                :pass? nil
                :result (plist-get outcome :result)
                :result-data nil
                :smallest (plist-get outcome :args)
                :time-shrinking-ms (test-check--elapsed-ms start)
                :total-nodes-visited visited))))))

(defun test-check--failure (rose num-tests size seed start reporter-fn)
  "Return the result plist for ROSE, the trial that failed at NUM-TESTS and SIZE.
SEED and START, a `float-time' value, describe the run; REPORTER-FN gets
the :failure and :shrunk plists."
  (let* ((outcome (test-check-rose-root rose))
         (failure (list :fail (plist-get outcome :args)
                        :failed-after-ms (test-check--elapsed-ms start)
                        :failing-size size
                        :num-tests num-tests
                        :pass? nil
                        :result (plist-get outcome :result)
                        :result-data nil
                        :seed seed)))
    (funcall reporter-fn (append (list :type :failure) failure))
    (let ((result (append failure (list :shrunk (test-check--shrink rose reporter-fn)))))
      (funcall reporter-fn (append (list :type :shrunk) result))
      result)))

(cl-defun test-check-quick-check (num-tests property &key seed (max-size 200) reporter-fn)
  "Run PROPERTY NUM-TESTS times and return a result plist.
SEED, an integer, reproduces a run; the size grows from 0 to MAX-SIZE (200).
REPORTER-FN gets a plist at each :trial, :failure, :shrink-step, :shrunk and
:complete.  A failure adds :fail and :shrunk, with :smallest, to the result."
  (test-check-gen--check property "quick-check")
  (let ((seed (or seed (thread-last (float-time) (* 1000) truncate)))
        (report (or reporter-fn #'ignore))
        (start (float-time)))
    (named-let trial ((i 0) (rnd (test-check-random-make seed)))
      (if (= i num-tests)
          (let ((result (list :num-tests num-tests
                              :pass? t
                              :result t
                              :seed seed
                              :time-elapsed-ms (test-check--elapsed-ms start))))
            (funcall report (append (list :type :complete) result))
            result)
        (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                     (size (mod i (max 1 max-size)))
                     (rose (test-check-gen--call property r1 size))
                     (outcome (test-check-rose-root rose)))
          (if (not (plist-get outcome :pass?))
              (test-check--failure rose (1+ i) size seed start report)
            (funcall report (list :type :trial
                                  :args (plist-get outcome :args)
                                  :num-tests (1+ i)
                                  :num-tests-total num-tests
                                  :seed seed
                                  :pass? t
                                  :result (plist-get outcome :result)
                                  :result-data nil))
            (trial (1+ i) r2)))))))

(provide 'test-check)
;;; test-check.el ends here
