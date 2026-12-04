;;; test-check-rose.el --- Lazy rose trees for test-check shrinking -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/test-check.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Lazy sequences

(defun test-check-rose--memoize (thunk)
  "Return a function giving THUNK's value, computed on first use and cached."
  (let ((forced nil)
        (value nil))
    (lambda ()
      (unless forced
        ;; A cache: each lazy cell is computed at most once.
        (setq value (funcall thunk)
              forced t
              thunk nil))
      value)))

(defmacro test-check-rose--lazy-seq (&rest body)
  "Return a lazy sequence whose first cell BODY computes on first use.
BODY returns nil for the empty sequence, or (HEAD . LAZY-TAIL)."
  (declare (indent 0) (debug t))
  `(test-check-rose--memoize (lambda () ,@body)))

(defun test-check-rose--force (seq)
  "Return the first cell of the lazy sequence SEQ: nil or (HEAD . LAZY-TAIL)."
  (and seq (funcall seq)))

(defmacro test-check-rose--delay (form)
  "Return a lazy sequence of the lazy sequence FORM, evaluated on first use."
  `(test-check-rose--lazy-seq (test-check-rose--force ,form)))

(defun test-check-rose--seq-from-list (list)
  "Return a lazy sequence of the elements of LIST."
  (test-check-rose--lazy-seq
    (and list (cons (car list) (test-check-rose--seq-from-list (cdr list))))))

(defun test-check-rose--seq-to-list (seq)
  "Return the elements of the lazy sequence SEQ as a list."
  (named-let next ((seq seq) (acc nil))
    (if-let* ((cell (test-check-rose--force seq)))
        (next (cdr cell) (cons (car cell) acc))
      (reverse acc))))

(defun test-check-rose--seq-map (f seq)
  "Return a lazy sequence of F applied to each element of SEQ."
  (test-check-rose--lazy-seq
    (when-let* ((cell (test-check-rose--force seq)))
      (cons (funcall f (car cell))
            (test-check-rose--seq-map f (cdr cell))))))

(defun test-check-rose--seq-filter (pred seq)
  "Return a lazy sequence of the elements of SEQ that satisfy PRED."
  (test-check-rose--lazy-seq
    (named-let next ((seq seq))
      (when-let* ((cell (test-check-rose--force seq)))
        (if (funcall pred (car cell))
            (cons (car cell) (test-check-rose--seq-filter pred (cdr cell)))
          (next (cdr cell)))))))

(defun test-check-rose--seq-concat (first second)
  "Return a lazy sequence of the elements of FIRST, then of SECOND."
  (test-check-rose--lazy-seq
    (if-let* ((cell (test-check-rose--force first)))
        (cons (car cell) (test-check-rose--seq-concat (cdr cell) second))
      (test-check-rose--force second))))

(defun test-check-rose--seq-mapcat (f seq)
  "Return a lazy sequence of the elements of (F X) for each X in SEQ."
  (test-check-rose--lazy-seq
    (named-let next ((seq seq))
      (when-let* ((cell (test-check-rose--force seq)))
        (if-let* ((inner (test-check-rose--force (funcall f (car cell)))))
            (cons (car inner)
                  (test-check-rose--seq-concat
                   (cdr inner) (test-check-rose--seq-mapcat f (cdr cell))))
          (next (cdr cell)))))))

;;;; Rose trees

(cl-defstruct (test-check-rose
               (:constructor test-check-rose-make (root lazy-children))
               (:copier nil))
  "A value and a lazy sequence of rose trees of smaller values."
  root lazy-children)

(defun test-check-rose-children (rose)
  "Return the children of ROSE as a list of rose trees."
  (test-check-rose--seq-to-list (test-check-rose-lazy-children rose)))

(defun test-check-rose-pure (value)
  "Return a rose tree of VALUE with no children."
  (test-check-rose-make value nil))

(defun test-check-rose-fmap (f rose)
  "Return ROSE with F applied to every value, computed as the tree is walked."
  (test-check-rose-make
   (funcall f (test-check-rose-root rose))
   (test-check-rose--seq-map (lambda (child) (test-check-rose-fmap f child))
                             (test-check-rose-lazy-children rose))))

(defun test-check-rose-filter (pred rose)
  "Return ROSE without the subtrees whose root fails PRED.
The root of ROSE itself stays."
  (test-check-rose-make
   (test-check-rose-root rose)
   (test-check-rose--seq-map
    (lambda (child) (test-check-rose-filter pred child))
    (test-check-rose--seq-filter
     (lambda (child) (funcall pred (test-check-rose-root child)))
     (test-check-rose-lazy-children rose)))))

(defun test-check-rose-join (rose)
  "Flatten ROSE, a rose tree whose values are rose trees.
Shrinks of the outer tree come before shrinks of the inner one."
  (let ((inner (test-check-rose-root rose)))
    (test-check-rose-make
     (test-check-rose-root inner)
     (test-check-rose--seq-concat
      (test-check-rose--seq-map #'test-check-rose-join
                                (test-check-rose-lazy-children rose))
      (test-check-rose-lazy-children inner)))))

(defun test-check-rose-bind (rose f)
  "Return the join of the rose trees (F VALUE) for each value of ROSE."
  (test-check-rose-join (test-check-rose-fmap f rose)))

(defun test-check-rose--replace-nth (n new list)
  "Return a copy of LIST with its Nth element replaced by NEW."
  (append (take n list) (cons new (nthcdr (1+ n) list))))

(defun test-check-rose--one-replaced (roses)
  "Return a lazy sequence of ROSES copies with one tree replaced by a child.
Earlier positions come first."
  (test-check-rose--seq-mapcat
   (lambda (i)
     (test-check-rose--seq-map
      (lambda (child) (test-check-rose--replace-nth i child roses))
      (test-check-rose-lazy-children (nth i roses))))
   (test-check-rose--seq-from-list (number-sequence 0 (1- (length roses))))))

(defun test-check-rose-zip (f roses)
  "Return a rose tree of F applied to the list of roots of ROSES.
Children shrink one position at a time and keep the count."
  (test-check-rose-make
   (funcall f (mapcar #'test-check-rose-root roses))
   (test-check-rose--delay
    (test-check-rose--seq-map (lambda (rs) (test-check-rose-zip f rs))
                              (test-check-rose--one-replaced roses)))))

(defun test-check-rose--chunk-sizes (n)
  "Return the list N, N/2, N/4 and so on down to 1."
  (and (< 0 n) (cons n (test-check-rose--chunk-sizes (/ n 2)))))

(defun test-check-rose--removals (roses min-count)
  "Return a lazy sequence of copies of ROSES with a run of trees removed.
Runs of N/2, N/4 ... trees go first; no copy keeps fewer than MIN-COUNT."
  (let ((n (length roses)))
    (test-check-rose--seq-mapcat
     (lambda (k)
       (test-check-rose--seq-map
        (lambda (i) (append (take i roses) (nthcdr (+ i k) roses)))
        (test-check-rose--seq-from-list (number-sequence 0 (- n k) k))))
     (test-check-rose--seq-from-list
      (seq-filter (lambda (k) (<= min-count (- n k)))
                  (test-check-rose--chunk-sizes n))))))

(defun test-check-rose-shrink-coll (f roses &optional min-count)
  "Return a rose tree of F applied to the list of roots of ROSES.
Children first drop runs of elements, down to MIN-COUNT elements,
then shrink one element at a time."
  (let ((min-count (or min-count 0)))
    (test-check-rose-make
     (funcall f (mapcar #'test-check-rose-root roses))
     (test-check-rose--delay
      (test-check-rose--seq-map
       (lambda (rs) (test-check-rose-shrink-coll f rs min-count))
       (test-check-rose--seq-concat
        (test-check-rose--removals roses min-count)
        (test-check-rose--one-replaced roses)))))))

(provide 'test-check-rose)
;;; test-check-rose.el ends here
