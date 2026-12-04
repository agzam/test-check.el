;;; test-check-gen.el --- Generators for test-check -*- lexical-binding: t; -*-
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
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'test-check-random)
(require 'test-check-rose)

;;;; Core

(cl-defstruct (test-check-gen--generator
               (:constructor test-check-gen--make (fn))
               (:copier nil)
               (:predicate test-check-gen-generator?))
  "A function of a random number generator and a size that returns a rose tree."
  fn)

(defun test-check-gen--check (object caller)
  "Signal an error unless OBJECT is a generator; CALLER names the function."
  (unless (test-check-gen-generator? object)
    (error "%s: expected a generator, got %S" caller object)))

(defun test-check-gen--call (generator rnd size)
  "Return the rose tree of GENERATOR for the random generator RND at SIZE."
  (funcall (test-check-gen--generator-fn generator) rnd size))

(defun test-check-gen--signal (ex-fn data)
  "Signal the condition (ERROR-SYMBOL . ERROR-DATA) given by (EX-FN DATA)."
  (let ((condition (funcall ex-fn data)))
    (signal (car condition) (cdr condition))))

(defun test-check-gen-return (value)
  "Return a constant generator of VALUE that never shrinks."
  (test-check-gen--make (lambda (_rnd _size) (test-check-rose-pure value))))

(defun test-check-gen-fmap (f gen)
  "Return a generator like GEN with each value transformed by F."
  (test-check-gen--check gen "fmap")
  (test-check-gen--make
   (lambda (rnd size) (test-check-rose-fmap f (test-check-gen--call gen rnd size)))))

(defun test-check-gen-bind (gen f)
  "Return a generator from F, a function of each value of GEN to a generator.
Shrinks the value of GEN first, then the value of F's generator."
  (test-check-gen--check gen "bind")
  (test-check-gen--make
   (lambda (rnd size)
     (pcase-let ((`(,r1 . ,r2) (test-check-random-split rnd)))
       (test-check-rose-bind
        (test-check-gen--call gen r1 size)
        (lambda (value)
          (let ((inner (funcall f value)))
            (test-check-gen--check inner "bind")
            (test-check-gen--call inner r2 size))))))))

(defun test-check-gen-sized (sized-gen)
  "Return a generator that delegates to the generator (SIZED-GEN size)."
  (test-check-gen--make
   (lambda (rnd size) (test-check-gen--call (funcall sized-gen size) rnd size))))

(defun test-check-gen-resize (n generator)
  "Return GENERATOR with the size always N."
  (test-check-gen--check generator "resize")
  (test-check-gen--make (lambda (rnd _size) (test-check-gen--call generator rnd n))))

(defun test-check-gen-scale (f generator)
  "Return GENERATOR with the size transformed by F."
  (test-check-gen--check generator "scale")
  (test-check-gen--make
   (lambda (rnd size) (test-check-gen--call generator rnd (funcall f size)))))

(defun test-check-gen--as-generator (object)
  "Return OBJECT if it is a generator, else a constant generator of OBJECT."
  (if (test-check-gen-generator? object) object (test-check-gen-return object)))

;;;; Integers

(defun test-check-gen--halvings (d)
  "Return a lazy sequence of D, D/2, D/4 ... down to the last nonzero term."
  (test-check-rose--lazy-seq
    (unless (zerop d) (cons d (test-check-gen--halvings (/ d 2))))))

(defun test-check-gen--int-rose (value target)
  "Return a rose tree of the integer VALUE that shrinks toward TARGET."
  (test-check-rose-make
   value
   (test-check-rose--seq-map (lambda (h) (test-check-gen--int-rose (- value h) target))
                             (test-check-gen--halvings (- value target)))))

(defun test-check-gen--clamp (x lower upper)
  "Return X moved into the range from LOWER to UPPER; a nil bound is open."
  (cond ((and lower (< x lower)) lower)
        ((and upper (< upper x)) upper)
        (t x)))

(defun test-check-gen-choose (lower upper)
  "Return a generator of integers from LOWER to UPPER inclusive, uniformly.
Values shrink toward the number in the range closest to zero."
  (unless (and (integerp lower) (integerp upper) (<= lower upper))
    (error "Bounds of choose must be integers, lower first: %S and %S"
           lower upper))
  (let ((target (test-check-gen--clamp 0 lower upper)))
    (test-check-gen--make
     (lambda (rnd _size)
       (test-check-gen--int-rose (test-check-random-uniform rnd lower upper) target)))))

(defconst test-check-gen--long-min (- (ash 1 63))
  "Smallest value of `test-check-gen-large-integer'.")

(defconst test-check-gen--long-max (1- (ash 1 63))
  "Largest value of `test-check-gen-large-integer'.")

(defun test-check-gen-large-integer* (&optional opts)
  "Return a generator of 64-bit integers bounded by the plist OPTS.
OPTS takes :min and :max, both inclusive and optional.  Magnitudes grow
with the size; values shrink toward the bound closest to zero."
  (let* ((lower (or (plist-get opts :min) test-check-gen--long-min))
         (upper (or (plist-get opts :max) test-check-gen--long-max))
         (origin (test-check-gen--clamp 0 lower upper)))
    (when (< upper lower)
      (error "Option :min %s exceeds :max %s" lower upper))
    (test-check-gen--make
     (lambda (rnd size)
       (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                    (bits (test-check-random-uniform r1 0 (1- (max 1 (min size 64)))))
                    (reach (ash 1 bits)))
         (test-check-gen--int-rose
          (test-check-random-uniform r2 (max lower (- origin reach)) (min upper (+ origin reach)))
          origin))))))

(defconst test-check-gen-large-integer (test-check-gen-large-integer* nil)
  "Generator of 64-bit integers whose magnitude grows with the size.")

(defconst test-check-gen-nat
  (test-check-gen-sized (lambda (size) (test-check-gen-choose 0 size)))
  "Generator of integers from zero to the size; shrinks to zero.")

(defconst test-check-gen-small-integer
  (test-check-gen-sized (lambda (size) (test-check-gen-choose (- size) size)))
  "Generator of integers bounded in magnitude by the size; shrinks to zero.")

;;;; Choice

(defun test-check-gen-elements (coll)
  "Return a generator of elements of the sequence COLL.
Values shrink toward earlier elements.  A vector literal stays unevaluated."
  (let ((items (vconcat coll)))
    (when (zerop (length items))
      (error "Cannot call elements with an empty collection"))
    (test-check-gen-fmap (lambda (i) (aref items i))
                         (test-check-gen-choose 0 (1- (length items))))))

(defun test-check-gen--one-of (generators)
  "Return a generator that picks one of GENERATORS, a sequence, per value."
  (let ((gens (vconcat generators)))
    (when (zerop (length gens))
      (error "Cannot call one-of with an empty collection"))
    (seq-do (lambda (g) (test-check-gen--check g "one-of")) gens)
    (test-check-gen-bind (test-check-gen-choose 0 (1- (length gens)))
                         (lambda (i) (aref gens i)))))

(defmacro test-check-gen-one-of (generators)
  "Return a generator that picks one of GENERATORS per value.
Shrinks toward earlier generators, then shrinks the value.  As in
Clojure, a vector literal of GENERATORS evaluates its elements."
  (if (vectorp generators)
      `(test-check-gen--one-of (list ,@(append generators nil)))
    `(test-check-gen--one-of ,generators)))

(defun test-check-gen--pick (n pairs)
  "Return the generator of PAIRS whose cumulative weight range covers N."
  (named-let next ((n n) (pairs pairs))
    (pcase-let ((`(,weight ,gen) (car pairs)))
      (if (< n weight) gen (next (- n weight) (cdr pairs))))))

(defun test-check-gen--frequency (pairs)
  "Return a generator that picks from PAIRS, a sequence of (WEIGHT GENERATOR)."
  (let* ((pairs (mapcar (lambda (pair) (append pair nil)) pairs))
         (total (apply #'+ (mapcar #'car pairs))))
    (unless (< 0 total)
      (error "Cannot call frequency without a non-zero weight"))
    (seq-do (lambda (pair) (test-check-gen--check (cadr pair) "frequency")) pairs)
    (test-check-gen-bind (test-check-gen-choose 0 (1- total))
                         (lambda (n) (test-check-gen--pick n pairs)))))

(defmacro test-check-gen-frequency (pairs)
  "Return a generator that picks from PAIRS of [WEIGHT GENERATOR] by weight.
Shrinks toward earlier generators, then shrinks the value.  As in
Clojure, vector literals in PAIRS evaluate their elements."
  (if (vectorp pairs)
      `(test-check-gen--frequency
        (list ,@(mapcar (lambda (pair) (if (vectorp pair) `(list ,@(append pair nil)) pair))
                        pairs)))
    `(test-check-gen--frequency ,pairs)))

(defun test-check-gen--such-that-ex (data)
  "Return the error condition for the such-that failure described by DATA."
  (list 'error (format "Couldn't satisfy such-that predicate after %d tries."
                       (plist-get data :max-tries))))

(defun test-check-gen-such-that (pred gen &optional max-tries-or-opts)
  "Return a generator of the values of GEN that satisfy PRED.
Each retry grows the size.  MAX-TRIES-OR-OPTS is the number of tries (10),
or a plist of :max-tries and :ex-fn, a function of the plist (:pred :gen
:max-tries) that returns the condition (ERROR-SYMBOL . DATA) to signal."
  (test-check-gen--check gen "such-that")
  (let* ((opts (if (integerp max-tries-or-opts)
                   (list :max-tries max-tries-or-opts)
                 max-tries-or-opts))
         (max-tries (or (plist-get opts :max-tries) 10))
         (ex-fn (or (plist-get opts :ex-fn) #'test-check-gen--such-that-ex)))
    (test-check-gen--make
     (lambda (rnd size)
       (named-let try ((rnd rnd) (size size) (tries 0))
         (if (= tries max-tries)
             (test-check-gen--signal ex-fn (list :pred pred :gen gen :max-tries max-tries))
           (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                        (rose (test-check-gen--call gen r1 size)))
             (if (funcall pred (test-check-rose-root rose))
                 (test-check-rose-filter pred rose)
               (try r2 (1+ size) (1+ tries))))))))))

(defconst test-check-gen-boolean (test-check-gen-elements '(nil t))
  "Generator of nil and t; shrinks to nil.")

;;;; Floats

(defconst test-check-gen--max-double 1.7976931348623157e308
  "Largest finite float.")

(defun test-check-gen--finite-p (x)
  "Return non-nil if the float X is neither infinite nor NaN."
  (and (not (isnan x)) (< (abs x) 1.0e+INF)))

(defun test-check-gen--in-range-p (x lower upper)
  "Return non-nil if X is finite and within LOWER and UPPER, nil meaning open."
  (and (test-check-gen--finite-p x)
       (or (null lower) (<= lower x))
       (or (null upper) (<= x upper))))

(defun test-check-gen--finite-double (rnd size lower upper origin)
  "Return a finite float from RND near ORIGIN, between LOWER and UPPER.
SIZE widens both the exponent range and the number of fraction bits."
  (pcase-let* ((`(,r1 ,r2 ,r3 ,r4) (test-check-random-split-n rnd 4))
               (emax (min 1023 (truncate (expt 2.0 (/ size 8.0)))))
               (bits (min 52 size))
               (fraction (/ (float (test-check-random-uniform r2 0 (1- (ash 1 bits))))
                            (float (ash 1 bits))))
               (magnitude (ldexp (+ 1.0 fraction)
                                 (test-check-random-uniform r1 (- emax) emax)))
               (offset (if (zerop (test-check-random-uniform r3 0 1)) magnitude (- magnitude))))
    (cond ((test-check-gen--in-range-p (+ origin offset) lower upper) (+ origin offset))
          ((test-check-gen--in-range-p (- origin offset) lower upper) (- origin offset))
          (t (+ lower (* (- upper lower) (test-check-random-double r4)))))))

(defun test-check-gen--float-halvings (d)
  "Return a lazy sequence of the integral float D, D/2, D/4 ... while nonzero."
  (test-check-rose--lazy-seq
    (unless (zerop d) (cons d (test-check-gen--float-halvings (ftruncate (/ d 2)))))))

(defun test-check-gen--between-p (c origin x)
  "Return non-nil if C lies between ORIGIN and X, short of X itself."
  (if (< origin x)
      (and (<= origin c) (< c x))
    (and (< x c) (<= c origin))))

(defun test-check-gen--fraction-steps (x bits previous)
  "Return a lazy sequence of X truncated toward zero at BITS, BITS+1 ... bits.
Repeats of PREVIOUS are skipped; the sequence ends before X itself."
  (test-check-rose--lazy-seq
    (named-let next ((bits bits))
      (let ((candidate (ldexp (ftruncate (ldexp x bits)) (- bits))))
        (cond ((or (= candidate x) (< 1100 bits)) nil)
              ((= candidate previous) (next (1+ bits)))
              (t (cons candidate
                       (test-check-gen--fraction-steps x (1+ bits) candidate))))))))

(defun test-check-gen--integral-steps (x origin)
  "Return a lazy sequence of integral floats from near ORIGIN up to the integral X.
Halving starts at the integer closest to ORIGIN on the side of X."
  (let ((anchor (cond ((= origin (ftruncate origin)) origin)
                      ((< origin x) (fceiling origin))
                      (t (ffloor origin)))))
    (test-check-rose--seq-map (lambda (h) (- x h))
                              (test-check-gen--float-halvings (- x anchor)))))

(defun test-check-gen--fraction-entries (x origin)
  "Return a lazy sequence of the integral X moved 1/2, 1/4 ... toward ORIGIN.
Without these, an integral float never shrinks to a fraction."
  (test-check-rose--seq-map
   (lambda (k) (- x (* (cl-signum (- x origin)) (ldexp 1.0 (- k)))))
   (test-check-rose--seq-from-list (number-sequence 1 52))))

(defun test-check-gen--double-candidates (x origin infinities)
  "Return a lazy sequence of floats simpler than X, ORIGIN first.
A NaN also tries INFINITIES, the infinities its generator allows."
  (cond ((isnan x) (test-check-rose--seq-from-list (cons origin infinities)))
        ((not (test-check-gen--finite-p x))
         (test-check-rose--seq-from-list
          (list origin (if (< 0 x) test-check-gen--max-double (- test-check-gen--max-double)))))
        ((= x origin) nil)
        (t (test-check-rose--seq-concat
            (test-check-rose--seq-from-list (list origin))
            ;; Past 2^53, X - H rounds back to X; `between-p' drops such a
            ;; child, which would loop the shrinker.
            (test-check-rose--seq-filter
             (lambda (c) (and (/= c origin) (test-check-gen--between-p c origin x)))
             (if (= x (ftruncate x))
                 (test-check-rose--seq-concat (test-check-gen--integral-steps x origin)
                                              (test-check-gen--fraction-entries x origin))
               (test-check-gen--fraction-steps x 0 0.0e+NaN)))))))

(defun test-check-gen--double-rose (x origin &optional infinities)
  "Return a rose tree of the float X that shrinks toward ORIGIN.
INFINITIES lists the infinities a NaN may shrink to."
  (test-check-rose-make
   x (test-check-rose--delay
      (test-check-rose--seq-map
       (lambda (c) (test-check-gen--double-rose c origin infinities))
       (test-check-gen--double-candidates x origin infinities)))))

(defun test-check-gen-double* (&optional opts)
  "Return a generator of floats configured by the plist OPTS.
:infinite? and :NaN? (both default t) allow infinities and NaN.  :min and
:max bound finite values; each one rules out the infinity beyond it."
  (let* ((infinite (if (plist-member opts :infinite?) (plist-get opts :infinite?) t))
         (nan (if (plist-member opts :NaN?) (plist-get opts :NaN?) t))
         (lower (plist-get opts :min))
         (upper (plist-get opts :max))
         (origin (float (test-check-gen--clamp 0 lower upper)))
         (infinities (append (and infinite (null upper) (list 1.0e+INF))
                             (and infinite (null lower) (list -1.0e+INF))))
         (specials (append (and nan (list 0.0e+NaN)) infinities)))
    (when (and lower upper (< upper lower))
      (error "Option :min %s exceeds :max %s" lower upper))
    (test-check-gen--make
     (lambda (rnd size)
       (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                    (pick (test-check-random-uniform r1 0 (+ 85 (length specials)))))
         (test-check-gen--double-rose
          (if (< pick (length specials))
              (nth pick specials)
            (test-check-gen--finite-double r2 size lower upper origin))
          origin infinities))))))

(defconst test-check-gen-double (test-check-gen-double* nil)
  "Generator of floats with infinities and NaN; magnitudes grow with the size.")

;;;; Collections

(defun test-check-gen--roses (generator rnd size n)
  "Return N rose trees from GENERATOR at SIZE, each from its own split of RND."
  (mapcar (lambda (r) (test-check-gen--call generator r size))
          (test-check-random-split-n rnd n)))

(defun test-check-gen--coll (generator build min-count max-count)
  "Return a generator of BUILD applied to lists of values from GENERATOR.
The count runs from MIN-COUNT to MAX-COUNT; nil bounds mean 0 and the size."
  (test-check-gen--make
   (lambda (rnd size)
     (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                  (low (or min-count 0))
                  (n (test-check-random-uniform r1 low (or max-count (max low size)))))
       (test-check-rose-shrink-coll build (test-check-gen--roses generator r2 size n) low)))))

(defun test-check-gen-tuple (&rest generators)
  "Return a generator of vectors with one value from each of GENERATORS.
Elements shrink in place; the count never shrinks."
  (seq-do (lambda (g) (test-check-gen--check g "tuple")) generators)
  (test-check-gen--make
   (lambda (rnd size)
     (test-check-rose-zip
      #'vconcat
      (cl-mapcar (lambda (g r) (test-check-gen--call g r size))
                 generators
                 (test-check-random-split-n rnd (length generators)))))))

(defun test-check-gen-vector (generator &optional num-or-min max)
  "Return a generator of vectors of values from GENERATOR.
With NUM-OR-MIN alone, every vector has that many elements; with MAX too,
the count runs from NUM-OR-MIN to MAX.  Otherwise the size bounds it."
  (test-check-gen--check generator "vector")
  (test-check-gen--coll generator #'vconcat num-or-min (or max num-or-min)))

(defun test-check-gen-list (generator)
  "Return a generator of lists of values from GENERATOR, bounded by the size."
  (test-check-gen--check generator "list")
  (test-check-gen--coll generator #'identity nil nil))

(defun test-check-gen--distinct-ex (_data)
  "Return the condition for too few distinct elements."
  (list 'error "Couldn't generate enough distinct elements!"))

(defun test-check-gen--distinct-roses (generator rnd size target opts)
  "Return up to TARGET rose trees from GENERATOR with distinct keys.
RND supplies randomness; each retry after a repeat grows SIZE by one.
OPTS holds :key, :min, :max-tries, :ex-fn, :gen."
  (let ((key (plist-get opts :key))
        (max-tries (plist-get opts :max-tries)))
    (named-let next ((rnd rnd) (roses nil) (keys nil) (count 0) (tries 0))
      (cond ((= count target) (reverse roses))
            ((= tries max-tries)
             (if (<= (plist-get opts :min) count)
                 (reverse roses)
               (test-check-gen--signal (plist-get opts :ex-fn)
                                       (list :gen (plist-get opts :gen)
                                             :num-elements target
                                             :max-tries max-tries))))
            (t (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                            (rose (test-check-gen--call generator r1 (+ size tries)))
                            (k (funcall key (test-check-rose-root rose))))
                 (if (member k keys)
                     (next r2 roses keys count (1+ tries))
                   (next r2 (cons rose roses) (cons k keys) (1+ count) 0))))))))

(defun test-check-gen--distinct-coll (generator build key opts &optional reported)
  "Return a generator of BUILD applied to GENERATOR values with distinct KEY.
OPTS is the plist `test-check-gen-vector-distinct' documents.  REPORTED is
the generator named in the error data, GENERATOR by default."
  (let* ((num (plist-get opts :num-elements))
         (min-count (or num (plist-get opts :min-elements) 0))
         (max-count (or num (plist-get opts :max-elements)))
         (settings (list :key key
                         :min min-count
                         :max-tries (or (plist-get opts :max-tries) 10)
                         :ex-fn (or (plist-get opts :ex-fn) #'test-check-gen--distinct-ex)
                         :gen (or reported generator)))
         (distinct-p (lambda (values)
                       (let ((keys (mapcar key values)))
                         (= (length keys) (length (seq-uniq keys)))))))
    (test-check-gen--make
     (lambda (rnd size)
       (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                    (target (test-check-random-uniform
                             r1 min-count (or max-count (+ min-count size)))))
         (thread-last
           (test-check-gen--distinct-roses generator r2 size target settings)
           (test-check-rose-shrink-coll #'identity)
           (test-check-rose-filter distinct-p)
           (test-check-rose-fmap build)))))))

(defun test-check-gen-vector-distinct (generator &optional opts)
  "Return a generator of vectors of distinct values from GENERATOR.
OPTS is a plist: :num-elements, :min-elements, :max-elements, :max-tries
\(10), and :ex-fn, which gets the plist (:gen :num-elements :max-tries)
when too few distinct values come and returns the condition to signal."
  (test-check-gen--check generator "vector-distinct")
  (test-check-gen--distinct-coll generator #'vconcat #'identity opts))

(defun test-check-gen-list-distinct (generator &optional opts)
  "Return a generator of lists of distinct values from GENERATOR.
OPTS is the plist `test-check-gen-vector-distinct' takes."
  (test-check-gen--check generator "list-distinct")
  (test-check-gen--distinct-coll generator #'identity #'identity opts))

(defun test-check-gen-set (generator &optional opts)
  "Return a generator of lists of distinct values from GENERATOR.
These lists stand in for sets.  OPTS is the plist
`test-check-gen-vector-distinct' takes."
  (test-check-gen--check generator "set")
  (test-check-gen--distinct-coll generator #'identity #'identity opts))

(defun test-check-gen-map (key-gen val-gen &optional opts)
  "Return a generator of `equal' hash tables with keys from KEY-GEN.
Values come from VAL-GEN.  OPTS is the plist `test-check-gen-vector-distinct'
takes, counting entries."
  (test-check-gen--check key-gen "map")
  (test-check-gen--check val-gen "map")
  (test-check-gen--distinct-coll
   (test-check-gen-fmap (lambda (kv) (cons (aref kv 0) (aref kv 1)))
                        (test-check-gen-tuple key-gen val-gen))
   (lambda (entries) (map-into entries '(hash-table :test equal)))
   #'car opts key-gen))

(defun test-check-gen-hash-map (&rest kvs)
  "Return a generator of plists with fixed keys and generated values.
KVS alternates keys and generators.  Values shrink; keys stay."
  (when (cl-oddp (length kvs))
    (error "Odd number of arguments to hash-map"))
  (let ((pairs (seq-partition kvs 2)))
    (test-check-gen-fmap
     (lambda (values) (cl-mapcan #'list (mapcar #'car pairs) (append values nil)))
     (apply #'test-check-gen-tuple (mapcar #'cadr pairs)))))

(defun test-check-gen--empty-p (coll)
  "Return non-nil if COLL, a sequence or hash table, has no elements."
  (if (hash-table-p coll) (zerop (hash-table-count coll)) (seq-empty-p coll)))

(defun test-check-gen-not-empty (generator)
  "Return GENERATOR without its empty collections."
  (test-check-gen-such-that (lambda (coll) (not (test-check-gen--empty-p coll)))
                            generator))

;;;; Characters, strings, symbols

(defconst test-check-gen-char (test-check-gen-choose 0 255)
  "Generator of characters 0 to 255; shrinks toward 0.")

(defconst test-check-gen-char-ascii (test-check-gen-choose 32 126)
  "Generator of printable ASCII characters; shrinks toward space.")

(defconst test-check-gen-char-alphanumeric
  (test-check-gen-elements "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
  "Generator of ASCII letters and digits; shrinks toward ?0.")

(defconst test-check-gen-char-alpha
  (test-check-gen-elements "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
  "Generator of ASCII letters; shrinks toward ?A.")

(defconst test-check-gen-string (test-check-gen--coll test-check-gen-char #'concat nil nil)
  "Generator of strings of characters 0 to 255, bounded in length by the size.")

(defconst test-check-gen-string-ascii
  (test-check-gen--coll test-check-gen-char-ascii #'concat nil nil)
  "Generator of printable ASCII strings, bounded in length by the size.")

(defconst test-check-gen-string-alphanumeric
  (test-check-gen--coll test-check-gen-char-alphanumeric #'concat nil nil)
  "Generator of ASCII letter and digit strings, bounded in length by the size.")

(defconst test-check-gen--symbol-name
  (test-check-gen-fmap
   (lambda (parts) (concat (string (aref parts 0)) (aref parts 1)))
   (test-check-gen-tuple
    (test-check-gen-elements
     "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz*+!-_?.")
    (test-check-gen-scale
     (lambda (size) (truncate (expt size 0.6)))
     (test-check-gen--coll
      (test-check-gen-elements
       "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz*+!-_?.:")
      #'concat nil nil))))
  "Generator of symbol names whose length grows slower than the size.")

(defconst test-check-gen-keyword
  (test-check-gen-fmap (lambda (name) (intern (concat ":" name)))
                       test-check-gen--symbol-name)
  "Generator of keywords.")

(defconst test-check-gen-keyword-ns
  (test-check-gen-fmap (lambda (parts) (intern (format ":%s/%s" (aref parts 0) (aref parts 1))))
                       (test-check-gen-tuple test-check-gen--symbol-name
                                             test-check-gen--symbol-name))
  "Generator of keywords with a namespace part, like :ns/name.")

(defconst test-check-gen-symbol (test-check-gen-fmap #'intern test-check-gen--symbol-name)
  "Generator of interned symbols.")

(defconst test-check-gen-symbol-ns
  (test-check-gen-fmap (lambda (parts) (intern (format "%s/%s" (aref parts 0) (aref parts 1))))
                       (test-check-gen-tuple test-check-gen--symbol-name
                                             test-check-gen--symbol-name))
  "Generator of interned symbols with a namespace part, like ns/name.")

(defun test-check-gen--uuid-string (high low)
  "Return a version 4 UUID string from the 64-bit integers HIGH and LOW."
  (format "%08x-%04x-4%03x-%04x-%012x"
          (ash high -32)
          (logand (ash high -16) #xffff)
          (logand high #xfff)
          (logior #x8000 (logand (ash low -48) #x3fff))
          (logand low #xffffffffffff)))

(defconst test-check-gen-uuid
  (test-check-gen--make
   (lambda (rnd _size)
     (pcase-let ((`(,r1 . ,r2) (test-check-random-split rnd)))
       (test-check-rose-pure (test-check-gen--uuid-string (test-check-random-long r1)
                                                          (test-check-random-long r2))))))
  "Generator of random version 4 UUID strings; they do not shrink.")

;;;; Recursive and any

(defun test-check-gen--recursive (container-gen-fn scalar-gen size)
  "Return a generator for `test-check-gen-recursive-gen' at SIZE.
CONTAINER-GEN-FN and SCALAR-GEN are its arguments."
  (if (< size 2)
      scalar-gen
    (test-check-gen--frequency
     (list (list 1 scalar-gen)
           (list 3 (test-check-gen-resize
                    (truncate (sqrt size))
                    (funcall container-gen-fn
                             (test-check-gen-sized
                              (lambda (inner)
                                (test-check-gen--recursive container-gen-fn scalar-gen inner))))))))))

(defun test-check-gen-recursive-gen (container-gen-fn scalar-gen)
  "Return a generator of SCALAR-GEN values, often nested in containers.
CONTAINER-GEN-FN takes a generator and returns a generator of containers of
its values.  Each level down gets the square root of the size above it."
  (test-check-gen--check scalar-gen "recursive-gen")
  (test-check-gen-sized
   (lambda (size) (test-check-gen--recursive container-gen-fn scalar-gen size))))

(defconst test-check-gen-simple-type
  (test-check-gen--one-of
   (list test-check-gen-small-integer test-check-gen-large-integer test-check-gen-double
         test-check-gen-char test-check-gen-string test-check-gen-boolean
         test-check-gen-keyword test-check-gen-keyword-ns
         test-check-gen-symbol test-check-gen-symbol-ns test-check-gen-uuid))
  "Generator of scalar values of many types.")

(defconst test-check-gen-any
  (test-check-gen-recursive-gen
   (lambda (inner)
     (test-check-gen--one-of
      (list (test-check-gen-vector inner) (test-check-gen-list inner)
            (test-check-gen-set inner) (test-check-gen-map inner inner))))
   test-check-gen-simple-type)
  "Generator of values of many types, often nested in collections.")

;;;; let, sample, generate

(eval-and-compile
  (defun test-check-gen--destructure (pattern value body)
    "Return BODY wrapped so PATTERN, a symbol or a `seq-let' vector, binds VALUE."
    (cond ((symbolp pattern) `(let ((,pattern ,value)) ,@body))
          ((vectorp pattern) `(seq-let ,pattern ,value ,@body))
          (t (error "Binding form must be a symbol or a vector: %S" pattern))))

  (defun test-check-gen--binding-pairs (bindings caller)
    "Return the binding vector BINDINGS as a list of (PATTERN FORM).
CALLER names the macro in the error for a malformed vector."
    (let ((items (append bindings nil)))
      (unless (and (vectorp bindings) (cl-evenp (length items)))
        (error "%s needs a binding vector with an even number of forms" caller))
      (seq-partition items 2)))

  (defun test-check-gen--let-expand (pairs body)
    "Return the expansion of `test-check-gen-let' for binding PAIRS and BODY."
    (if (null pairs)
        `(test-check-gen--as-generator (progn ,@body))
      (let ((value (make-symbol "value")))
        `(test-check-gen-bind
          ,(cadar pairs)
          (lambda (,value)
            ,(test-check-gen--destructure
              (caar pairs) value
              (list (test-check-gen--let-expand (cdr pairs) body)))))))))

(defmacro test-check-gen-let (bindings &rest body)
  "Return a generator built from BINDINGS, a vector [PATTERN GENERATOR ...].
Each GENERATOR sees the earlier values; PATTERN is a symbol or a `seq-let'
vector.  BODY returns a value or a generator, like `fmap' or `bind'."
  (declare (indent 1))
  (test-check-gen--let-expand (test-check-gen--binding-pairs bindings "let") body))

(defun test-check-gen-sample (generator &optional num-samples)
  "Return a list of NUM-SAMPLES (10) values from GENERATOR at sizes 0, 1, 2 ...
A development helper, not a way to build generators."
  (test-check-gen--check generator "sample")
  (let ((n (or num-samples 10)))
    (cl-mapcar (lambda (i rnd)
                 (test-check-rose-root (test-check-gen--call generator rnd (mod i 200))))
               (number-sequence 0 (1- n))
               (test-check-random-split-n (test-check-random-make) n))))

(defun test-check-gen-generate (generator &optional size seed)
  "Return one value from GENERATOR at SIZE (30), from the integer SEED if given.
A development helper, not a way to build generators."
  (test-check-gen--check generator "generate")
  (test-check-rose-root
   (test-check-gen--call generator (test-check-random-make seed) (or size 30))))

(provide 'test-check-gen)
;;; test-check-gen.el ends here
