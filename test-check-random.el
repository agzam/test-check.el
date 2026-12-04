;;; test-check-random.el --- Splittable random numbers for test-check -*- lexical-binding: t; -*-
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

(require 'seq)
(require 'subr-x)

(defconst test-check-random--mask (1- (ash 1 64))
  "Mask that keeps the low 64 bits of an integer.")

(defconst test-check-random--golden-gamma #x9e3779b97f4a7c15
  "Odd increment of a generator made from a seed.")

(defun test-check-random--mix64 (z)
  "Scramble the 64-bit integer Z into a well-distributed 64-bit integer."
  (let* ((z (logand (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9)
                    test-check-random--mask))
         (z (logand (* (logxor z (ash z -27)) #x94d049bb133111eb)
                    test-check-random--mask)))
    (logxor z (ash z -31))))

(defun test-check-random--mix-gamma (z)
  "Turn the 64-bit integer Z into an odd increment with enough bit transitions."
  (let* ((z (logand (* (logxor z (ash z -33)) #xff51afd7ed558ccd)
                    test-check-random--mask))
         (z (logand (* (logxor z (ash z -33)) #xc4ceb9fe1a85ec53)
                    test-check-random--mask))
         (z (logior (logxor z (ash z -33)) 1)))
    (if (< (logcount (logxor z (ash z -1))) 24)
        (logxor z #xaaaaaaaaaaaaaaaa)
      z)))

(defun test-check-random--advance (rng n)
  "Return the seed of RNG moved N increments forward."
  (logand (+ (car rng) (* n (cdr rng))) test-check-random--mask))

(defun test-check-random-make (&optional seed)
  "Return a random number generator for the integer SEED.
Without SEED, seed it from the clock and Emacs's own `random'.
A generator is immutable: draw from it once, or split it."
  (let ((seed (or seed
                  (logxor (thread-last (float-time) (* 1000) truncate)
                          (random most-positive-fixnum)))))
    (cons (logand seed test-check-random--mask) test-check-random--golden-gamma)))

(defun test-check-random-long (rng)
  "Return a random integer from 0 below 2^64, drawn from RNG."
  (test-check-random--mix64 (test-check-random--advance rng 1)))

(defun test-check-random-double (rng)
  "Return a random float from 0.0 below 1.0, drawn from RNG."
  (thread-first (test-check-random-long rng) (ash -11) (* (ldexp 1.0 -53))))

(defun test-check-random-split (rng)
  "Split RNG into two independent generators, returned as a cons cell.
The seeds the halves use never repeat the one `test-check-random-long' uses."
  (let ((left-seed (test-check-random--advance rng 3)))
    (cons (cons left-seed (cdr rng))
          (cons (test-check-random--mix64 (test-check-random--advance rng 2))
                (test-check-random--mix-gamma left-seed)))))

(defun test-check-random-split-n (rng n)
  "Return a list of N independent generators split from RNG."
  (if (< n 2)
      (and (= n 1) (list rng))
    (named-let next ((rng rng) (n n) (acc nil))
      (if (= n 1)
          (cons rng acc)
        (let ((halves (test-check-random-split rng)))
          (next (car halves) (1- n) (cons (cdr halves) acc)))))))

(defun test-check-random--words (range)
  "Return how many 64-bit words cover RANGE distinct values."
  (named-let next ((words 1))
    (if (<= range (ash 1 (* 64 words)))
        words
      (next (1+ words)))))

(defun test-check-random--bits (rng words)
  "Return a random integer of WORDS 64-bit words drawn from RNG."
  (if (= words 1)
      (test-check-random-long rng)
    (seq-reduce (lambda (acc r) (logior (ash acc 64) (test-check-random-long r)))
                (test-check-random-split-n rng words)
                0)))

(defun test-check-random-uniform (rng lower upper)
  "Return a random integer from LOWER to UPPER inclusive, drawn from RNG.
Rejection sampling keeps every value equally likely."
  (when (< upper lower)
    (error "Empty range: %s to %s" lower upper))
  (let* ((range (1+ (- upper lower)))
         (words (test-check-random--words range))
         (span (ash 1 (* 64 words)))
         (limit (- span (mod span range))))
    (named-let try ((rng rng))
      (let ((x (test-check-random--bits rng words)))
        (if (< x limit)
            (+ lower (mod x range))
          (try (car (test-check-random-split rng))))))))

(provide 'test-check-random)
;;; test-check-random.el ends here
