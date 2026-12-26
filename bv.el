;;; bv.el --- Bool-vector utilities  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/bv.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Convert and manipulate bool-vectors.  Run M-x bv-show-table to
;; inspect the ASCII codes and their bool-vector representations.


;;; Code:

(require 'cl-lib)

(defgroup bv nil
  "Bool-vector utilities."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/bv.el"))

(defun bv-make (length &optional init)
  "Make a `bool-vector' of LENGTH rounded up to a multiple of four.
Set all elements to INIT (nil by default)."
  (cl-check-type length (integer 0 *))
  (make-bool-vector (* (ceiling length 4) 4) init))

(defalias 'bv-p #'bool-vector-p)
(defalias 'bv-ior #'bool-vector-union)
(defalias 'bv-xor #'bool-vector-exclusive-or)
(defalias 'bv-and #'bool-vector-intersection)
(defalias 'bv-diff #'bool-vector-set-difference)
(defalias 'bv-not #'bool-vector-not)
(defalias 'bv-subsetp #'bool-vector-subsetp)
(defalias 'bv-count-consecutive #'bool-vector-count-consecutive)
(defalias 'bv-count-population #'bool-vector-count-population)
(defalias 'bv-get #'aref)
(defalias 'bv-set #'aset)

(defun bv--from-base (str bits)
  "Read a base-2^BITS unsigned integer from STR into a `bool-vector'."
  (cl-check-type str string)
  (let ((base (ash 1 bits))
        (result (bv-make (* (length str) bits))))
    (dotimes (i (length str))
      (let* ((char (aref str (- (length str) i 1)))
             (digit (cond
                     ((<= ?0 char ?9) (- char ?0))
                     ((<= ?a char ?f) (+ 10 (- char ?a)))
                     ((<= ?A char ?F) (+ 10 (- char ?A))))))
        (unless (and digit (< digit base))
          (error "Invalid base-%d digit: %c" base char))
        (dotimes (bit bits)
          (aset result (+ (* i bits) bit)
                (not (zerop (logand (ash 1 bit) digit)))))))
    result))

(defun bv--to-base (a bits)
  "Format `bool-vector' A in base 2^BITS without leading zeroes."
  (cl-check-type a bool-vector)
  (let* ((len (length a))
         (digits (ceiling len bits))
         (result (make-string digits ?0))
         (first digits))
    (dotimes (i digits)
      (let ((digit 0)
            (offset (* i bits)))
        (dotimes (bit (min bits (- len offset)))
          (when (aref a (+ offset bit))
            (setq digit (logior digit (ash 1 bit)))))
        (unless (zerop digit)
          (setq first (- digits i 1))
          (aset result first (aref "0123456789abcdef" digit)))))
    (if (= first digits) "0" (substring result first))))

(defun bv-from-hex (str)
  "Return a `bool-vector' from hexadecimal digit string STR."
  (bv--from-base str 4))

(defun bv-from-oct (str)
  "Return a `bool-vector' from octal digit string STR."
  (bv--from-base str 3))

(defun bv-from-bin (str)
  "Return a `bool-vector' from binary digit string STR."
  (bv--from-base str 1))

(defun bv-from-dec (int)
  "Return a `bool-vector' from nonnegative integer INT."
  (cl-check-type int (integer 0 *))
  (bv-from-hex (format "%x" int)))

(defun bv-to-hex (a)
  "Return the unsigned value of A as a hexadecimal string."
  (bv--to-base a 4))

(defun bv-to-oct (a)
  "Return the unsigned value of A as an octal string."
  (bv--to-base a 3))

(defun bv-to-bin (a)
  "Return the unsigned value of A as a binary string."
  (bv--to-base a 1))

(defun bv--proper-list-p (object)
  "Return non-nil if OBJECT is a proper list."
  ;; `proper-list-p' was added after Emacs 26.
  (null (nthcdr (safe-length object) object)))

(defun bv-from-indices (indices &optional length)
  "Return a new `bool-vector' with the zero-based INDICES set.
INDICES is a proper list of nonnegative integers.  The indices may
be unsorted and may repeat.  LENGTH, when non-nil, is the exact
number of bits, and every index must be less than LENGTH.  When
LENGTH is nil, use the smallest length that fits all indices, or
zero if INDICES is empty."
  (cl-check-type indices (satisfies bv--proper-list-p))
  (cl-check-type length (or null (integer 0 *)))
  (let ((last-index -1))
    (dolist (index indices)
      (cl-check-type index (integer 0 *))
      (when (and length (>= index length))
        (signal 'args-out-of-range (list indices index length)))
      (setq last-index (max last-index index)))
    (let ((result (make-bool-vector (or length (1+ last-index)) nil)))
      (dolist (index indices)
        (aset result index t))
      result)))

(defun bv-to-indices (a)
  "Return the zero-based set-bit indices of `bool-vector' A, in order.
Unlike `bv-to-list', return only the indices, not powers of two."
  (cl-check-type a bool-vector)
  (let (indices)
    (dotimes (i (length a))
      (when (aref a i)
        (push i indices)))
    (nreverse indices)))

(defun bv-to-list (a)
  "Return the powers of two for the set bits of A, in ascending order."
  (cl-check-type a bool-vector)
  (let (result)
    (dotimes (i (length a))
      (when (aref a i)
        (let ((mask (ash 1 i)))
          (unless (> mask 0)
            (error "Bit %d cannot be represented as a positive integer" i))
          (push mask result))))
    (nreverse result)))

(defun bv-mapc (fn a)
  "Call FN for the power of two of each set bit of A."
  (mapc fn (bv-to-list a)))

(defun bv-mapcar (fn a)
  "Collect the results of calling FN for each set-bit power of two in A."
  (mapcar fn (bv-to-list a)))

(defmacro bv-dolist (spec &rest body)
  "Evaluate BODY for the power of two of each set bit.
SPEC is (VAR VECTOR [RESULT]), as in `dolist'."
  (declare (indent 1) (debug ((symbolp form &optional form) body)))
  (cl-destructuring-bind (var vector &optional result) spec
    `(dolist (,var (bv-to-list ,vector) ,result)
       ,@body)))

(defun bv--check-range (a from to)
  "Check that FROM and TO bound a half-open range in A."
  (unless (and (integerp from) (integerp to) (<= 0 from to (length a)))
    (signal 'args-out-of-range (list a from to))))

(defun bv-nclear (a &optional from to)
  "Clear bits of A from FROM inclusive to TO exclusive, and return A.
FROM defaults to zero and TO defaults to the length of A."
  (cl-check-type a bool-vector)
  (let ((from (or from 0))
        (to (or to (length a))))
    (bv--check-range a from to)
    (cl-loop for i from from below to do (aset a i nil))
    a))

(defun bv-clear (a &optional from to)
  "Return a copy of A with bits from FROM inclusive to TO exclusive cleared.
FROM defaults to zero and TO defaults to the length of A."
  (bv-nclear (bv-clone a) from to))

(defun bv-nflip (a &optional from to)
  "Flip bits of A from FROM inclusive to TO exclusive, and return A.
FROM defaults to zero and TO defaults to the length of A."
  (cl-check-type a bool-vector)
  (if (and (null from) (null to))
      (bool-vector-not a a)
    (let ((from (or from 0))
          (to (or to (length a))))
      (bv--check-range a from to)
      (cl-loop for i from from below to do (aset a i (not (aref a i))))
      a)))

(defun bv-flip (a &optional from to)
  "Return a copy of A with bits from FROM inclusive to TO exclusive flipped.
FROM defaults to zero and TO defaults to the length of A."
  (bv-nflip (bv-clone a) from to))

(defun bv-nshift (a count)
  "Shift A by COUNT bits and return the resulting `bool-vector'.
For positive COUNT, shift toward higher indices into a new vector
with length rounded up to a multiple of four.  For negative COUNT,
shift toward index zero in place, discarding bits that fall off.
For zero COUNT, return A."
  (cl-check-type a bool-vector)
  (cl-check-type count integer)
  (let ((len (length a)))
    (cond
     ((> count 0)
      (let ((result (bv-make (+ len count))))
        (dotimes (i len)
          (aset result (+ i count) (aref a i)))
        result))
     ((< count 0)
      (let ((remaining (max 0 (+ len count))))
        (dotimes (i remaining)
          (aset a i (aref a (- i count))))
        (bv-nclear a remaining)))
     (t a))))

(defalias 'bv-cardinality #'bool-vector-count-population)

(defun bv-emptyp (a)
  "Return t if A has no set bits, regardless of its length."
  (= 0 (bv-cardinality a)))

(defun bv-anyp (a)
  "Return t if A has at least one set bit."
  (not (bv-emptyp a)))

(defun bv-allp (a)
  "Return t if all bits of A are set, including if A has length zero."
  (= (length a) (bv-cardinality a)))

(defun bv-clone (a)
  "Return a copy of `bool-vector' A with the same length."
  (cl-check-type a bool-vector)
  (copy-sequence a))

(defun bv-test (a int)
  "Return non-nil if `bool-vector' A shares a set bit with integer mask INT."
  (cl-check-type a bool-vector)
  (cl-check-type int (integer 0 *))
  (cl-loop for i below (length a)
           for mask = int then (ash mask -1)
           while (> mask 0)
           thereis (and (aref a i) (not (zerop (logand mask 1))))))

(defun bv-same-length (a b)
  "Return t if A and B are same length."
  (= (length a) (length b)))

(defun bv-equals (a b)
  "Return t if A equals B."
  (if (and (bool-vector-p a) (bool-vector-p b))
      (equal a b)
    (catch 'break
      (unless (bv-same-length a b)
        (throw 'break nil))
      (dotimes (i (length a))
        (unless (eq (aref a i) (aref b i))
          (throw 'break nil)))
      t)))

(defun bv--ascii-column (code)
  "Format CODE in decimal, hexadecimal, binary and `bool-vector' notation."
  (let* ((vector (bv-from-dec code))
         (bin (bv-to-bin vector)))
    (format " %03d | %03x | %s%s | %9s "
            code code (make-string (- 8 (length bin)) ?0) bin
            (if (or (< code 32) (= code 127))
                (format "#&%d\"\\%o\"" (length vector) code)
              (prin1-to-string vector)))))

(defun bv-show-table ()
  "Show the ASCII table with Emacs Lisp `bool-vector' notation."
  (interactive)
  (let ((print-length nil))
    (with-help-window "*bv ASCII Table*"
      (princ "| Dec | Hex |   Bin    |        bv || Dec | Hex |   Bin    |        bv |\n")
      (princ "|-----+-----+----------+-----------++-----+-----+----------+-----------|\n")
      (dotimes (i 64)
        (princ (format "|%s||%s|\n"
                       (bv--ascii-column i)
                       (bv--ascii-column (+ i 64))))))))

(provide 'bv)

;;; bv.el ends here
