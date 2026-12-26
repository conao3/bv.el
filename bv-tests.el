;;; bv-tests.el --- Test definitions for bv  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `bv'.


;;; Code:

(require 'cort)
(require 'bv)

(defun bv--hex (desc)
  "From Emacs data-tests.el from DESC."
  (let (bv nibbles)
    (dolist (c (string-to-list desc))
      (push (string-to-number (char-to-string c) 16) nibbles))
    (setf bv (make-bool-vector (* 4 (length nibbles)) nil))
    (let ((i 0))
      (dolist (n nibbles)
        (dotimes (_ 4)
          (aset bv i (> (logand 1 n) 0))
          (cl-incf i)
          (setf n (ash n -1)))))
    bv))

(defun bv--bin (desc)
  "From Emacs data-tests.el from DESC."
  (let (bv nibbles)
    (dolist (c (string-to-list desc))
      (push (string-to-number (char-to-string c) 2) nibbles))
    (setf bv (make-bool-vector (length nibbles) nil))
    (let ((i 0))
      (dolist (n nibbles)
        (dotimes (_ 1)
          (aset bv i (> (logand 1 n) 0))
          (cl-incf i)
          (setf n (ash n -1)))))
    bv))

(cort-deftest-generate bv-p :equal
  '(((bv-p (make-bool-vector 4 nil)) t)
    ((bv-p (make-list 4 nil)) nil)))

(cort-deftest-generate bv-ior :equal
  '(((bv-ior (bv--bin "00000000") (bv--bin "01010101")) (bv--bin "01010101"))
    ((bv-ior (bv--bin "01111111") (bv--bin "01010101")) (bv--bin "01111111"))
    ((bv-ior (bv--bin "01111111") (bv--bin "01111111")) (bv--bin "01111111"))))

(cort-deftest-generate bv-xor :equal
  '(((bv-xor (bv--bin "00000000") (bv--bin "01010101")) (bv--bin "01010101"))
    ((bv-xor (bv--bin "01111111") (bv--bin "01010101")) (bv--bin "00101010"))
    ((bv-xor (bv--bin "01111111") (bv--bin "01111111")) (bv--bin "00000000"))))

(cort-deftest-generate bv-and :equal
  '(((bv-and (bv--bin "00000000") (bv--bin "01010101")) (bv--bin "00000000"))
    ((bv-and (bv--bin "01111111") (bv--bin "01010101")) (bv--bin "01010101"))
    ((bv-and (bv--bin "01111111") (bv--bin "01111111")) (bv--bin "01111111"))))

(cort-deftest-generate bv-diff :equal
  '(((bv-diff (bv--bin "00000000") (bv--bin "01010101")) (bv--bin "00000000"))
    ((bv-diff (bv--bin "01111111") (bv--bin "01010101")) (bv--bin "00101010"))
    ((bv-diff (bv--bin "01111111") (bv--bin "01111111")) (bv--bin "00000000"))))

(cort-deftest-generate bv-not :equal
  '(((bv-not (bv--bin "00000000")) (bv--bin "11111111"))
    ((bv-not (bv--bin "01010101")) (bv--bin "10101010"))
    ((bv-not (bv--bin "01111111")) (bv--bin "10000000"))))

(cort-deftest-generate bv-equals :eq
  '(((let ((a (bv--bin "101")))
       (bv-equals a (copy-sequence a))) t)
    ((bv-equals (bv--bin "101") (bv--bin "0101")) nil)
    ((bv-equals (bv--bin "101") (bv--bin "001")) nil)
    ((bv-equals [nil t] (bv--bin "10")) t)))

(cort-deftest-generate bv-subsetp :eq
  '(((bv-subsetp (bv--bin "00000000") (bv--bin "11111111")) t)
    ((bv-subsetp (bv--bin "00001010") (bv--bin "00001110")) t)
    ((bv-subsetp (bv--bin "00001010") (bv--bin "00001010")) t)
    ((bv-subsetp (bv--bin "00001010") (bv--bin "00000010")) nil)
    ((bv-subsetp (bv--bin "00001010") (bv--bin "00000000")) nil)))

(cort-deftest-generate bv-base-conversion :equal
  '(((bv-from-oct "47") (bv--hex "27"))
    ((bv-from-bin "101") (bv--hex "5"))
    ((bv-from-hex "00FF") (bv--hex "00ff"))
    ((with-temp-buffer
       (let ((table (copy-case-table (current-case-table))))
         (set-case-syntax-pair ?A ?z table)
         (set-case-table table)
         (bv-to-hex (bv-from-hex "Af"))))
     "af")
    ((bv-from-dec 255) (bv--hex "ff"))
    ((bv-from-hex "") (make-bool-vector 0 nil))
    ((bv-to-oct (bv--hex "27")) "47")
    ((bv-to-bin (bv--hex "85")) "10000101")
    ((bv-to-hex (bv--bin "10101")) "15")
    ((bv-to-oct (bv--bin "10101")) "25")
    ((bv-to-hex (make-bool-vector 0 nil)) "0")
    ((bv-to-bin (bv--hex "00")) "0")
    ((bv-to-oct (bv--hex "00")) "0")
    ((let* ((hex "1000000000000000000000000000000000000001")
            (vector (bv-from-hex hex)))
       (list (bv-to-hex vector)
             (equal vector (bv-from-oct (bv-to-oct vector)))
             (equal vector (bv-from-bin (bv-to-bin vector)))))
     '("1000000000000000000000000000000000000001" t t))))

(cort-deftest-generate bv-invalid-input :equal
  '(((condition-case err (bv-from-bin "2") (error err))
     '(error "Invalid base-2 digit: 2"))
    ((condition-case err (bv-from-oct "8") (error err))
     '(error "Invalid base-8 digit: 8"))
    ((condition-case err (bv-from-hex "f ") (error err))
     (list 'error (format "Invalid base-16 digit: %c" ?\s)))
    ((condition-case nil (bv-from-dec -1) (wrong-type-argument 'invalid)) 'invalid)
    ((condition-case nil (bv-make -1) (wrong-type-argument 'invalid)) 'invalid)
    ((condition-case nil (bv-test (bv--bin "1") -1)
       (wrong-type-argument 'invalid))
     'invalid)))

(cort-deftest-generate bv-reject-other-sequences :equal
  '(((mapcar (lambda (fn)
               (condition-case nil
                   (funcall fn "10")
                 (wrong-type-argument 'invalid)))
             '(bv-to-bin bv-to-oct bv-to-hex bv-to-list bv-clone))
     '(invalid invalid invalid invalid invalid))
    ((condition-case nil (bv-test [nil t] 2) (wrong-type-argument 'invalid))
     'invalid)
    ((let ((vector (vector t t t)))
       (list (condition-case nil (bv-nclear vector 1 2)
               (wrong-type-argument 'invalid))
             (condition-case nil (bv-nflip vector 1 2)
               (wrong-type-argument 'invalid))
             (condition-case nil (bv-nshift vector -1)
               (wrong-type-argument 'invalid))
             (condition-case nil (bv-nshift vector 0)
               (wrong-type-argument 'invalid))
             vector))
     '(invalid invalid invalid invalid [t t t]))))

(cort-deftest-generate bv-set-bit-indices :equal
  '(((bv-from-indices '(4 0 2 4)) (bv--bin "10101"))
    ((bv-from-indices '(4 0 2) 7) (bv--bin "0010101"))
    ((bv-from-indices nil 5) (bv--bin "00000"))
    ((bv-from-indices nil 0) (make-bool-vector 0 nil))
    ((bv-from-indices nil) (make-bool-vector 0 nil))
    ((bv-to-indices (bv--bin "0010101")) '(0 2 4))
    ((bv-to-indices (bv--bin "00000")) nil)
    ((bv-to-indices (make-bool-vector 0 nil)) nil)
    ((let ((vector (bv--bin "0001010")))
       (bv-from-indices (bv-to-indices vector) (length vector)))
     (bv--bin "0001010"))
    ((let ((vector (bv-from-indices '(1024 7 0) 1026)))
       (list (length vector) (bv-cardinality vector) (bv-to-indices vector)))
     '(1026 3 (0 7 1024)))
    ((condition-case nil (bv-from-indices '(0) 0) (args-out-of-range 'invalid))
     'invalid)
    ((condition-case nil (bv-from-indices '(2) 2) (args-out-of-range 'invalid))
     'invalid)
    ((condition-case nil (bv-from-indices '(1 -1)) (wrong-type-argument 'invalid))
     'invalid)
    ((condition-case nil (bv-from-indices '(1 2.0)) (wrong-type-argument 'invalid))
     'invalid)
    ((condition-case nil (bv-from-indices '(1 . 2)) (wrong-type-argument 'invalid))
     'invalid)
    ((let ((indices (list 1)))
       (setcdr indices indices)
       (condition-case nil (bv-from-indices indices)
         (wrong-type-argument 'invalid)))
     'invalid)
    ((condition-case nil (bv-from-indices nil -1) (wrong-type-argument 'invalid))
     'invalid)
    ((condition-case nil (bv-to-indices [nil t]) (wrong-type-argument 'invalid))
     'invalid)))

(cort-deftest-generate bv-mutation :equal
  '(((let ((vector (bv--bin "11111")))
       (list (bv-clear vector 1 4) vector))
     (list (bv--bin "10001") (bv--bin "11111")))
    ((let ((vector (bv--bin "00101")))
       (list (bv-flip vector) vector))
     (list (bv--bin "11010") (bv--bin "00101")))
    ((let ((vector (bv--bin "111")))
       (list (eq vector (bv-nclear vector)) vector))
     (list t (bv--bin "000")))
    ((let ((vector (bv--bin "0011")))
       (list (eq vector (bv-nflip vector)) vector))
     (list t (bv--bin "1100")))
    ((let ((vector (bv--bin "0011")))
       (list (eq vector (bv-nflip vector 1 3)) vector))
     (list t (bv--bin "0101")))
    ((let ((vector (bv--bin "111")))
       (list (condition-case nil (bv-nclear vector 1 4)
               (args-out-of-range 'out-of-range))
             vector))
     (list 'out-of-range (bv--bin "111")))
    ((let ((vector (bv--bin "001")))
       (list (eq vector (bv-nclear vector 3 3))
             (eq vector (bv-nflip vector 1 1)) vector))
     (list t t (bv--bin "001")))
    ((let ((vector (make-bool-vector 0 nil)))
       (list (eq vector (bv-nclear vector))
             (eq vector (bv-nflip vector))))
     '(t t))))

(cort-deftest-generate bv-shifting :equal
  '(((let ((vector (bv--bin "101")))
       (list (bv-nshift vector 2) vector))
     (list (bv--bin "00010100") (bv--bin "101")))
    ((let ((vector (bv--bin "1011")))
       (list (eq vector (bv-nshift vector -2)) vector))
     (list t (bv--bin "0010")))
    ((let ((vector (bv--bin "1011")))
       (list (eq vector (bv-nshift vector -4)) vector))
     (list t (bv--bin "0000")))
    ((let ((vector (bv--bin "111")))
       (list (eq vector (bv-nshift vector -100)) vector))
     (list t (bv--bin "000")))
    ((let ((vector (make-bool-vector 0 nil)))
       (list (eq vector (bv-nshift vector 0))
             (eq vector (bv-nshift vector -1))))
     '(t t))))

(cort-deftest-generate bv-bit-iteration :equal
  '(((bv-to-list (bv--bin "10110")) '(2 4 16))
    ((bv-test (bv--bin "10110") 20) t)
    ((bv-test (bv--bin "10110") 33) nil)
    ((bv-test (bv--bin "10110") 0) nil)
    ((bv-test (make-bool-vector 0 nil) 1) nil)
    ((let ((vector (bv--bin "10110")) values)
       (bv-dolist (bit vector (nreverse values))
         (push bit values)))
     '(2 4 16))
    ((bv-mapcar #'1+ (bv--bin "10110")) '(3 5 17))
    ((if (fboundp 'bignump)
         (let ((mask (ash 1 100)))
           (list (bv-to-list (bv-from-dec mask))
                 (bv-test (bv-from-dec mask) mask)))
       (let ((vector (make-bool-vector 100 nil)))
         (aset vector 99 t)
         (list (condition-case err (bv-to-list vector) (error err))
               (bv-test vector most-positive-fixnum))))
     (if (fboundp 'bignump)
         (list (list (ash 1 100)) t)
       '((error "Bit 99 cannot be represented as a positive integer") nil)))))

(cort-deftest-generate bv-ascii-table :equal
  '(((let ((name "*bv ASCII Table*")
           (print-length 1))
       (unwind-protect
           (save-window-excursion
             (bv-show-table)
             (with-current-buffer name
               (let ((lines (split-string (buffer-string) "\n" t)))
                 (list (length lines)
                       (length (delete-dups (mapcar #'length lines)))
                       (string-match-p "[[:cntrl:]]" (nth 11 lines))
                       (car (last lines))))))
         (when (get-buffer name)
           (kill-buffer name))))
     '(66 1 nil "| 063 | 03f | 00111111 |    #&8\"?\" || 127 | 07f | 01111111 | #&8\"\\177\" |"))))

;; (provide 'bv-tests)

;;; bv-tests.el ends here
