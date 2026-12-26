;;; baff-test.el --- Tests for baff -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L . -l baff-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'wid-edit)
(require 'baff)

(defun baff-test--output (bytes)
  "Run `baff' on a temporary file containing BYTES and return the array body."
  (let ((file (make-temp-file "baff-test"))
        (baff-header-function #'ignore)
        (baff-footer-function #'ignore))
    (unwind-protect
        (let ((coding-system-for-write 'binary))
          (write-region bytes nil file nil 'silent)
          (save-window-excursion
            (baff file)
            (with-current-buffer "*baff*" (buffer-string))))
      (delete-file file))))

(ert-deftest baff-test-empty ()
  (should (equal (baff-test--output "") "")))

(ert-deftest baff-test-raw-bytes ()
  (should (equal (baff-test--output (unibyte-string 0 13 10 128 255))
                 "    0x00, 0x0d, 0x0a, 0x80, 0xff")))

(ert-deftest baff-test-wrapping ()
  (let ((line (concat "    " (mapconcat #'identity (make-list 16 "0x61") ", "))))
    (should (equal (baff-test--output (make-string 16 ?a)) line))
    (should (equal (baff-test--output (make-string 17 ?a))
                   (concat line ",\n    0x61")))))

(ert-deftest baff-test-no-wrapping ()
  (let ((baff-bytes-per-line 0))
    (should (equal (baff-test--output "abc") "    0x61, 0x62, 0x63"))))

(ert-deftest baff-test-large-file ()
  (let ((baff-large-file 2) (answer nil))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) answer)))
      (should-error (baff-test--output "abc") :type 'user-error)
      (setq answer t)
      (should (equal (baff-test--output "abc") "    0x61, 0x62, 0x63")))))

(ert-deftest baff-test-not-a-file ()
  (should-error (baff temporary-file-directory) :type 'user-error))

(ert-deftest baff-test-custom-style ()
  "Header, footer, indent and line width can all be customised."
  (let* ((file (make-temp-file "baff-test"))
         (calls nil)
         (baff-bytes-per-line 2)
         (baff-indent-function (lambda () (insert "\t")))
         (baff-header-function
          (lambda (filename contents)
            (push (list 'header filename contents) calls)
            (insert (format "const unsigned char data[%d] = {\n" (length contents)))))
         (baff-footer-function
          (lambda (filename contents)
            (push (list 'footer filename contents) calls)
            (insert "\n}; /* end */\n"))))
    (unwind-protect
        (progn
          (write-region "abc" nil file nil 'silent)
          (save-window-excursion
            (baff file)
            (should (equal (with-current-buffer "*baff*" (buffer-string))
                           (concat "const unsigned char data[3] = {\n"
                                   "\t0x61, 0x62,\n"
                                   "\t0x63\n"
                                   "}; /* end */\n"))))
          (should (equal (nreverse calls)
                         `((header ,file "abc") (footer ,file "abc")))))
      (delete-file file))))

(ert-deftest baff-test-options-are-customizable ()
  "Every option is in the baff group and its default matches its type."
  (dolist (option '(baff-header-function baff-footer-function
                    baff-indent-function baff-bytes-per-line baff-large-file))
    (should (custom-variable-p option))
    ;; Anonymous functions show up as bytecode in Customize once compiled.
    (when (string-suffix-p "-function" (symbol-name option))
      (should (symbolp (default-value option))))
    (should (assq option (get 'baff 'custom-group)))
    (should (widget-apply (widget-convert (get option 'custom-type))
                          :match (default-value option)))))

(provide 'baff-test)

;;; baff-test.el ends here
