;;; baff.el --- Create a byte array from a file -*- lexical-binding: t -*-

;;; Copyright (C) 2020 Dave Footitt
;;;
;;; Author: Dave Footitt <dave.footitt@gmail.com>
;;; URL: https://github.com/dave-f/baff/
;;; Package-Requires: ((emacs "24.3"))
;;; Version: 1.0
;;; Keywords: convenience, usability

;;; This file is not part of GNU Emacs.

;;; License:
;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;;; Sometimes it is desirable to generate a byte array from a file for
;;; directly including into source code.
;;;
;;; `baff` provides this functionality via `M-x baff` and prompts for
;;; a filename, then creates a buffer containing that file's bytes as
;;; a byte array, eg:
;;;
;;; #include <array>
;;; #include <cstdint>
;;;
;;; // source : c:/dev/baff/README.md
;;; // sha256 : b2d9aa7ed942cf08d091f3cce3dd56603fef00f5082573cd8b8ad987d29d4351
;;;
;;; std::array<uint8_t,10> bytes = {
;;;     0x23, 0x20, 0x62, 0x61, 0x66, 0x66, 0x0d, 0x0a, 0x43, 0x72
;;; };
;;;
;;; This buffer can then be manipulated or saved how you wish.
;;;
;;; The default style is C++ but this can be changed to whatever style
;;; is desired via `M-x customize-group RET baff RET`

;;; Code:

(defgroup baff nil
  "Make a byte array from a file."
  :group 'programming)

(defcustom baff-header-function (lambda (filename contents)
                                   (insert "#include <array>\n"
                                           "#include <cstdint>\n\n"
                                           "// source : " filename "\n"
                                           "// sha256 : "
                                           (secure-hash 'sha256 contents)
                                           "\n\nstd::array<uint8_t,"
                                           (number-to-string (length contents))
                                           "> bytes = {\n"))
  "Function to run before any bytes are inserted.
Called with two arguments, the filename and its contents as a unibyte
string.  It should insert text into the current buffer."
  :type 'function
  :group 'baff)

(defcustom baff-footer-function (lambda (filename contents) (ignore filename contents) (insert "\n};"))
  "Function to run after all bytes have been inserted.
Called with two arguments, the filename and its contents as a unibyte
string.  It should insert text into the current buffer."
  :type 'function
  :group 'baff)

(defcustom baff-indent-function (lambda () (insert "    "))
  "Function to indent each line."
  :type 'function
  :group 'baff)

(defcustom baff-bytes-per-line 16
  "Number of bytes per line before a line break.
If zero or negative, all bytes are put on a single line."
  :type 'integer
  :group 'baff)

(defcustom baff-large-file 102400
  "If a file is larger than this value, baff asks for confirmation."
  :type 'integer
  :group 'baff)

;;;###autoload
(defun baff (arg)
  "Read file `ARG` into a buffer containing a byte array of its contents."
  (interactive "fFile to insert: ")
  (unless (file-regular-p arg)
    (user-error "Not a regular file: %s" arg))
  ;; Resolve symlinks, otherwise the size is that of the link itself.
  (let ((size (nth 7 (file-attributes (file-truename arg)))))
    (when (and (> size baff-large-file)
               (not (y-or-n-p (format "File is large (%d bytes) - insert anyway? " size))))
      (user-error "File considered too large")))
  (let* ((unibytes (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally arg)
                     (buffer-string)))
         (len (length unibytes))
         (count 0)
         (pr (make-progress-reporter "Working" 0 len)))
    (switch-to-buffer (get-buffer-create "*baff*"))
    (erase-buffer)
    (funcall baff-header-function arg unibytes)
    (when (> len 0)
      (funcall baff-indent-function))
    (while (< count len)
      (insert (format "0x%02x" (aref unibytes count)))
      (setq count (1+ count))
      (when (< count len)
        (insert ",")
        (if (and (> baff-bytes-per-line 0)
                 (= (% count baff-bytes-per-line) 0))
            (progn
              (progress-reporter-update pr count)
              (insert "\n")
              (funcall baff-indent-function))
          (insert " "))))
    (progress-reporter-done pr)
    (funcall baff-footer-function arg unibytes))
  t)

(provide 'baff)

;;; baff.el ends here
