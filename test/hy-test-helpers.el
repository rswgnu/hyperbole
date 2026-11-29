;;; hy-test-helpers.el --- unit test helpers         -*- lexical-binding: t; -*-

;; Author:       Mats Lidell <matsl@gnu.org>
;;
;; Orig-Date:    30-Jan-21 at 12:00:00
;; Last-Mod:     25-Nov-26 at 22:20:32 by Bob Weiner
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Copyright (C) 2021-2025  Free Software Foundation, Inc.
;; See the "HY-COPY" file for license information.
;;
;; This file is part of GNU Hyperbole.

;;; Commentary:

;;

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'hmouse-drv) ;; For `action-key'
(require 'hywiki)     ;; For `hywiki-word-face-at-p' and (require 'hypb)
(eval-when-compile (require 'cl-lib))

(defmacro hy-test-helpers:with-current-buffer (buffer-or-name &rest body)
  "Execute the forms in BODY with BUFFER-OR-NAME temporarily current.
Set window buffer to ensure *ert* test buffer is not the current buffer
when `body' runs.

BUFFER-OR-NAME must be a buffer or the name of an existing buffer.
The value returned is the value of the last form in BODY.  See
also `hy-test-helpers:with-temp-buffer'."
  (declare (indent 1) (debug t))
  `(save-current-buffer
     (set-window-buffer (selected-window) (set-buffer ,buffer-or-name))
     ,@body))

(defmacro hy-test-helpers:with-temp-buffer (&rest body)
  "Create a temporary buffer, and evaluate BODY there like `progn'.
Set window buffer to ensure *ert* test buffer is not the current buffer
when `body' runs.

The buffer does not run the hooks `kill-buffer-hook',
`kill-buffer-query-functions', and `buffer-list-update-hook'.
See also `with-temp-file' and `with-output-to-string'."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (set-window-buffer (selected-window) (current-buffer))
     ,@body))

(defmacro hy-test-helpers:with-time (descrip &rest body)
  "Log a message of DESCRIP; return the time in seconds to run rest, BODY."
  (declare (indent 1) (debug (form body)))
  (let* ((start (gensym "start"))
         (elapsed (gensym "elapsed")))
    `(let* ((,start (float-time))
            (,elapsed 0.0))
       ,@body
       (setq ,elapsed (- (float-time) ,start))
       (message "(%s): took %.2f seconds" ,descrip ,elapsed)
       ,elapsed)))

(defun hy-test-helpers:consume-input-events ()
  "Consume `kbd-key' events via `recursive-edit' for up to 0.5 seconds.
On any error or interrupt, clear the input queue of unread commands."
  (let ((timeout (run-with-timer
                  0.5 nil (lambda ()
                            (when (> (recursion-depth) 0)
                              (exit-recursive-edit))))))
    (unwind-protect
        (recursive-edit)
      (cancel-timer timeout)
      (setq unread-command-events nil))))

(defun hy-test-helpers:ensure-link-possible-type (type)
  "At point, ensure `hui:link-possible-types' returns a single TYPE."
  (let* ((possible-types (hui:link-possible-types default-directory
                                                  (current-buffer)))
	 (first-type (caar possible-types)))
    (should (= (length possible-types) 1))
    (should (equal first-type type))))

(defmacro hy-test-helpers:ert-simulate-keys (keys &rest body)
  "Execute BODY with KEYS as pseudo-interactive input.
Disable `vertico-mode' which can get in the way of standard key
processing."
  (declare (debug t) (indent 1))
  `(if (bound-and-true-p vertico-mode)
       (with-no-warnings
         (unwind-protect
	     (progn (vertico-mode 0)
		    (ert-simulate-keys ,keys ,@body))
	   (vertico-mode 1)))
     (ert-simulate-keys ,keys ,@body)))

(defun hy-test-helpers:should-last-message (msg captured)
  "Verify MSG is in CAPTURED text."
  (should (string-search msg captured)))

(defun hy-test-helpers:action-key-should-call-hpath:find (str)
  "Call action-key and check that hpath:find was called with STR."
  (let ((was-called nil))
    (cl-letf (((symbol-function 'hpath:find)
               (lambda (filename)
		 (if (not (and (stringp str) (stringp filename)))
		     (should (eq t (message "str = %s; filename = %s" str filename)))
		   (setq was-called (should (or (string= str filename)
						;; Support Windows paths
						(string= (expand-file-name str)
							 (expand-file-name filename)))))))))
      (action-key)
      (should was-called))))

(defun hy-test-helpers:hypb-function-should-call-hpath:find (function str)
  "Call FUNCTION and check that hpath:find was called with STR."
  (let ((was-called nil))
    (cl-letf (((symbol-function 'hpath:find)
               (lambda (filename)
                 (setq was-called (should (or (string= str filename) (string= str (expand-file-name filename))))))))
      (funcall function)
      (should was-called))))

(defun hy-test-helpers:kill-buffer (buffer)
  "Kill BUFFER if it exists."
  (unless buffer (debug))
  (when (get-buffer buffer)
    (kill-buffer buffer)))

(cl-defun hy-test-helpers-verify-hattr-at-p (&key actype args loc lbl-key name)
  "Verify the attribute of hbut at point.
Checks ACTYPE, ARGS, LOC, LBL-KEY and NAME."
  (hbut:at-p)
  (should (eq actype     (hattr:get 'hbut:current 'actype)))
  (should (equal args    (hattr:get 'hbut:current 'args)))
  (should (equal loc     (hattr:get 'hbut:current 'loc)))
  (should (equal lbl-key (hattr:get 'hbut:current 'lbl-key)))
  (should (equal name    (hattr:get 'hbut:current 'name))))

(defun hy-delete-file-and-buffer (file)
  "Delete FILE and buffer visiting file."
  (let ((buf (find-buffer-visiting file))
        ;; Prevents output to the echo area / stdout
        (inhibit-message t)
        ;; Prevents writing to the *Messages* buffer
        (message-log-max nil))
    (when buf
      (with-current-buffer buf
	(when (buffer-modified-p)
          (hypb:save-buffer-silently)
	  ;; If the save failed, ensure it shows non-modified before
	  ;; trying to kill it.
          (set-buffer-modified-p nil))
        (kill-buffer))))
  (unless (file-exists-p file)
    (message "WARNING: Deleting non-existent file: \"%s\"" (expand-file-name file)))
  (delete-file file))

(defun hy-delete-files-and-buffers (files)
  "Delete all FILES and all buffers visiting those files."
  (setq files (delq nil files))
  (dolist (f files)
    (hy-delete-file-and-buffer f)))

(defun hy-delete-dir-and-buffer (dir)
  "Delete DIR and buffer visiting directory."
  (let ((buf (find-buffer-visiting dir)))
    (when buf
      (kill-buffer buf))
    (delete-directory dir)))

(defun hy-make-random-wikiword (&optional length word-length)
  "Create a random WikiWord (string).
The WikiWord will have a total of LENGTH characters.  Each word part of
the WikiWord will have WORD-LENGTH characters.  The default LENGTH is 12
and the default WORD-LENGTH is 4."
  (unless length
    (setq length 12))
  (unless word-length
    (setq word-length 4))
  (let ((chars (vconcat (number-sequence ?a ?z)))
        (result ""))
    (dotimes (i length)
      (when (zerop (mod i word-length))
        (setq result (concat result " ")))
      (setq result (concat result (char-to-string (elt chars (random (length chars)))))))
    (replace-regexp-in-string "[[:space:]]" "" (capitalize result))))

(defvar hy-test-run-failing-flag nil
  "Non-nil means test cases that are known to fail will be tried.")

(defun hy-test-word-face-at-region (beg end)
  "Non-nil if all chars in region [BEG, END] have `hywiki--word-face'."
  (interactive "r")
  (let (no-face)
    (while (and (< beg end) (not no-face))
      (unless (hywiki-word-face-at-p beg)
        (setq no-face t))
      (setq beg (1+ beg)))
    (not no-face)))

(defmacro hy-test-mocked-feature (feature &rest body)
  "Mock FEATURE as being present."
  (declare (indent 1))
  `(let ((orig-featurep (symbol-function 'featurep)))
     (cl-letf (((symbol-function 'featurep)
                (lambda (f &optional subfeature)
                  (if (eq f ,feature)
                      t
                    (funcall orig-featurep f subfeature)))))
       ,@body)))

(defun hy-test-file-contents (file)
  "Return FILE contents as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun hy-test-get-resource-as-sexp (resource)
  "Read RESOURCE and return as sexp."
  (with-temp-buffer
    (insert-file-contents resource)
    (read (current-buffer))))

(defun hy-test-outline-as-string (&optional begin end)
  "Return buffer content as a string with hidden text replaced by ellipses.
The string contains what the outline actually looks like.  This
enables `string-match' tests for verifying text is hidden.  With
optional BEGIN and END only return that part of the buffer."
  (if (not begin) (setq begin (point-min)))
  (if (not end) (setq end (point-max)))
  (save-excursion
    (let ((result "")
          in-invisible-section)
      (goto-char begin)
      (while (< (point) end)
        (setq result
              (concat result
                      (if (get-char-property (point) 'invisible)
                          (cond ((not in-invisible-section)
                                 (setq in-invisible-section t)
                                 "...")
                                (t nil))
                        (progn
                          (if in-invisible-section
                              (setq in-invisible-section nil))
                          (char-to-string (char-after))))))
        (goto-char (1+ (point))))
      result)))

(provide 'hy-test-helpers)
;;; hy-test-helpers.el ends here
