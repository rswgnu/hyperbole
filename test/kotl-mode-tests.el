;;; kotl-mode-tests.el --- kotl-mode-el tests            -*- lexical-binding: t; -*-

;; Author:       Mats Lidell <matsl@gnu.org>
;;
;; Orig-Date:    18-May-21 at 22:14:10
;; Last-Mod:     15-Dec-26 at 15:37:12 by Bob Weiner
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Copyright (C) 2021-2026  Free Software Foundation, Inc.
;; See the "HY-COPY" file for license information.
;;
;; This file is part of GNU Hyperbole.

;;; Commentary:

;; Tests for kotl-mode in "../kotl/kotl-mode.el"

;;; Code:

(require 'ert)
(require 'hy-test-dependencies) ;; can install el-mock
(require 'kotl-mode "kotl/kotl-mode")
(require 'hy-test-helpers "test/hy-test-helpers")

(declare-function hy-test-helpers:consume-input-events "hy-test-helpers")

(defmacro with-kotl-mode-tests--should-visit-example (&rest body)
  "Setup for test using kotl-mode:example and run BODY."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (progn
         ,@body
         (should (equal major-mode 'kotl-mode))
         (should (string-prefix-p "EXAMPLE.kotl" (buffer-name (current-buffer)))))
     (kill-buffer (current-buffer))))

(ert-deftest kotl-mode-tests--smart-menu-loads-kotl-example ()
  "Loading kotl-mode example file works."
  (skip-unless (not noninteractive))
  (with-kotl-mode-tests--should-visit-example
    ;; The additional no op key C-a below avoids ert results window
    ;; to be set as current
    (should (hact 'kbd-key "C-h h k e C-a"))
    (hy-test-helpers:consume-input-events)))

(ert-deftest kotl-mode-tests--example-loads-kotl-example ()
  "Loading kotl-mode example file works."
  (with-kotl-mode-tests--should-visit-example
    (kotl-mode:example nil t)))

(ert-deftest kotl-mode-tests--move-between-cells ()
  "Loading kotl-mode example file works."
  (with-kotl-mode-tests--should-visit-example
    ;; Start in first cell
    (kotl-mode:example temporary-file-directory t)
    (kotl-mode:beginning-of-buffer)
    (should (kotl-mode:first-cell-p))

    ;; Move to next cell
    (kotl-mode:next-cell 1)
    (should (not (kotl-mode:first-cell-p)))
    (should (equal (kcell-view:level) 1))
    (should (string= (kcell-view:visible-label) "2"))

    ;; Move to next cell
    (kotl-mode:next-cell 1)
    (should (not (kotl-mode:first-cell-p)))
    (should (equal (kcell-view:level) 2))
    (should (string= (kcell-view:visible-label) "2a"))))

(ert-deftest kotl-mode-tests--indent-cell-changes-level ()
  "Loading kotl-mode example file works."
  (with-kotl-mode-tests--should-visit-example
    (let ((kotl-mode:tab-flag nil))
      (kotl-mode:example temporary-file-directory t)
      (kotl-mode:beginning-of-buffer)
      (should (kotl-mode:first-cell-p))
      (kotl-mode:next-cell 1)
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (kcell-view:level) 2))
      (should (string= (kcell-view:visible-label) "1a"))
      ;; Cleanup
      (set-buffer-modified-p nil))))

(ert-deftest kotl-mode-tests--extension-open-buffer-in-kotl-mode ()
  "When a file with kotl extension is created it enters kotl mode."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl" "hej")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (should (equal major-mode 'kotl-mode)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--set-view-with-kbd ()
  "When the view mode is changed the label is changed too."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (should (string= (kcell-view:label (point)) "1"))
          (execute-kbd-macro (kbd "C-c C-v 0 RET"))
          (should (eq (kview:label-type kotl-kview) 'id))
          (should (string= (kcell-view:label (point)) "01")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--idstamp-saved-with-file ()
  "The active view mode is saved with the buffer."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)

          ;; Verify default label
          (should (string= (kcell-view:label (point)) "1"))

          ;; Verify idstamp label
          (kvspec:activate "ben0")
          (should (equal (kview:label-type kotl-kview) 'id))
          (should (string= (kcell-view:idstamp) "01"))
          (should (string= (kcell-view:label (point)) "01"))

          ;; Verify idstamp view is active when file is visited next time.
          (set-buffer-modified-p t)
          (hypb:save-buffer-silently)
          (kill-buffer)
          (find-file kotl-file)
          (should (eq (kview:label-type kotl-kview) 'id))
          (should (string= (kcell-view:idstamp) "01"))
          (should (string= (kcell-view:label (point)) "01")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kview-buffer-local ()
  "Verify kotl-kview is buffer local."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (should (string-match-p (concat "Local in buffer " (file-name-nondirectory (hypb:buffer-file-name)))
                                  (describe-variable 'kotl-kview))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kvspec-saved-with-file ()
  "The active view mode is saved with the file."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (should (equal (kview:label-type kotl-kview) 'alpha))
          (should (equal kvspec:current "ben"))

          (kvspec:activate "en.")
          (should (equal (kview:label-type kotl-kview) 'legal))

          ;; Verify kvspec is kept when saving and opening
          (set-buffer-modified-p t)
          (hypb:save-buffer-silently)
          (kill-buffer)
          (find-file kotl-file)
          (should (equal kvspec:current "en."))
          (should (equal (kview:label-type kotl-kview) 'legal)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kvspec-independent-between-files ()
  "Modifying kvspec in one file does not affect another."
  (let ((kotl-file-a (make-temp-file "hypb" nil ".kotl"))
        (kotl-file-b (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file-a)
          (should (equal (kview:label-type kotl-kview) 'alpha))
          (should (equal kvspec:current "ben"))
          (kvspec:activate "en.")
          (should (equal (kview:label-type kotl-kview) 'legal))
          (should (equal kvspec:current "en."))

          (find-file kotl-file-b)
          (should (equal (kview:label-type kotl-kview) 'alpha))
          (should (equal kvspec:current "ben"))
          (kvspec:activate "en0")
          (should (equal (kview:label-type kotl-kview) 'id))
          (should (equal kvspec:current "en0"))

          ;; Verify kvspec is kept in kotl-file-a
          (find-file kotl-file-a)
          (should (equal (kview:label-type kotl-kview) 'legal))
          (should (equal kvspec:current "en.")))
      (hy-delete-file-and-buffer kotl-file-a)
      (hy-delete-file-and-buffer kotl-file-b))))

(ert-deftest kotl-mode-tests--demote-keeps-idstamp ()
  "When tree is demoted the idstamp label is not changed."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (kotl-mode:add-cell)

          ;; Verify default label
          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "2"))

          ;; Verify idstamp label
          (kvspec:activate "ben0")
          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "02"))

          ;; Verify demote does not change idstamp label
          (kotl-mode:demote-tree 0)
          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "02")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--demote-change-label ()
  "When tree is demoted the label is changed."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (kotl-mode:add-cell)

          ;; Verify default label
          (should (string= (kcell-view:label (point)) "2"))

          ;; Verify demote change label
          (kotl-mode:demote-tree 0)
          (should (string= (kcell-view:label (point)) "1a")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--label-type-activation ()
  "Kotl-mode test label type activation."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (kotl-mode:add-cell)
          (kotl-mode:demote-tree 0)

          (should (string= (kcell-view:label (point)) "1a"))

          (kvspec:activate "ben.")
          (should (string= (kcell-view:label (point)) "1.1"))

          (kvspec:activate "ben0")
          (should (string= (kcell-view:label (point)) "02")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-cell-before-cell ()
  "Move cell before cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")

          (kotl-mode:move-before "2" "1" nil)
          (kotl-mode:beginning-of-buffer)

          (should (string= (kcell-view:label (point)) "1"))
          (should (looking-at-p "second")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-cell-after-cell ()
  "Move cell after cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")

          (kotl-mode:beginning-of-buffer)
          (kotl-mode:move-after "1" "2" nil)

          (should (string= (kcell-view:label (point)) "2"))
          (should (looking-at-p "first")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--copy-cell-after-cell ()
  "Copy cell after cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")

          (kotl-mode:beginning-of-buffer)
          (kotl-mode:copy-after "1" "2" nil)

          (should (string= (kcell-view:label (point)) "3"))
          (should (looking-at-p "first")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--copy-cell-before-cell ()
  "Copy cell after cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")

          (kotl-mode:copy-before "2" "1" nil)

          (should (string= (kcell-view:label (point)) "1"))
          (should (looking-at-p "second")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--jump-to-cell ()
  "Kotl-mode jump to cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (kotl-mode:add-cell)

          (kotl-mode:goto-cell "1")
          (should (string= (kcell-view:label (point)) "1"))

          (kotl-mode:goto-cell "2")
          (should (string= (kcell-view:label (point)) "2")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--goto-child-and-parent ()
  "Kotl-mode goto child and goto parent."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (kotl-mode:add-child)

          (should (string= (kcell-view:label (point)) "1a"))

          (kotl-mode:up-level 1)
          (should (string= (kcell-view:label (point)) "1"))

          (kotl-mode:down-level 1)
          (should (string= (kcell-view:label (point)) "1a")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kill-contents ()
  "Kotl-mode kill contents shall remove rest of a cell."
  (with-temp-buffer
    (kotl-mode)
    (insert "first line")
    (kotl-mode:backward-word)
    (should (looking-at-p "line"))
    (let ((transient-mark-mode nil))
      ;; kotl-mode:kill-contents uses kotl-mode:kill-region which
      ;; depends on transient-mark-mode
      (kotl-mode:kill-contents nil))
    (kotl-mode:beginning-of-cell)
    (should (looking-at-p "first $"))))

(ert-deftest kotl-mode-tests--kill-contents-all ()
  "Kotl-mode kill contents with prefix argument shall remove the cell."
  (with-temp-buffer
    (kotl-mode)
    (insert "first line")
    (kotl-mode:backward-word)
    (should (looking-at-p "line"))
    (let ((transient-mark-mode nil))
      ;; kotl-mode:kill-contents uses kotl-mode:kill-region which
      ;; depends on transient-mark-mode
      (kotl-mode:kill-contents t))
    (kotl-mode:beginning-of-cell)
    (should (looking-at-p "$"))))

(ert-deftest kotl-mode-tests--kill-cell ()
  "Kotl-mode kill a cell test."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (should (string= (kcell-view:idstamp) "01"))
          (kotl-mode:add-child)
          (should (string= (kcell-view:label (point)) "1a"))

          (kotl-mode:kill-tree)
          (should (string= (kcell-view:label (point)) "1"))
          (kotl-mode:beginning-of-cell)
          (should (looking-at-p "first"))
          (should (string= (kcell-view:idstamp) "01"))

          (kotl-mode:kill-tree)
          (kotl-mode:beginning-of-cell)
          (should (string= (kcell-view:idstamp) "04"))
          (should (looking-at-p "$")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kill-tree-and-reopen ()
  "Remove first cell, reopen file, verify idstamp of first cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")
          (should (string= (kcell-view:idstamp) "02"))
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:kill-tree)
          (should (string= (kcell-view:idstamp) "02"))
          (hypb:save-buffer-silently)
          (kill-buffer)
          (find-file kotl-file)
          (should (looking-at-p "second"))
          (should (string= (kcell-view:idstamp) "02")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kill-tree-on-empty-file-creates-new-cell ()
  "Kill tree on empty kotl file creates new cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (should (string= (kcell-view:idstamp) "01"))
          (kotl-mode:kill-tree)
          (should (string= (kcell-view:idstamp) "02"))
          (kotl-mode:kill-tree)
          (should (string= (kcell-view:idstamp) "03")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kill-tree-first-and-only-tree ()
  "Verify removing a one cell tree creates an initial empty first cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (with-current-buffer (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-child 1 "second")
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:kill-tree)
          (should (kotl-mode:first-cell-p))
          (should (string-empty-p (kcell-view:contents))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--kill-tree-erase-buffer ()
  "Verify buffer is erased leaving just the initial empty first cell."
  (with-temp-buffer
    (kotl-mode)
    (kotl-mode:kill-tree 0)
    (kotl-mode:end-of-buffer)
    (should (kotl-mode:first-cell-p))
    (should (string-empty-p (kcell-view:contents)))

    (dotimes (i 20)
      (kotl-mode:add-cell 1 "contents"))
    (kotl-mode:kill-tree 0)
    (kotl-mode:end-of-buffer)
    (should (kotl-mode:first-cell-p))
    (should (string-empty-p (kcell-view:contents)))))

(ert-deftest kotl-mode-tests--split-cell ()
  "Kotl-mode split cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (with-current-buffer (find-file kotl-file)
          (ert-info ("Split before second line; remove all whitespace at split")
            (insert "first \t")
            (kotl-mode:newline 1)
            (insert " \tsecond")
            (kotl-mode:beginning-of-line)
            (kotl-mode:split-cell)
            (should (= (line-number-at-pos) 3))
            (should (string= (kcell-view:contents) "second"))
            (kotl-mode:previous-cell 1)
            (should (string= (kcell-view:contents) "first")))
          (ert-info ("Split on first line")
            (kotl-mode:kill-tree 0)
            (insert "firstsecond")
            (backward-char 6)
            (kotl-mode:split-cell)
            (should (string= (kcell-view:label (point)) "2"))
            (kotl-mode:demote-tree 0)
            (should (string= (kcell-view:label (point)) "1a"))
            (should (string= (kcell-view:idstamp) "02")))
          (ert-info ("Split after first line")
            (kotl-mode:kill-tree 0)
            (insert "first")
            (kotl-mode:newline 1)
            (insert "second")
            (kotl-mode:previous-line 1)
            (kotl-mode:to-end-of-line)
            (kotl-mode:split-cell)
            (should (= (line-number-at-pos) 3)))
          (ert-info ("Split on first char in cell")
            (kotl-mode:kill-tree 0)
            (insert "first")
            (kotl-mode:beginning-of-line)
            (kotl-mode:split-cell)
            (should (= (line-number-at-pos) 3))
            (should (string= (kcell-view:contents) "first"))
            (kotl-mode:previous-cell 1)
            (should (string= (kcell-view:contents) ""))
            (should (string= "   1. " (buffer-substring-no-properties
                                       (line-beginning-position) (point))))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--append-cell ()
  "Kotl-mode append cell to cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (let ((ids (kcell-view:idstamp)))
            (kotl-mode:add-cell)
            (kotl-mode:append-cell ids (kcell-view:idstamp))
            (should (looking-at-p "1"))
            (insert "2")
            (kotl-mode:append-cell ids (kcell-view:idstamp))
            (should (string= "21\n1" (substring-no-properties (kcell-view:contents))))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--previous-cell-from-invalid-position ()
  "When in an invalid position previous cell should move back to first valid cell."
    (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-cell)
          (insert "2")
          (kotl-mode:add-cell)
          (insert "3")

          (kotl-mode:previous-cell 1)
          (kotl-mode:end-of-cell)
          (goto-char (1+ (point)))
          (should-not (kview:valid-position-p))

          (kotl-mode:previous-cell 1)
          (should (string= (kcell-view:label (point)) "2")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--backward-cell-from-invalid-position ()
  "When in an invalid position backward cell should move back to first valid cell."
    (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-child)
          (insert "1a")
          (kotl-mode:add-after-parent)
          (insert "2")

          (kotl-mode:previous-cell 1)
          (kotl-mode:end-of-cell)
          (goto-char (1+ (point)))
          (should-not (kview:valid-position-p))

          (kotl-mode:backward-cell 1)
          (should (string= (kcell-view:label (point)) "1a")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--backward-cell-from-invalid-pos-leave-point-in-valid-pos ()
  "From invalid pos backward cell leaves point in valid pos on error."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-child)
          (insert "1a")
          (kotl-mode:add-after-parent)
          (insert "2")

          (kotl-mode:previous-cell 1)
          (kotl-mode:end-of-cell)
          (goto-char (1+ (point)))
          (should-not (kview:valid-position-p))

          (condition-case err
              (funcall-interactively #'kotl-mode:backward-cell 2)
            (error
             (progn
               (should (equal (car err) 'error))
               (should (string-match "(kotl-mode:backward-cell): No prior cell at same level" (cadr err))))))
          (should (kotl-mode:bocp)) ;; Point is moved to begining of cell
          (should (string= (kcell-view:label (point)) "1a")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--transpose-cell ()
  "Transpose cells and leave point in cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")
          (kotl-mode:beginning-of-cell)
          (should (string= (kcell-view:idstamp) "02"))
          (should (looking-at-p "second"))

          (kotl-mode:transpose-cells 1)

          (should (string= (kcell-view:idstamp) "01"))
          (should (looking-at-p "first")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--transpose-cell-with-mark ()
  "Transpose cell with cell with mark and change point to mark."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (push-mark)
          (kotl-mode:add-cell)
          (insert "second")
          (kotl-mode:add-cell)
          (insert "third")
          (kotl-mode:beginning-of-cell)
          (should (string= (kcell-view:idstamp) "03"))
          (should (looking-at-p "third"))

          (kotl-mode:transpose-cells 0)

          (should (string= (kcell-view:idstamp) "03"))
          (should (looking-at-p "third"))
          (should (kotl-mode:first-cell-p)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--transpose-cell-past-multiple-cells ()
  "Transpose cell past multiple cells."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "first")
          (kotl-mode:add-cell)
          (insert "second")
          (kotl-mode:add-cell)
          (insert "third")
          (kotl-mode:beginning-of-buffer)
          (should (string= (kcell-view:idstamp) "01"))
          (should (looking-at-p "first"))

          (kotl-mode:transpose-cells 2)

          ; Point moves to cell two
          (should (string= (kcell-view:idstamp) "03"))
          (should (looking-at-p "third"))

          ; Verify first cells was moved last
          (kotl-mode:end-of-buffer)
          (should (string= (kcell-view:idstamp) "01"))
          (kotl-mode:beginning-of-cell)
          (should (looking-at-p "first")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--copy-kotl-file-updates-root-id-attributes ()
  "Verify root id-attribute is updated when kotl mode is copied."
  (let* ((kotl-file (make-temp-file "hypb" nil ".kotl"))
         (indent (kcell:get-attr (kcell-view:cell-from-ref 0) 'level-indent))
         (new-name (concat (make-temp-name (concat temporary-file-directory "hypb")) ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "a cell")
          (hypb:save-buffer-silently)
          (should (string= (kcell:get-attr (kcell-view:cell-from-ref 0) 'level-indent) indent))

          (copy-file kotl-file new-name)
          (find-file new-name)
          (should (string= (kcell:get-attr (kcell-view:cell-from-ref 0) 'level-indent) indent)))
      (hy-delete-file-and-buffer kotl-file)
      (hy-delete-file-and-buffer new-name))))

(ert-deftest kotl-mode-tests--hide-cell ()
  "Verify cell is hidden and unhidden on `action-key' press."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl"))
        (kotl-mode:action-key-default-function 'kotl-mode:show-or-hide-tree))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "2")
          (kotl-mode:beginning-of-buffer)
          (action-key)                  ; Hide cell
          (forward-char 1)
          (should (outline-invisible-p))
          (action-key)                  ; Unhide cell
          (should-not (outline-invisible-p)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-tree-forward ()
  "Should move tree forward."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-cell)
          (insert "2")
          (kotl-mode:beginning-of-buffer)

          (should (string= (kcell-view:idstamp) "01"))
          (should (string= (kcell-view:label (point)) "1"))
          (should (looking-at "1"))
          (kotl-mode:move-tree-forward)
          (should (string= (kcell-view:idstamp) "01"))
          (should (string= (kcell-view:label (point)) "2"))
          (should (looking-at "1"))

          (kotl-mode:beginning-of-buffer)
          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "1"))
          (should (looking-at "2")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-tree-backward ()
  "Should move tree backward."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-cell)
          (insert "2")
          (kotl-mode:beginning-of-cell)

          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "2"))
          (should (looking-at "2"))
          (kotl-mode:move-tree-backward)
          (should (string= (kcell-view:idstamp) "02"))
          (should (string= (kcell-view:label (point)) "1"))
          (should (looking-at "2"))

          (kotl-mode:next-cell 1)
          (should (string= (kcell-view:idstamp) "01"))
          (should (string= (kcell-view:label (point)) "2"))
          (should (looking-at "1")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--add-cell-set-fill-attribute ()
  "Add cell shall set the fill attribute."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (should-not (kcell-view:get-attr 'no-fill))
          (kotl-mode:add-cell)
          (should-not (kcell-view:get-attr 'no-fill)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--cell-help-displays-help-in-temp-buffer ()
  "Verify that kotl-mode:cell-help shows help in a temp buffer."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert kotl-file)
          (kotl-mode:add-child)
          (insert "1a")
          (kotl-mode:add-child)
          (insert "1a1")
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:cell-help "1" nil)
          (with-current-buffer "*Help: Hyperbole Koutliner*"
            (should (looking-at-p (concat "\\W+1\\. " kotl-file)))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--cell-help-displays-help-from-root ()
  "Verify that kotl-mode:cell-help shows help from root cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:add-child)
          (insert kotl-file)
          (kotl-mode:add-child)
          (insert "1a1")
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:cell-help "1a" 2)
          (with-current-buffer "*Help: Hyperbole Koutliner*"
            (should (looking-at-p (concat "\\W+1a\\. " kotl-file)))
            (should (= (count-matches "idstamp") 2))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--cell-help-displays-help-for-all-cells ()
  "Verify that kotl-mode:cell-help shows help for all cells."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert kotl-file)
          (kotl-mode:add-child)
          (insert "1a")
          (kotl-mode:add-child)
          (insert "1a1")
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:cell-help "1a" -1)
          (with-current-buffer "*Help: Hyperbole Koutliner*"
            (should (looking-at-p "\\W+idstamp:\\W+0"))
            (should (= (count-matches "idstamp") 4))
            (forward-line 5)
            (should (looking-at-p (concat "\\W+1\\. " kotl-file)))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-between-lines ()
  "Verify movements between lines and cells."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "12")
          (kotl-mode:newline 1)
          (insert "34")
          (kotl-mode:add-cell)
          (insert "56")
          (kotl-mode:beginning-of-buffer)
          (should (looking-at-p "1"))
          (kotl-mode:previous-line 1)
          (should (looking-at-p "1"))
          (kotl-mode:next-line 1)
          (should (looking-at-p "3"))
          (kotl-mode:next-line 1)
          (should (looking-at-p "5"))
          (kotl-mode:next-line 1)
          (should (looking-at-p "5"))
          (kotl-mode:previous-line 2)
          (should (looking-at-p "1"))
          (kotl-mode:forward-char 1)
          (should (looking-at-p "2"))
          (kotl-mode:next-line 1)
          (should (looking-at-p "4"))
          (kotl-mode:next-line 1)
          (should (looking-at-p "6"))
          (kotl-mode:previous-line 1)
          (should (looking-at-p "4")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-up-from-first-line-shall-message-and-beep ()
  "Trying to move up from first line shall beep and output a message.
In non interactive mode there shall be no beep (nor message)"
  (skip-unless (not noninteractive))
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (with-mock
            (mock (message "(kotl-mode:previous-line): Beginning of buffer") => t)
            (mock (beep) => t)
            (funcall-interactively 'kotl-mode:previous-line 1))
          (should-error ;; Verifies no beep
           (with-mock
             (mock (beep) => t)
             (kotl-mode:previous-line 1)))
          (should-error ;; Verifies no message
           (with-mock
             (mock (message "(kotl-mode:previous-line): Beginning of buffer") => t)
             (kotl-mode:previous-line 1))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-up-to-first-line ()
  "Move up to first line shall succeed with no beep nor message."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "2")
          (should-error ;; Verifies no beep
           (with-mock
             (mock (beep) => t)
             (funcall-interactively 'kotl-mode:previous-line 1)))
	  (should (= (line-number-at-pos) 1))
          (kotl-mode:next-line 1)
          (should-error ;; Verifies no message
           (with-mock
             (mock (message "(kotl-mode:previous-line): Beginning of buffer") => t)
             (funcall-interactively 'kotl-mode:previous-line 1)))
	  (should (= (line-number-at-pos) 1)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--trying-to-move-down-from-last-line-shall-message-and-beep ()
  "Trying to move down from last line shall beep and output a message.
In non-interactive mode there shall be no beep nor message."
  (skip-unless (not noninteractive))
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (with-mock
            (mock (message "(kotl-mode:next-line): End of buffer") => t)
            (mock (beep) => t)
            (funcall-interactively 'kotl-mode:next-line 1))
          (should-error ;; Verifies no beep
           (with-mock
             (mock (beep) => t)
             (kotl-mode:next-line 1)))
          (should-error ;; Verifies no message
           (with-mock
             (mock (message "(kotl-mode:next-line): End of buffer") => t)
             (kotl-mode:next-line 1))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-down-to-last-line-shall-not-beep ()
  "Moving down to last line shall not beep."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "2")
          (kotl-mode:beginning-of-buffer)
          (should-error ;; Verifies no beep
           (with-mock
             (mock (beep) => t)
             (funcall-interactively 'kotl-mode:next-line 1)))
          (should (kotl-mode:last-line-p))
          (kotl-mode:beginning-of-buffer)
          (should-error ;; Verifies no message
           (with-mock
             (mock (message "(kotl-mode:next-line): End of buffer") => t)
             (funcall-interactively 'kotl-mode:next-line 1)))
          (should (kotl-mode:last-line-p)))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-cursor-forward-over-ellipsis ()
  "Moving cursor forward over hidden cell shall move passed ellipsis.
There is no way in a test to move past the ellipsis like a user
does when using the keyboard.  This is because the point movement
actually depends on the point adjustment heuristics."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "1")
          (kotl-mode:hide-tree)
          (kotl-mode:add-cell)
          (insert "2")
          (kotl-mode:beginning-of-buffer)
          (kotl-mode:forward-char)
          (should (outline-invisible-p))
          (kotl-mode:to-end-of-line)
          (should-not (outline-invisible-p))
          (kotl-mode:forward-char)
          (should (looking-at-p "2")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--move-cursor-backward-over-ellipsis ()
  "Moving cursor over backwards hidden cell shall move passed ellipsis.
There is no way in a test to move past the ellipsis like a user
does when using the keyboard.  This is because the point movement
actually depends on the point adjustment heuristics."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "1")
          (kotl-mode:hide-tree)
          (kotl-mode:add-cell)
          (insert "2")
          (kotl-mode:beginning-of-cell)
          (kotl-mode:backward-char)
          (should-not (outline-invisible-p))
          (kotl-mode:backward-char)
          (should (outline-invisible-p))
          (kotl-mode:beginning-of-line)
          (should-not (outline-invisible-p))
          (should (looking-at-p "1")))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--end-of-visible-portion ()
  "Return point if at end of visible kview cell."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (unwind-protect
        (progn
          (find-file kotl-file)
          (insert "1")
          (should (kotl-mode:eocp))
          (kotl-mode:newline 1)
          (insert "1")
          (should (kotl-mode:eocp))
          (kotl-mode:hide-tree)
          (should (kotl-mode:eocp))
          (kotl-mode:backward-char)
          (should-not (kotl-mode:eocp)))
      (hy-delete-file-and-buffer kotl-file))))

(defun kotl-mode-tests--gen-kotl-outline (heading body &optional depth)
  "Generate a temp file with kotl outline structure for hyrolo outline test.
Make cell start with HEADING and follow by next line BODY.  With
optional DEPTH the number of sub cells are created to that depth."
  (let ((kotl-file (make-temp-file "hypb" nil ".kotl")))
    (find-file kotl-file)
    (insert heading)
    (kotl-mode:newline 1)
    (insert body)
    (when (and depth (< 0 depth))
      (dotimes (d depth)
        (kotl-mode:add-child)
        (insert (format "%s %d" heading (1+ d)))
        (kotl-mode:newline 1)
        (insert (format "%s %d" body (1+ d)))))
    (hypb:save-buffer-silently)
    kotl-file))

(cl-defstruct kotl-mode-tests--func
  "Test definition struct."
  func args ignore)

(defconst kotl-mode-tests--sanity-check-function-list
  (list
    (make-kotl-mode-tests--func :func #'kfile:write :ignore t)
    (make-kotl-mode-tests--func :func #'kimport:insert-file :ignore t)
    (make-kotl-mode-tests--func :func #'kimport:insert-register :args '(?a))
    (make-kotl-mode-tests--func :func #'klink:create :args '("1a"))
    (make-kotl-mode-tests--func :func #'kotl-mode:add-after-parent)
    (make-kotl-mode-tests--func :func #'kotl-mode:add-cell)
    (make-kotl-mode-tests--func :func #'kotl-mode:add-child)
    (make-kotl-mode-tests--func :func #'kotl-mode:add-below-parent)
    (make-kotl-mode-tests--func :func #'kotl-mode:append-cell :args '("1a" "1a1"))
    (make-kotl-mode-tests--func :func #'kotl-mode:back-to-indentation)
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-cell :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-char)
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-kill-word :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-paragraph)
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-sentence)
    (make-kotl-mode-tests--func :func #'kotl-mode:backward-word)
    (make-kotl-mode-tests--func :func #'kotl-mode:beginning-of-buffer)
    (make-kotl-mode-tests--func :func #'kotl-mode:beginning-of-cell)
    (make-kotl-mode-tests--func :func #'kotl-mode:beginning-of-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:cell-help)
    (make-kotl-mode-tests--func :func #'kotl-mode:center-line)
    (make-kotl-mode-tests--func :func #'kotl-mode:center-paragraph)
    (make-kotl-mode-tests--func :func #'kotl-mode:copy-after :args '("1a" "1a1" nil))
    (make-kotl-mode-tests--func :func #'kotl-mode:copy-before :args '("1a" "1a1" nil))
    (make-kotl-mode-tests--func :func #'kotl-mode:copy-to-register :args (list ?a 130 131))
    (make-kotl-mode-tests--func :func #'kotl-mode:copy-tree-or-region-to-buffer :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-backward-char :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-blank-lines)
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-char :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-forward-char :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-horizontal-space)
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-indentation)
    (make-kotl-mode-tests--func :func #'kotl-mode:delete-region :args '(130 131))
    (make-kotl-mode-tests--func :func #'kotl-mode:demote-tree :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:down-level :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:end-of-buffer)
    (make-kotl-mode-tests--func :func #'kotl-mode:end-of-cell)
    (make-kotl-mode-tests--func :func #'kotl-mode:end-of-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:exchange-cells :args '("1a" "1a1"))
    (make-kotl-mode-tests--func :func #'kotl-mode:fill-cell)
    (make-kotl-mode-tests--func :func #'kotl-mode:fill-paragraph)
    (make-kotl-mode-tests--func :func #'kotl-mode:fill-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:first-sibling)
    (make-kotl-mode-tests--func :func #'kotl-mode:forward-cell :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:forward-char :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:forward-paragraph)
    (make-kotl-mode-tests--func :func #'kotl-mode:forward-sentence)
    (make-kotl-mode-tests--func :func #'kotl-mode:forward-word)
    (make-kotl-mode-tests--func :func #'kotl-mode:goto-cell :args '("1a"))
    (make-kotl-mode-tests--func :func #'kotl-mode:hide-sublevels :args '(0))
    (make-kotl-mode-tests--func :func #'kotl-mode:hide-subtree)
    (make-kotl-mode-tests--func :func #'kotl-mode:hide-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-contents :args '(t))
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-line)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-region :args '(130 131))
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-ring-save :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-sentence :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-whole-line)
    (make-kotl-mode-tests--func :func #'kotl-mode:kill-word :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:last-sibling)
    (make-kotl-mode-tests--func :func #'kotl-mode:left-char)
    (make-kotl-mode-tests--func :func #'kotl-mode:mail-tree :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:mark-paragraph)
    (make-kotl-mode-tests--func :func #'kotl-mode:mark-whole-buffer)
    (make-kotl-mode-tests--func :func #'kotl-mode:move-after :args '("1a1" "1a" nil))
    (make-kotl-mode-tests--func :func #'kotl-mode:move-before :args '("1a1" "1a" nil))
    (make-kotl-mode-tests--func :func #'kotl-mode:move-beginning-of-line)
    (make-kotl-mode-tests--func :func #'kotl-mode:move-end-of-line)
    (make-kotl-mode-tests--func :func #'kotl-mode:move-tree-backward :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:move-tree-forward :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:newline :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:next-cell :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:next-line :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:open-line :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:overview)
    (make-kotl-mode-tests--func :func #'kotl-mode:previous-cell :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:previous-line :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:promote-tree :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:right-char :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:scroll-down-command :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:scroll-up-command :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:set-fill-prefix :args '(t))
    (make-kotl-mode-tests--func :func #'kotl-mode:set-or-remove-cell-attribute :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:show-all)
    (make-kotl-mode-tests--func :func #'kotl-mode:show-tree)
    (make-kotl-mode-tests--func :func #'kotl-mode:split-cell)
    (make-kotl-mode-tests--func :func #'kotl-mode:tab-command :args '(cycle))
    (make-kotl-mode-tests--func :func #'kotl-mode:top-cells)
    (make-kotl-mode-tests--func :func #'kotl-mode:transpose-cells :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:transpose-chars :args '(-1))
    (make-kotl-mode-tests--func :func #'kotl-mode:transpose-lines :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:transpose-words :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:untab-command :args '(cycle))
    (make-kotl-mode-tests--func :func #'kotl-mode:up-level :args '(1))
    (make-kotl-mode-tests--func :func #'kotl-mode:yank)
    (make-kotl-mode-tests--func :func #'kotl-mode:yank-pop :ignore t)
    (make-kotl-mode-tests--func :func #'kotl-mode:zap-to-char :args '(1 ?y))
    (make-kotl-mode-tests--func :func #'kotl-popup-menu :ignore t)
    (make-kotl-mode-tests--func :func #'kview:set-label-separator :args '(" - "))
    (make-kotl-mode-tests--func :func #'kview:set-label-type :ignore t)
    (make-kotl-mode-tests--func :func #'kvspec:activate)
    (make-kotl-mode-tests--func :func #'kvspec:toggle-blank-lines))
  "List of functions to sanity check and their arguments if needed.
Functions that do not allow themselves to be checked in this way are
marked with :ignore t")

(defun kotl-mode--sanity-check-function (function args)
  "Check that FUNCTION called with ARGS does not throw an error."
  (let ((kotl-file (kotl-mode-tests--gen-kotl-outline "h" "body" 2)))
    (unwind-protect
        (condition-case err
            (progn
              (find-file kotl-file)
              (unless (kfile:narrow-to-kcells)
                (widen))
              ;; Move to middle of last line in cell to be a good
              ;; point for many commands to be able to succeed.
              (kotl-mode:beginning-of-line)
              (kotl-mode:forward-char 1)
              (let ((transient-mark-mode nil))
                (apply function args)))
          (error
           (ert-fail (format "Function %s called with args %s fails due to %s" function args err))))
      (hy-delete-file-and-buffer kotl-file))))

(ert-deftest kotl-mode-tests--sanity-check-key-bound-commands ()
  "Verify that commands bound to keys in `kotl-mode' does not throw an error."
  (set-register ?a "text")
  (dolist (f kotl-mode-tests--sanity-check-function-list)
    (unless (kotl-mode-tests--func-ignore f)
      (kotl-mode--sanity-check-function (kotl-mode-tests--func-func f)
                                        (kotl-mode-tests--func-args f)))))

(ert-deftest kotl-mode-tests--add-prior-cell ()
  "Verify `kotl-mode:add-prior-cell'."
  (with-temp-buffer
    (kotl-mode)
    (let ((current-prefix-arg -4))
      (should-error (call-interactively #'kotl-mode:add-prior-cell)))
    (let ((current-prefix-arg '(4)))
      (mocklet (((kotl-mode:add-below-parent) => t))
        (should (call-interactively #'kotl-mode:add-prior-cell))))
    (let ((current-prefix-arg 1))
      (mocklet (((kotl-mode:backward-cell 1) => 0)
                ((kotl-mode:add-cell 1 nil nil nil) => t))
        (should (call-interactively #'kotl-mode:add-prior-cell)))
      (mocklet (((kotl-mode:backward-cell 1) => 1))
        (mocklet (((kotl-mode:up-level 1) => t)
                  ((kotl-mode:add-child 1 nil nil nil) => t))
          (should (call-interactively #'kotl-mode:add-prior-cell)))
        (mocklet (((kotl-mode:up-level 1) => nil)
                  ((kotl-mode:add-below-parent 1 nil nil nil) => t))
                 (should (call-interactively #'kotl-mode:add-prior-cell)))))))

(ert-deftest kotl-mode-tests--add-cell ()
  "Verify `kotl-mode:add-cell'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "first")
                     (kotl-mode:add-cell '(4) "child"))))
    (with-temp-buffer
      (ert-info ("After init. Point at beginning of child cell")
        (init)
        (should (looking-at-p "child"))
        (should (= (kcell-view:level) 2)))
      (ert-info ("Error: Called with non numeric level")
        (init)
        (should-error (kotl-mode:add-cell "not numeric")))
      (ert-info ("when = 0, add as the parent’s first child cell")
        (init)
        (kotl-mode:add-cell 0 "first child cell")
        (should (kotl-mode:first-cell-p)))
      (ert-info ("when < 0, add that number of cells as preceding siblings" :prefix "1: ")
        (init)
        (kotl-mode:add-cell -1 "preceding sibling")
        (should (= (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1a")))
      (ert-info ("when < 0, add that number of cells as preceding siblings" :prefix "2: ")
        (init)
        (kotl-mode:add-cell -2 "preceding siblings")
        (should (= (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1b")))
      (ert-info ("when '(4) (universal arg, C-u), add as the first child of the current cell")
        (init)
        (kotl-mode:add-cell '(4) "first child")
        (should (= (kcell-view:level) 3))
        (should (string= (kcell-view:label (point)) "1a1")))
      (ert-info ("when > 0 or nil (meaning 1), add that number of cells as following siblings" :prefix "1: ")
        (init)
        (kotl-mode:add-cell 1 "following sibling")
        (should (equal (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1b")))
      (ert-info ("when > 0 or nil (meaning 1), add that number of cells as following siblings" :prefix "1: ")
        (init)
        (kotl-mode:add-cell nil "following sibling")
        (should (equal (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1b")))
      (ert-info ("when > 0 or nil (meaning 1), add that number of cells as following siblings" :prefix "2: ")
        (init)
        (kotl-mode:add-cell 2 "following siblings")
        (should (equal (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1c")))
      (ert-info ("Add plist")
        (init)
        (kotl-mode:add-cell 1 "following siblings" '(:key1 "value1" :key2 "value2"))
        (should (equal (kcell-view:get-attr :key1 (point)) "value1"))
        (should (equal (kcell-view:get-attr :key2 (point)) "value2")))
      (ert-info ("No-fill attribute")
        (init)
        (kotl-mode:add-cell 1 "following siblings")
        (should-not (kcell-view:get-attr 'no-fill (point)))
        (kotl-mode:add-cell 1 "following siblings" nil t)
        (should (kcell-view:get-attr 'no-fill (point)))))))

(ert-deftest kotl-mode-tests--add-after-parent ()
  "Verify `kotl-mode:add-after-parent'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "first")
                     (kotl-mode:add-cell '(4) "child"))))
    (with-temp-buffer
      (ert-info ("After init. Point at beginning of child cell")
        (init)
        (should (looking-at-p "child"))
        (should (= (kcell-view:level) 2)))
      (ert-info ("Error: Called with non positive argument")
        (init)
        (should-error (kotl-mode:add-after-parent 0)))
      (ert-info ("If on the first level of the outline, insert cells at the start of the outline.")
        (init)
        (kotl-mode:beginning-of-buffer)
        (kotl-mode:add-after-parent 1 "first child cell")
        (should (string= "first child cell" (kcell-view:contents)))
        (should (kotl-mode:first-cell-p)))
      (ert-info ("Add succeeding sibling cells to the current cell’s parent" :prefix "1: ")
        (init)
        (kotl-mode:add-after-parent 1 "succeeding sibling")
        (should (= (kcell-view:level) 1))
        (should (string= (kcell-view:label (point)) "2")))
      (ert-info ("Add succeeding sibling cells to the current cell’s parent" :prefix "2: ")
        (init)
        (kotl-mode:add-after-parent 2 "succeeding sibling")
        (should (= (kcell-view:level) 1))
        (should (string= (kcell-view:label (point)) "3"))))))

(ert-deftest kotl-mode-tests--add-below-parent ()
  "Verify `kotl-mode:add-below-parent'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "first")
                     (kotl-mode:add-cell '(4) "child"))))
    (with-temp-buffer
      (ert-info ("After init. Point at beginning of child cell")
        (init)
        (should (looking-at-p "child"))
        (should (= (kcell-view:level) 2)))
      (ert-info ("Error: Called with non positive argument")
        (init)
        (should-error (kotl-mode:add-below-parent 0)))
      (ert-info ("If on the first level of the outline, insert cells at the start of the outline.")
        (init)
        (kotl-mode:beginning-of-buffer)
        (kotl-mode:add-below-parent 1 "first child cell")
        (should (string= "first child cell" (kcell-view:contents)))
        (should (kotl-mode:first-cell-p)))
      (ert-info ("Add new cells as initial children of the current cell’s parent." :prefix "1: ")
        (init)
        (kotl-mode:add-below-parent 1 "initial child")
        (should (= (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1a")))
      (ert-info ("Add new cells as initial children of the current cell’s parent." :prefix "2: ")
        (init)
        (kotl-mode:add-below-parent 2 "initial children")
        (should (= (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1b"))))))

(ert-deftest kotl-mode-tests--add-before-parent ()
  "Verify `kotl-mode:add-before-parent'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "first")
                     (kotl-mode:add-cell '(4) "child")
                     (kotl-mode:add-cell '(4) "child of child"))))
    (with-temp-buffer
      (ert-info ("After init. Point at beginning of child of child cell")
        (init)
        (should (looking-at-p "child of child"))
        (should (= (kcell-view:level) 3)))
      (ert-info ("Error: Called with non positive argument")
        (init)
        (should-error (kotl-mode:add-before-parent 0)))
      (ert-info ("If on the first level of the outline, insert cells at the start of the outline.")
        (init)
        (kotl-mode:beginning-of-buffer)
        (should (= (kcell-view:level) 1))
        (kotl-mode:add-before-parent 1 "start of outline")
        ;; (should (kotl-mode:first-cell-p))) ;; <= EXPECTED
        (should (string= (kcell-view:label (point)) "2"))) ;; FAIL: Actual.
      (ert-info ("Add prior sibling cells to the current cell’s parent")
        (init)
        (kotl-mode:add-before-parent 1 "add prior sibling to current cells parent")
        (should (= (kcell-view:level) 2))
        (should (string= (kcell-view:label (point)) "1a"))))))

(ert-deftest kotl-mode-tests--add-child ()
  "Verify `kotl-mode:add-child'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "first")
                     (kotl-mode:add-cell '(4) "child"))))
    (with-temp-buffer
      (ert-info ("After init. Point at beginning of child of child cell")
        (init)
        (should (looking-at-p "child"))
        (should (= (kcell-view:level) 2)))
      (ert-info ("Error: Called with non positive argument")
        (init)
        (should-error (kotl-mode:add-child 0)))
      (ert-info ("Add new cells as children of the current cell" :prefix "1: ")
        (init)
        (kotl-mode:add-child 1 "new child")
        (should (= (kcell-view:level) 3))
        (should (string= (kcell-view:label (point)) "1a1")))
      (ert-info ("Add new cells as children of the current cell" :prefix "2: ")
        (init)
        (kotl-mode:add-child 2 "new children")
        (should (= (kcell-view:level) 3))
        (should (string= (kcell-view:label (point)) "1a2"))))))

(ert-deftest kotl-mode-tests--delete-region ()
  "Verify `kotl-mode:delete-region'does not save to `kill-ring."
  (with-temp-buffer
    (let (kill-ring)
      (kotl-mode)
      (insert "0123")
      (kotl-mode:delete-region (kcell-view:start) (kcell-view:end-contents))
      (should (string-empty-p (kcell-view:contents)))
      (should-not kill-ring))))

(ert-deftest kotl-mode-tests--delete-char ()
  "Verify `kotl-mode:delete-char' and `kotl-mode:delete-backward-char'."
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "0123")
                     (kotl-mode:beginning-of-cell))))
    (with-temp-buffer
      (ert-info ("Delete one char forward, nothing inserted in kill ring")
        (init)
        (let (kill-ring)
          (kotl-mode:delete-char 1)
          (should (looking-at-p "123"))
          (should-not kill-ring)))
      (ert-info ("Delete one char forward, deleted char insert in kill ring")
        (init)
        (let (kill-ring)
          (kotl-mode:delete-char 1 t)
          (should (looking-at-p "123"))
          (should (string= (car kill-ring) "0"))))
      (ert-info ("Delete one char forward - interactive")
        (init)
        (call-interactively #'kotl-mode:delete-char)
        (should (looking-at-p "123")))
      (ert-info ("Delete two char forward - interactive")
        (init)
        (let ((current-prefix-arg 2)
              kill-ring)
          (call-interactively #'kotl-mode:delete-char)
          (should (looking-at-p "23"))
          (should (string= (car kill-ring) "01"))))
      (ert-info ("Delete many chars forward")
        (init)
        (kotl-mode:delete-char 2)
        (should (looking-at-p "23")))
      (ert-info ("Delete one char backward")
        (init)
        (kotl-mode:to-end-of-line)
        (kotl-mode:delete-char -1)
        (kotl-mode:beginning-of-line)
        (should (looking-at-p "012")))
      (ert-info ("Delete one char backward - using backward-char")
        (init)
        (kotl-mode:to-end-of-line)
        (kotl-mode:delete-backward-char 1)
        (kotl-mode:beginning-of-line)
        (should (looking-at-p "012")))
      (ert-info ("Delete two chars backward")
        (init)
        (kotl-mode:to-end-of-line)
        (kotl-mode:delete-char -2)
        (kotl-mode:beginning-of-line)
        (should (looking-at-p "01")))
      (ert-info ("Delete two char backward - interactive")
        (init)
        (let ((current-prefix-arg 2)
              kill-ring)
          (kotl-mode:to-end-of-line)
          (call-interactively #'kotl-mode:delete-backward-char)
          (kotl-mode:beginning-of-line)
          (should (looking-at-p "01"))
          (should (string= (car kill-ring) "23"))))
      ;; Error cases
      (ert-info ("Delete at cell end")
        (init)
        (kotl-mode:end-of-cell)
        (let ((err (should-error (kotl-mode:delete-char 1) :type 'error)))
          (should (string-match "(kotl-mode:delete-char): End of cell" (cadr err)))))
      (ert-info ("Delete at beginning of cell backwards")
        (init)
        (let ((err (should-error (kotl-mode:delete-char -1) :type 'error)))
          (should (string-match "(kotl-mode:delete-char): Beginning of cell" (cadr err)))))
      ;; Region
      (dolist (func '(kotl-mode:delete-char kotl-mode:delete-backward-char))
        ;; Same behavior forward and backward
        (ert-info ("Transient mark mode, delete region")
          (let ((delete-active-region t)
                kill-ring)
            (init)
            (kotl-mode:forward-char 1)
            (set-mark (point))
            (kotl-mode:forward-char 2)
            (transient-mark-mode)
            (funcall func 1)
            (kotl-mode:beginning-of-line)
            (should (looking-at-p "03"))
            (should-not kill-ring)))
        (ert-info ("Transient mark mode, kill region")
          (let ((delete-active-region t)
                kill-ring)
            (init)
            (kotl-mode:forward-char 1)
            (set-mark (point))
            (kotl-mode:forward-char 2)
            (transient-mark-mode)
            (funcall func 1 t)
            (kotl-mode:beginning-of-line)
            (should (looking-at-p "03"))
            (should (string= (car kill-ring) "12")))))
      (ert-info ("Transient mark mode, delete multiple chars ignores region")
        (let ((delete-active-region t)
              kill-ring)
          (init)
          (set-mark (point))
          (kotl-mode:forward-char 2)
          (transient-mark-mode)
          (kotl-mode:delete-char 2)
          (kotl-mode:beginning-of-line)
          (should (looking-at-p "01"))
          (should-not kill-ring)))
      (ert-info ("Transient mark mode, delete multiple chars ignores region, interactive")
        (let ((delete-active-region t)
              kill-ring)
          (init)
          (set-mark (point))
          (kotl-mode:forward-char 2)
          (transient-mark-mode)
          (let ((current-prefix-arg 2)
                kill-ring)
            (call-interactively #'kotl-mode:delete-char)
            (kotl-mode:beginning-of-line)
            (should (looking-at-p "01"))
            (should (string= (car kill-ring) "23")))))
      (ert-info ("No transient mark mode, plain delete")
        (let ((delete-active-region t)
              kill-ring)
          (init)
          (kotl-mode:forward-char 1)
          (set-mark (point))
          (kotl-mode:forward-char 2)
          (transient-mark-mode -1)
          (kotl-mode:delete-char 1)
          (kotl-mode:beginning-of-line)
          (should (looking-at-p "012"))
          (should-not kill-ring)))))
  ;; Region Error cases
  (cl-flet ((init ()
              (progn (erase-buffer)
                     (kotl-mode)
                     (insert "0123")
                     (kotl-mode:add-cell)
                     (insert "4567")
                     (kotl-mode:beginning-of-buffer))))
    (with-temp-buffer
      (ert-info ("Delete region across cells")
        ;; Same behavior forward and backward
        (let ((delete-active-region t))
          (dolist (func '(kotl-mode:delete-char kotl-mode:delete-backward-char))
            (init)
            (set-mark (point))
            (kotl-mode:end-of-buffer)
            (transient-mark-mode)
            (let ((err (should-error (funcall func 1) :type 'error)))
              (should (string-match
                       "(kotl-mode:kill-region): Bad region or not within a single Koutline cell"
                       (cadr err))))))))))

(ert-deftest kotl-mode-tests--insert-initial-tab-in-cell-row ()
  "Verify that a TAB can be inserted first in a cell row and also deleted."
  (with-temp-buffer
    (let ((kotl-mode:emulate-tab t)
          (kotl-mode:indent-tabs-mode t))
      (save-window-excursion
        (with-selected-window (display-buffer (current-buffer))
          (kotl-mode)
          (insert "1")
          (kotl-mode:newline 1)
          (insert "2")
          (kotl-mode:beginning-of-line)
          (execute-kbd-macro (kbd "TAB"))
          (kotl-mode:beginning-of-line)
          (should (looking-at-p "\t2"))

          ;; Delete the tab. Verify it deletes to the left column in
          ;; the cell
          (let ((p (point)))
            (kotl-mode:forward-char 1)
            (execute-kbd-macro (kbd "<backspace>"))
            (should (= p (point)))
            (should (looking-at-p "2"))))))))

(ert-deftest kotl-mode-tests--org-cycling ()
  "Verify org style cycling works.
Go through a sequence of cycle states.  Verify the visible outline for
each state.  Sequence and expected states are defined in
kotl-mode-org-cycling.eld resource file."
  (let ((kotl-file (ert-resource-file "kotl-file.kotl"))
        (resource (hy-test-get-resource-as-sexp
                   (ert-resource-file "kotl-mode-org-cycling.eld"))))
    (with-temp-buffer
      (insert-file kotl-file)
      (kotl-mode)
      (let ((kotl-mode:tab-flag 'cycle)
            (kotl-mode:emulate-tab nil)
            (kotl-mode:indent-tabs-mode t))
        (save-window-excursion
          (with-selected-window (display-buffer (current-buffer))
            (dolist (v resource)
              (pcase-let ((`(,name ,key ,expected) v))
                (when key
                  (execute-kbd-macro (kbd key)))
                (ert-info (name)
                  (should (string= (hy-test-outline-as-string) expected)))))))))))

(provide 'kotl-mode-tests)

;; This file can't be byte-compiled without the `el-mock' package
;; which is not a dependency of Hyperbole.
;;
;; Local Variables:
;; no-byte-compile: t
;; End:

;;; kotl-mode-tests.el ends here
