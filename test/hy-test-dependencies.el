;;; hy-test-dependencies.el --- Hyperbole test dependencies      -*- lexical-binding: t; -*-

;; Author:       Mats Lidell <matsl@gnu.org>
;;
;; Orig-Date:    20-Feb-21 at 23:16:00
;; Last-Mod:     20-Dec-26 at 16:00:32 by Mats Lidell
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Copyright (C) 2021-2025  Free Software Foundation, Inc.
;; See the "HY-COPY" file for license information.
;;
;; This file is part of GNU Hyperbole.

;;; Commentary:
;;
;; Load prerequisites for running the tests.

;;; Code:

(require 'package)

(declare-function markdown-ts-mode "ext:markdown-ts-mode")

;; Force markdown-mode to be selected first to avoid markdown-ts-mode
;; for now. It requires Tree-sitter grammars to be installed which
;; conflicts with our current CI setup.
(when (fboundp #'markdown-ts-mode)
  (add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-mode)))

(require 'hload-path)
(require 'hyperbole)
(add-to-list 'load-path (expand-file-name "test" hyperb:dir))
(hyperbole-mode 1)
(when (equal (system-name) "norlinux")
  ;; Next load line resolves a cyclic dependency issue that breaks 11 tests
  ;; on rsw's linux system; please leave it here.
  (load "pcomplete"))

(defun hy-test-ensure-package-installed (pkg-symbol)
  (unless (package-installed-p pkg-symbol)
    (package-refresh-contents)
    (package-install pkg-symbol))
  (require pkg-symbol))

;; Install packages required for the ert tests.
(let ((package-pinned-packages '((markdown-mode . "nongnu")))
      (package-archives package-archives)
      (package-archive-contents nil))
  (add-to-list 'package-archives '("melpa-snapshots" . "https://snapshots.melpa.org/packages/") t)
  (package-initialize)
  (mapc (lambda (sym) (hy-test-ensure-package-installed sym))
        '(el-mock markdown-mode)))

(defvar hy-test-allow-package-install nil
  "Non-nil allows call to `package-install' during testing.
Use only with tests that verifies `package-install' fails.")

(defun hy-test-inhibit-package-install (&rest _)
  "Prevent package installation during testing.
Ensure package installation does not occur due to a side effect of a
test case."
  (unless hy-test-allow-package-install
    (error "Unexpected package installation during testing")))

(advice-add 'package-install :before
            #'hy-test-inhibit-package-install)

;; Log and fix any mixed version Org installation.
;; Ignore publishing-related errors that don't affect the tests.
(ignore-errors (hsys-org-log-and-fix-version))

(provide 'hy-test-dependencies)
;;; hy-test-dependencies.el ends here
