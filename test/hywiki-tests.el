;;; hywiki-tests.el --- one line summary                -*- lexical-binding: t; -*-
;;
;; Author:       Mats Lidell
;;
;; Orig-Date:    18-May-24 at 23:59:48
;; Last-Mod:     29-Nov-26 at 09:51:36 by Bob Weiner
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Copyright (C) 2024-2026  Free Software Foundation, Inc.
;; See the "HY-COPY" file for license information.
;;
;; This file is part of GNU Hyperbole.

;;; Commentary:
;;

;;; Code:

(require 'cl-lib) ;; for cl-incf
(require 'ert)
(require 'el-mock)
(require 'ert-x)
(require 'hy-test-helpers)
(require 'hywiki) ;; Requires 'hypb
(require 'hsys-org)
(require 'ox-publish)
(require 'seq) ;; for `seq-take-while' and `seq-uniq'

(defmacro hywiki-tests--referent-test (expected-referent &rest prepare)
  "Template macro for generating a non-page HyWikiWord referent.
EXPECTED-REFERENT is the result expected from `hywiki-get-referent'.
The template runs the PREPARE body, and that must add the HyWikiWord
named WikiReferent with a non-page referent type."
  (declare (indent 0) (debug t))
  `(let* ((hsys-consult-flag nil)
	  (local-vertico-mode (bound-and-true-p vertico-mode))
	  (hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t)))
	  (wiki-word-non-page "WikiReferent")
          (mode-require-final-newline nil))
     (unwind-protect
         (save-excursion
           (when local-vertico-mode
             (vertico-mode -1))
           (should (eq nil (hywiki-get-wikiword-list)))

           ,@prepare

           (should (equal ,expected-referent (hywiki-get-referent wiki-word-non-page))))
       (when local-vertico-mode
         (vertico-mode))
       (hy-delete-files-and-buffers (list (hywiki-cache-default-file)))
       (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory))))

(defconst hywiki-tests--edit-string-pairs
   [
    ("(Non#s n)<backward-delete-char 1>" "(Non#s n")
    ("\"WikiWord#section with spaces\"<backward-delete-char 1>" "\"{WikiWord#section} with spaces") ;; shrink highlight to "{WikiWord#section}
    ("Hi#a<insert-char ?b> cd" "{Hi#ab} cd")
    ("\"WikiWord#a b c<backward-delete-char 2>" "\"{WikiWord#a} b")
    ("Hi" "{Hi}")
    ("HyWikiW<kill-word 1>ord<yank 1> HyW<kill-word 1>ikiWord<yank 1>"
     "{HyWikiWord} {HyWikiWord}")
    ("HyWikiWord" "{HyWikiWord}")
    ("HyWiki<delete-region>Word" "{HyWikiWord}")
    ("HyWiki<insert \"Word\">" "{HyWikiWord}")
    ("HyWikiW<kill-word 1>ord<yank 1>" "{HyWikiWord}")
    ("Wiki<zap-to-char 1 ?n>#sectionWord" "{WikiWord}"
     "zap-to-WikiWord" "Delete section chars to form  a WikiWord") ;; highlight
    ("Wiki#sec<tion>Word" "{Wiki#sec}<tion>Word")
    ("<HyWikiWord>" "<{HyWikiWord}>")
    ("<delete-char 1>\"WikiWord#section with spaces\"" "{WikiWord#section} with spaces\"") ;; shrink highlight to {WikiWord#section}
    ("\"WikiWord#section\"<backward-delete-char 1>" "\"{WikiWord#section}") ;; no highlight change
    ("FAI AI" "{FAI} {AI}")
    ("WikiWord#a b c<backward-delete-char 1>" "{WikiWord#a} b ")
    ("HiHo#s " "{HiHo#s} ")
    ("HiHo#s<insert-char ? >" "{HiHo#s} ")
    ("<kill-word 1>WikiWord unhighlighted" " unhighlighted") ;; dehighlight
    ;; WikiWord below does not highlight since could be an Info node
    ;; ibut, like "(hyperbole)WikiWord", that we don't want to trigger
    ;; as a wiki word.
    ("(MyWikiWord)WikiWord" "({MyWikiWord})WikiWord")
    ]
   "Vector of (pre-test-cmd-str post-test-str-result [test-name] [doc]) elements.
Last two elements are optional.
`pre-test-cmd-str' contains <action-buttons> that execute commands that edit
the string to produce the result string.  `post-test-str-result' contains
brace-delimited HyWikiWord references, e.g. \"{MyWikiWord#section} is in
braces\", so can verify HyWikiWord references are properly highlighted.")

(ert-deftest hywiki-tests--edit ()
  "Run a series of string pair tests given by `hywiki-tests--edit-string-pairs'."
  (let ((test-num 0)
        (test-time 0.0)
        test-values
	before
	after
	name
	doc
	markedup-before
	markedup-after
	start
	end
        failed-tests
	hywiki-ref-positions)
    (hywiki-tests--preserve-hywiki-mode
      (unwind-protect
	  (progn
	    (org-mode)
	    (mapc (lambda (before-after)
	            (condition-case err
                        (cl-incf test-time
                                 (hy-test-helpers:with-time (format "hywiki-tests--edit #%d" test-num)
		                   (cl-incf test-num)
		                   (setq before (nth 0 before-after)
		                         after  (nth 1 before-after)
		                         name   (nth 2 before-after)
		                         doc    (nth 3 before-after))
                                   (message (format "hywiki-tests--edit #%d: At pos %d, action \"%s\", result \"%s\", name \"%s\", doc \"%s\""
                                                    test-num (point) before after name doc))
		                   ;; Ensure all brace delimited HyWikiWords expected in
                                   ;; `after' string have their pages created so their
                                   ;; references will be highlighted.
		                   (mapc #'hywiki-add-page
		                         (delq nil
				               (mapcar #'hywiki-get-singular-wikiword
					               (seq-remove #'string-empty-p
						                   (mapcar #'string-trim
							                   (hywiki-tests--get-brace-strings after))))))
		                   (unwind-protect
			               (progn
		                         (pop-to-buffer (current-buffer))
		                         (erase-buffer)
		                         (hywiki-tests--insert-by-char before)
		                         (hywiki-tests--interpolate-buffer)
		                         ;; Markup before string in temp buffer
		                         ;; Surround any HyWikiWord refs with braces to match after string.
		                         (setq hywiki-ref-positions (hywiki-get-reference-positions))
		                         (dolist (start-end hywiki-ref-positions)
			                   (setq start (car start-end)
			                         end (cdr start-end))
			                   (goto-char end)
			                   (hywiki-tests--insert "}")
			                   (goto-char start)
			                   (hywiki-tests--insert "{"))
		                         ;; Store the buffer string for comparison
		                         (setq markedup-before (buffer-string))
		                         ;; Markup after string
		                         (erase-buffer)
		                         (hywiki-tests--insert after)
		                         (hywiki-tests--interpolate-buffer)
		                         (setq markedup-after (buffer-string))
		                         ;; Compare markedup-before to markedup-after
		                         (if (or name doc)
			                     (should (equal (list :test-num test-num
						                  :markedup (format "%S" markedup-before)
						                  :test-name name :doc doc
						                  :before before :after after)
					                    (list :test-num test-num
						                  :markedup (format "%S" markedup-after)
						                  :test-name name :doc doc
						                  :before before :after after)))
			                   (should (equal (list :test-num test-num
					                        :markedup (format "%S" markedup-before)
					                        :before before :after after)
					                  (list :test-num test-num
					                        :markedup (format "%S" markedup-after)
					                        :before before :after after)))))
		                     (goto-char (point-min)))))
	              (error (progn (setq test-values (list :markedup markedup-before
					                    :test-num test-num
					                    :before before
                                                            :after after))
                                    (message "%s ---- %S" err test-values)
                                    (push (nconc test-values (list :error err)) failed-tests)))))
                  hywiki-tests--edit-string-pairs))
        (let ((files '("AI.org" "FAI.org" "Hi.org" "HiHo.org" "HyWiki.org" "HyWikiW.org" "HyWikiWord.org" "MyWikiWord.org" "Non.org" "Wiki.org")))
          ;; Remove buffers for files. We remove empty HyWiki buffers so
          ;; this will remove the file if it is empty.
          (dolist (f files)
            (let ((buf (get-file-buffer f)))
              (when buf
                (kill-buffer buf))))
          ;; Go over and remove the files that still exists
          (dolist (f files)
            (delete-file f)))))
    (message "(hywiki-tests--edit): took %.2f seconds" test-time)
    (should-not failed-tests)))

;; Use this to feed different `string-pairs' to `hywiki-tests--edit' since
;; it can't take parameters.
(defun hywiki-tests--edit-string-pairs (&optional string-pairs)
  "Run a series of string pair tests given by `hywiki-tests--edit-string-pairs'.
Optionally instead, run tests from STRING-PAIRS, which must be a vector of:
\(pre-test-cmd-str post-test-str-result [test-name] [doc]) elements.
Last two elements are optional."
  (let ((hywiki-tests--edit-string-pairs (or string-pairs
                                             hywiki-tests--edit-string-pairs)))
    (ert-run-tests-interactively 'hywiki-tests--edit)))



(defun hywiki-tests--get-brace-strings (s)
  "Return the substrings in S delimited by curly braces {…}, excluding braces.
Assume no nesting of braces, nor any quoting of braces."
  (let ((pos 0)
        (result '()))
    (while (string-match "{\\([^}]*\\)}" s pos)
      (push (match-string 1 s) result)
      (setq pos (match-end 0)))
    (nreverse result)))

(defun hywiki-tests--insert (&rest args)
  (apply #'hywiki-tests--command-execute #'insert args))

(defun hywiki-tests--insert-by-char (str)
  "Interactively insert the characters from STR."
  (interactive "sInsert string: ")
  ;; Remove any possible stray commands before running insert char tests.
  ;; For example, {C-SPC} runs `set-mark-command', activating a region
  ;; that can alter command flow.
  (setq unread-command-events nil)
  (mapc (lambda (c)
	  (setq unread-command-events (nconc unread-command-events
					     (listify-key-sequence
					      (char-to-string c)))))
	str)
  (hywiki-tests--execute-commands))

(defun hywiki-tests--only-file-in-dir-p (file)
  "Check if FILE is single in its directory."
  (let* ((dir (file-name-directory file))
         (files (seq-remove (lambda (f) (member f '("." "..")))
                            (directory-files dir))))
    (and (= (length files) 1)
         (string= (car files) (file-name-nondirectory file)))))

(defun hywiki-tests--delete-hywiki-cache (dir)
  "Delete the hywiki cache if it is the only file in DIR."
  (let ((hywiki-cache (expand-file-name hywiki-cache-default-file dir)))
    (when (and hywiki-cache
	       (file-readable-p hywiki-cache)
	       (file-writable-p hywiki-cache)
               (hywiki-tests--only-file-in-dir-p hywiki-cache))
      (delete-file hywiki-cache))))

(defun hywiki-tests--delete-hywiki-dir-and-buffer (dir)
  "Remove DIR and optional `hywiki-cache' file."
  (hywiki-tests--delete-hywiki-cache dir)
  (hy-delete-dir-and-buffer dir))

(defun hywiki-tests--execute-commands ()
  "Process all events from `unread-command-events'."
  (interactive)
  (while unread-command-events
    (let ((event (pop unread-command-events))
	  (noninteractive nil))
      ;; Execute this event as if typed
      (setq this-command (key-binding (vector event) t)
	    last-command-event event)
      ;; (message "Event = %s; last-command-event = %s; cmd = %s"
      ;;          event last-command-event this-command)
      (when this-command
	(run-hooks 'pre-command-hook)
	(command-execute this-command)
	;; NOTE: `self-insert-command' runs `post-self-insert-hook' itself.
	;; Don't duplicatively run it here again.
	(run-hooks 'post-command-hook)))))

(defun hywiki-tests--interpolate-buffer ()
  "Replace action buttons and Hyperbole variable markup in buffer."
  (let ((str (buffer-string)))
    ;; Replace env and lisp variable references
    (hpath:substitute-value str)
    ;; Replace action buttons with resulting values
    (goto-char (point-min))
    (when (hbut:at-p)
      (condition-case err
	  ;; Force HyWikiWord highlighting at point
	  (hywiki-tests--command-execute 'hbut:act 'hbut:current)
	(error (message "(hywiki-tests--interpolate-buffer) Error: %s"
			err))))
    (while (and (search-forward "<" nil t)
		(/= (preceding-char) ?\\))
      (when (and (hargs:delimited-p "<" ">")
		 ;; This creates the 'hbut:current in-memory ibut
		 (ibut:at-type-p 'action))
	;; Force HyWikiWord highlighting at point
	(condition-case err
	    ;; Force HyWikiWord highlighting at point
	    (hywiki-tests--command-execute 'hbut:act 'hbut:current)
	  (error (message "(hywiki-tests--interpolate-buffer) Error: %s"
			  err)))))))

(defun hywiki-tests--command-execute (sexp &rest rest)
  "Apply SEXP to REST of arguments as a HyWiki command and return the result.
Run pre, post-self-insert (when appropriate)  and post command hooks
around the call.  This is for simulating the command loop."
  (let ((buf (current-buffer))
	(cmd (cond ((symbolp sexp)
		    sexp)
		   ((listp sexp)
		    (when (symbolp (car sexp))
		      (car sexp))))))
    (setq last-command this-command
	  this-command cmd)
    (run-hooks 'pre-command-hook)
    (unwind-protect
	(command-execute
	 (lambda () (interactive)
	   (if rest
	       (apply sexp rest)
	     (eval sexp t))))
      ;; Ensure point remains in the same buffer before and after SEXP
      ;; evaluation.  This prevents false switching to the *ert* test
      ;; buffer when debugging.
      (set-buffer buf)
      ;; NOTE: `self-insert-command' runs `post-self-insert-hook' itself.
      ;; Don't duplicatively run it here again.
      (run-hooks 'post-command-hook))))

(defun hywiki-tests--kill-empty-wiki-buffer (wikifile)
  "Delete empty WIKIFILE by deleting its buffer.
Verify that the file is deleted.  If it is still there raise a test error
and remove it."
  (should (file-exists-p wikifile))
  (let ((buf (get-file-buffer wikifile)))
    (kill-buffer buf))
  (unwind-protect
      (should-not (file-exists-p wikifile))
    (when (file-exists-p wikifile)
      (delete-file wikifile))))

(defmacro hywiki-tests--preserve-hywiki-mode (&rest body)
  "Restore hywiki-mode after running BODY."
  (declare (indent 0) (debug t))
  `(let ((prior-hywiki-mode hywiki-mode)
         (prior-hywiki-directory hywiki-directory)
         (hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t)))
         wiki-page)
     (save-window-excursion
       (with-temp-buffer
         (let ((default-directory hywiki-directory))
           (unwind-protect
               (progn
                 (set-window-buffer (selected-window) (current-buffer))

                 ;; `hywiki-mode' must be enabled within the current buffer or
                 ;; the setting of `wiki-page' below will fail
                 (hywiki-mode :all)

                 ;; Since we newly created the `hywiki-directory', it is
                 ;; empty and we don't need to do a (redisplay t) or
                 ;; (sleep-for 0.01) here.

                 ;; `wiki-page' wil be set to the page's absolute filename
                 ;; after `hywiki-mode' is enabled.
                 (setq wiki-page (cdr (hywiki-add-page "WikiWord" nil t)))
                 ,@body)
             (hy-delete-files-and-buffers (list wiki-page hywiki-cache-default-file))
             (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory)
             (unless (eq hywiki-mode prior-hywiki-mode)
               (setq hywiki-directory prior-hywiki-directory)
               (hywiki-mode prior-hywiki-mode))))))))

(ert-deftest hywiki-tests--verify-preserve-hywiki-mode ()
  "Verify `hywiki-tests--preserve-hywiki-mode' restores `hywiki-mode'."
  (let ((mode hywiki-mode))
    (unwind-protect
        (progn (hywiki-mode :pages)
               (should (eq hywiki-mode :pages))
               (hywiki-mode nil)
               (should-not hywiki-mode)
               (hywiki-tests--preserve-hywiki-mode
                 (hywiki-mode :all)
                 (should (eq hywiki-mode :all))
                 (hywiki-mode nil)
                 (should-not hywiki-mode)))
      (should (eq hywiki-mode mode)))))

(ert-deftest hywiki-tests--hywiki-create-page--adds-file-in-wiki-folder ()
  "Verify add page creates file in wiki folder and sets hash table."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (should (string= wiki-page (cdr (hywiki-add-page "WikiWord"))))
      ;; Verify hash table is updated
      (with-mock
        (not-called hywiki-create-page)
        (should (string= wiki-page (cdr (hywiki-get-referent "WikiWord" t))))))))

(ert-deftest hywiki-tests--hywiki-create-page--adds-no-wiki-word-fails ()
  "Verify add page requires a WikiWord."
  ;; Should not leave erroneously created file after test but leaving
  ;; added error cleanup till later if it is even needed!? No file
  ;; should be created so only happens on error!? (If this is
  ;; considered an error case that is.)
  (hywiki-tests--preserve-hywiki-mode
    (should-not (hywiki-add-page "notawikiword"))))

(ert-deftest hywiki-tests--action-key-on-hywikiword-displays-page ()
  "Verify `action-key' on a prefixed WikiWord, outside of hywiki-directory, creates a new page."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t)
          (wikifile "WikiPage.org"))
      (unwind-protect
          (progn
            (hywiki-tests--insert "[[hy:WikiPage]]")
            (goto-char 4)
            (action-key)
	    (should (equal (cons 'page wikifile) (hywiki-get-referent "WikiPage"))))
        (sit-for 0.01)
        (hywiki-tests--kill-empty-wiki-buffer
         (expand-file-name wikifile hywiki-directory))))))

(ert-deftest hywiki-tests--assist-key-on-hywikiword-displays-help ()
  "Verify `assist-key' on a prefixed WikiWord, outside of hywiki-directory, displays help for the WikiWord link."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (hywiki-tests--insert "[[hy:WikiWord]]")
      (goto-char 6)
      (should (string= "WikiWord" (hywiki-word-at)))
      (delete-other-windows)
      (assist-key)
      (should (get-window-with-predicate
	       (lambda (win) (string-prefix-p "*Help: Hyperbole "
					      (buffer-name
					       (window-buffer win)))))))))

(ert-deftest hywiki-tests--action-key-on-wikiword-displays-page ()
  "Verify `action-key' on a WikiWord, outside of hywiki-directory, creates a new page."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((hsys-org-enable-smart-keys t)
           (hywiki-page-file (expand-file-name "WikiPage.org" hywiki-directory)))
      (unwind-protect
          (dolist (v '(nil t)) ;; Verify the file exists the second time
            (if v
                (should (file-exists-p hywiki-page-file))
              (should-not (file-exists-p hywiki-page-file)))
            (with-temp-buffer
              (hywiki-tests--insert "WikiPage\n")
              (goto-char 4)
              (action-key)
              (should (string= hywiki-page-file (buffer-file-name)))
              (should (equal (cons 'page (file-name-nondirectory hywiki-page-file))
                             (hywiki-get-referent "WikiPage")))
              (if v
                  (should (looking-at-p "WikiPage page"))
                (hywiki-tests--insert "WikiPage page")
                (goto-char (point-min)))))
        (hy-delete-file-and-buffer hywiki-page-file)))))

(ert-deftest hywiki-tests--action-key-on-wikiword-and-section-displays-page ()
  "Verify `action-key' on a WikiWord with section moves to the section."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((hsys-org-enable-smart-keys t)
           (sections '("* Header" "** SubHeader" "*** SubSubHeader")))
      (find-file wiki-page)
      (dolist (v sections)
        (hywiki-tests--insert (format "%s\nbody\n" v)))
      (hypb:save-buffer-silently)
      (hywiki-mode :all)
      (dolist (v sections)
        (with-temp-buffer
          (hywiki-tests--insert "WikiWord#" (cadr (split-string v " ")))
          (goto-char 4)
          (action-key)
          (should (string= wiki-page (buffer-file-name)))
	  (should (looking-at-p (regexp-quote v))))))))

(ert-deftest hywiki-tests--action-key-on-wikiword-and-line-column-displays-page ()
  "Verify `action-key' on a WikiWord with line and column specifications goes to expected point."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (find-file wiki-page)
      (hywiki-tests--insert "\
line 1
line 2
")
      (hypb:save-buffer-silently)
      (dolist (l '(1 2))
        (dolist (c '("" ":C0" ":C5"))
          (with-temp-buffer
            (hywiki-tests--insert (format "WikiWord:L%s%s" l c))
            (goto-char 4)
            (action-key)
            (should (string= wiki-page (buffer-file-name)))
            (if (string= c ":C5")
	        (should (looking-at-p (format "%s$" l)))
	      (should (looking-at-p (format "line %s$" l))))))))))

(ert-deftest hywiki-tests--not-a-wikiword-unless-in-hywiki-mode ()
  "Verify WikiWord is not a WikiWord unless in `hywiki-mode'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-mode nil)
    (hywiki-tests--insert "WikiWord")
    (goto-char 4)
    (should-not (hywiki-word-at))
    (hywiki-mode :all)
    (should (string= "WikiWord" (hywiki-word-at)))))

(ert-deftest hywiki-tests--a-wikiword-in-hywiki-directory ()
  "Verify WikiWord is identified if in `hywiki-directory'."
  (hywiki-tests--preserve-hywiki-mode
    (with-current-buffer (find-file-noselect wiki-page)
      (hywiki-mode :pages)
      (hywiki-tests--insert "PotentialWikiWord")
      (newline nil t)
      (goto-char 4)
      (should (hywiki-word-at)))))

(ert-deftest hywiki-tests--wikiword-identified-with-delimiters ()
  "Verify WikiWord is identified when surrounded by delimiters."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hywiki-org-link-type-required nil))
      (org-mode)
      ;; Matches a WikiWord
      (dolist (v '("WikiWord" "[WikiWord]" "[[WikiWord]]" "{WikiWord}" "(WikiWord)"
                   "<WikiWord>" "<<WikiWord>>" "{[[WikiWord]]}" "([[WikiWord]])"
                   "[WikiWord AnotherWord WikiWord WikiWord]"
                   ))
        (erase-buffer)
        (hywiki-tests--insert v)
	(newline nil t)
        (goto-char 6)
        (if (string= "WikiWord" (hywiki-word-at))
	    (should t)
	  (should-not v)))

      ;; Does not match as a WikiWord
      (dolist (v '("WikiWord#"))
        (erase-buffer)
        (hywiki-tests--insert v)
	(newline nil t)
        (goto-char 6)
	(if (string= "WikiWord" (hywiki-word-at))
	    (should-not v)
	  (should t)))

      ;; Identifies as org link (Note: Not checked if target
      ;; exists.) AND matches WikiWord
      (dolist (v '("[[hy:WikiWord]]" "[[hy:WikiWord\\]]]"))
        (erase-buffer)
        (hywiki-tests--insert v)
	(newline nil t)
        (goto-char 6)
        (font-lock-ensure)
        (should (hsys-org-face-at-p 'org-link))
	(if (string= "WikiWord" (hywiki-word-at))
	    (should t)
	  (should-not v)))

      ;; Identifies as org link (Note: Not checked if target
      ;; exists.) AND DOES NOT match WikiWord
      (dolist (v '("[[WikiWord AnotherWord]]"))
        (erase-buffer)
        (hywiki-tests--insert v)
	(newline nil t)
        (goto-char 6)
        (font-lock-ensure)
        (should (hsys-org-face-at-p 'org-link))
        (if (string= "WikiWord" (hywiki-word-at))
	    (should v)
	  (should-not v))))))

(ert-deftest hywiki-tests--at-wikiword-finds-word-and-section ()
  "Verify `hywiki-word-at' finds WikiWord and section if available."
  (hywiki-tests--preserve-hywiki-mode
    (let ((words '("WikiWord" "WikiWord:L1" "WikiWord:L1:C2"
                   "WikiWord#section" "WikiWord#section:L1" "WikiWord#section:L1:C2"
                   "WikiWord#section-subsection" "WikiWord#section-subsection:L1" "WikiWord#section-subsection:L1:C2"
                   ("(WikiWord#section with spaces)" . "WikiWord#section with spaces")
                   ("(WikiWord#section)" . "WikiWord#section"))))
      (dolist (w words)
        (let ((in (if (stringp w) w (car w)))
              (expect (if (stringp w) w (cdr w))))
          (erase-buffer)
          (hywiki-tests--insert in)
          (goto-char 4)
          (should (string= expect (hywiki-word-at))))))))

(ert-deftest hywiki-tests--sections-with-dash-space ()
  "Verify `hywiki-word-at' finds sections with dash and space."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--insert "WikiWord#section rest is ignored")
    (goto-char 4)
    (should (string= "WikiWord#section" (hywiki-word-at)))
    (erase-buffer)
    (hywiki-tests--insert "WikiWord#section-with-dash")
    (goto-char 4)
    (should (string= "WikiWord#section-with-dash" (hywiki-word-at)))
    (erase-buffer)
    (hywiki-tests--insert "WikiWord#section-with#hash")
    (goto-char 4)
    (should-not (hywiki-word-at))
    (erase-buffer)
    (hywiki-tests--insert "WikiWord#\"section-within-quotes\"")
    (goto-char 4)
    (should-not (hywiki-word-at))))

(ert-deftest hywiki-tests--sections-with-space-and-delimited-string ()
  "Verify `hywiki-word-at' with space and delimited string.
Only allow spaces in #section if the delimited string is a single
HyWikiWord reference."
  (hywiki-tests--preserve-hywiki-mode
    ;; Delimited string allow space
    (hywiki-tests--insert "\"WikiWord#section rest\"")
    (goto-char 4)
    (should (string= "WikiWord#section rest" (hywiki-word-at)))

    ;; Not a single WikiWord reference so no space
    (erase-buffer)
    (hywiki-tests--insert "\"WikiPage WikiWord#section rest\"")
    (goto-char 4)
    (should (string= "WikiPage" (hywiki-word-at)))
    (goto-char 20)
    (should (string= "WikiWord#section" (hywiki-word-at)))

    ;; Single WikiWord reference (WikiPage is part of section)
    (erase-buffer)
    (hywiki-tests--insert "\"WikiWord#section rest WikiPage\"")
    (goto-char 4)
    (should (string= "WikiWord#section rest WikiPage" (hywiki-word-at)))))

(ert-deftest hywiki-tests--word-is-p ()
  "Verify `hywiki-word-is-p' identifies WikiWords."
  (should (hywiki-word-is-p "WikiWord"))
  (should (hywiki-word-is-p "WikiWord#section"))
  (should-not (hywiki-word-is-p "hy:WikiWord"))
  (should-not (hywiki-word-is-p "wikiWord")))

(ert-deftest hywiki-tests--maybe-at-wikiword-beginning ()
  "Verify `hywiki-maybe-at-wikiword-beginning' identifies if maybe at beginning of WikiWord."
  (with-temp-buffer
    (hywiki-tests--insert "WikiWord")
    (goto-char 1)
    (should (hywiki-maybe-at-wikiword-beginning))
    (goto-char 2)
    (should-not (hywiki-maybe-at-wikiword-beginning)))
  (dolist (acceptable-char '("(" "{" "<" "\"" "'" "`" "\t" "\n" "\r" "\f" " "))
    (with-temp-buffer
      (hywiki-tests--insert (format "%sWikiWord" acceptable-char))
      (goto-char 2)
      (should (hywiki-maybe-at-wikiword-beginning)))))

(ert-deftest hywiki-tests--in-page-p ()
  "Verify `hywiki-in-page-p' identifies a page in and outside of the wiki directory."
  (hywiki-tests--preserve-hywiki-mode
    (let ((no-wiki-page (make-temp-file "hypb")))
      (unwind-protect
          (progn
            (with-current-buffer (find-file-noselect no-wiki-page)
              (should-not (hywiki-in-page-p)))
            (with-current-buffer (find-file-noselect wiki-page)
              (should (hywiki-in-page-p))))
        (hy-delete-files-and-buffers (list no-wiki-page))))))

(ert-deftest hywiki-tests--active-in-current-buffer-p ()
  "Verify `hywiki-active-in-current-buffer-p'."
  (let ((hywiki-mode nil))
    (should-not (hywiki-active-in-current-buffer-p)))
  (let ((hywiki-mode :pages))
    (with-mock
      (mock (hywiki-in-page-p) => 'in-page-p)
      (should (eq 'in-page-p (hywiki-active-in-current-buffer-p)))))
  (let ((hywiki-mode :all))
    (with-mock
      (mock (hywiki-potential-buffer-p) => 'potential-buffer-p)
      (should (eq 'potential-buffer-p (hywiki-active-in-current-buffer-p))))))

(ert-deftest hywiki-tests--directory-get-mod-time ()
  "Verify `hywiki-directory-get-mod-time'."
  (mocklet ((file-readable-p => nil))
    (should (zerop (hywiki-directory-get-mod-time))))
  (mocklet (((hywiki-get-page-files) => '(fake-file))
            (file-readable-p => t)
            (file-attributes => '(t 0 0 0 nil (100 100 100 100) nil 0 "drwxr-xr-x" t 0 0)))
    (should (= 6553700 (hywiki-directory-get-mod-time)))))

(ert-deftest hywiki-tests--directory-modified-p ()
  "Verify `hywiki-directory-modified-p'.
Both mod-time and checksum must be changed for a test to return true."
  (let ((hywiki--directory-mod-time nil))
    (should (hywiki-directory-modified-p)))
  (let ((hywiki--directory-mod-time 6553700)
	(hywiki--directory-checksum "3"))

    ;; Verify not modified checksum and mod-time.
    (mocklet ((hywiki-directory-get-mod-time => 6553700)
	      (hywiki-directory-get-checksum => "3"))
      (should-not (hywiki-directory-modified-p)))

    ;; Verify modified checksum.
    (mocklet ((hywiki-directory-get-mod-time => 6553700)
	      (hywiki-directory-get-checksum => "4"))
      (should (hywiki-directory-modified-p)))

    ;; Verify modified mod-time.
    (mocklet ((hywiki-directory-get-mod-time => 6554000)
	      (hywiki-directory-get-checksum => "3"))
      (should (hywiki-directory-modified-p)))

    ;; Verify both mod-time and checksum modified.
    (mocklet ((hywiki-directory-get-mod-time => 6554000)
	      (hywiki-directory-get-checksum => "4"))
      (should (hywiki-directory-modified-p))))

  ;; Verify against old-style mod-time format
  (let ((hywiki--directory-mod-time '(100 100 100 100))
	(hywiki--directory-checksum "3"))

    ;; Verify not modified checksum and mod-time.
    (mocklet ((hywiki-directory-get-mod-time => 6553700)
	      (hywiki-directory-get-checksum => "3"))
      (should-not (hywiki-directory-modified-p)))))

(ert-deftest hywiki-tests--get-page-list ()
  "Verify `hywiki-get-wikiword-list' returns one WikiWord."
  (hywiki-tests--preserve-hywiki-mode
    (should (equal '("WikiWord") (hywiki-get-wikiword-list)))
    (should (equal wiki-page (cdr (hywiki-add-page "WikiWord"))))
    (should (equal '("WikiWord") (hywiki-get-wikiword-list)))))

(ert-deftest hywiki-tests--get-page-list-after-add-and-delete ()
  "Verify `hywiki-get-wikiword-list' is updated when a page is added and removed."
  (hywiki-tests--preserve-hywiki-mode
    (let ((wiki-page2 (cdr (hywiki-add-page "WikiPage"))))
      (unwind-protect
          (should (set:equal '("WikiWord" "WikiPage")
			     (hywiki-get-wikiword-list)))
	;; This delay is necessary or the test can fail sporadically
	(sit-for 0.01)
        (hy-delete-file-and-buffer wiki-page2))
      (should (set:equal '("WikiWord") (hywiki-get-wikiword-list))))))

(ert-deftest hywiki-tests--get-page-list-multiple-words ()
  "Verify `hywiki-get-wikiword-list' returns multiple WikiWords."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((basename "WikiWord")
           (wiki-page-list nil))
      (unwind-protect
          (progn
            (dolist (char '("A" "B" "C" "D" "E" "F" "G" "H" "I" "J"))
              (push (cdr (hywiki-add-page (format "%s%s" basename char)))
		    wiki-page-list))
            (should (= 10 (length wiki-page-list)))
            ;; Rest of test contains WikiWord created by preserve macro
            (should (= 11 (length (hywiki-get-wikiword-list))))
            (should (= 11 (length (seq-uniq (hywiki-get-wikiword-list))))))
        (hy-delete-files-and-buffers wiki-page-list)))))

(ert-deftest hywiki-tests--get-page-list-when-new-wiki-directory ()
  "Verify `hywiki-get-wikiword-list' is empty for new `hywiki-directory'."
  (hywiki-tests--preserve-hywiki-mode
    (should (= 1 (length (hywiki-get-wikiword-list))))
    (let ((hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t))))
      (unwind-protect
          (should (zerop (length (hywiki-get-wikiword-list))))
        (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory)))))

(ert-deftest hywiki-tests--get-page-list-for-new-wiki-directory-after-added-referent ()
  "Verify `hywiki-get-wikiword-list' is empty for new `hywiki-directory'."
  (defvar hywiki-add-referent-hook)
  (hywiki-tests--preserve-hywiki-mode
    (let ((referent '(path-link . "/tmp/a.org"))
          (hywiki-add-referent-hook 'test-func))
      (mocklet (((test-func) => t))
        (should (equal referent (hywiki-add-referent "WikiWord" referent))))
      (should (= 1 (length (hywiki-get-wikiword-list))))
      (let ((hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t))))
        (unwind-protect
            (should (zerop (length (hywiki-get-wikiword-list))))
          (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory))))))

(ert-deftest hywiki-tests--face-property-for-wikiword-with-wikipage ()
  "Verify WikiWord for a wiki page gets face property hywiki-word-face."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((hsys-org-enable-smart-keys t)
	   str)
      (hywiki-tests--insert (setq str "WikiWor"))
      (hywiki-tests--command-execute #'self-insert-command 1 ?d)
      (goto-char 4)
      (ert-info ((format "str = \"%s\"" str))
	(should (hywiki-word-face-at-p)))

      (erase-buffer)
      (hywiki-tests--insert (setq str "WikiWord"))
      (hywiki-tests--command-execute #'newline 1 'interactive)
      (goto-char 4)
      (ert-info ((format "str = \"%s\"" str))
	(should (hywiki-word-face-at-p))))))

(ert-deftest hywiki-tests--no-face-property-for-no-wikipage ()
  "Verify WikiWord for no wiki page does not get face property hywiki-word-face."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-mode nil)
    (hywiki-tests--insert "WikiWor")
    (hywiki-tests--command-execute #'self-insert-command 1 ?d)
    (goto-char 4)
    (should-not (hywiki-word-face-at-p))))

(ert-deftest hywiki-tests--verify-face-property-when-editing-wikiword ()
  "Verify face property changes when WikiWord is edited."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--insert "Wikiord ")
    (goto-char 5)
    (should (looking-at-p "ord "))
    (should-not (hywiki-word-face-at-p))

    (hywiki-tests--command-execute #'self-insert-command 1 ?W)
    (goto-char 5)
    (should (looking-at-p "Word "))
    (should (hywiki-word-face-at-p))

    (hywiki-tests--command-execute #'delete-char 1)
    (should (looking-at-p "ord "))
    (should-not (hywiki-word-face-at-p))))

(ert-deftest hywiki-tests--verify-face-property-when-editing-wikiword-first-char ()
  "Verify face property changes when WikiWord is edited in the first char position."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--insert "WikiWord")
    (hywiki-tests--command-execute #'self-insert-command 1 ? )
    (goto-char 1)
    (should (looking-at-p "WikiWord"))
    (should (hywiki-word-face-at-p))

    (hywiki-tests--command-execute #'delete-char 1)
    (should (looking-at-p "ikiWord"))
    (should-not (hywiki-word-face-at-p))

    (hywiki-tests--command-execute #'self-insert-command 1 ?W)
    (goto-char 1)
    (should (looking-at-p "WikiWord"))
    (should (hywiki-word-face-at-p))))

(ert-deftest hywiki-tests--references-to-org-link ()
  "Verify `hywiki-references-to-org-links' converts WikiWords to org links."
  (hywiki-tests--preserve-hywiki-mode
    (let ((default-directory hywiki-directory))
      (hywiki-tests--insert "WikiWord#section:L2:C4")
      (hywiki-tests--command-execute #'self-insert-command 1 ? )
      (goto-char 4)
      (hywiki-references-to-org-links)
      (should (string= "[[hy:WikiWord#section:L2:C4]] "
                       (buffer-substring-no-properties (point-min) (point-max))))

      (erase-buffer)
      (hywiki-tests--insert "WikiWor")
      (hywiki-tests--command-execute #'self-insert-command 1 ?d)
      (goto-char 4)
      (hywiki-references-to-org-links)
      (should (string= "[[hy:WikiWord]]"
                       (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest hywiki-tests--at-tags-p ()
  "Verify `hywiki-at-tags-p'."
  (mocklet ((hsys-org-at-tags-p => nil))
    (should-not (hywiki-at-tags-p)))
  (mocklet ((hsys-org-at-tags-p not-called)
            (hywiki-in-page-p => nil))
    (should-not (hywiki-at-tags-p t)))
  (mocklet ((hsys-org-at-tags-p => t)
            (hywiki-in-page-p => t))
    (should (hywiki-at-tags-p)))
  (mocklet ((hsys-org-at-tags-p => t)
            (hywiki-in-page-p => nil))
    (mocklet ((buffer-name => "*HyWiki Tags*"))
      (should (hywiki-at-tags-p)))
    (mocklet ((buffer-name => "*Other Tags*"))
      (should-not (hywiki-at-tags-p)))))

(ert-deftest hywiki-tests--org-set-publish-project ()
  "Verify `hywiki-org-set-publish-project' sets publish vars with hywiki."
  (let (hywiki-org-publish-project-alist
        org-publish-project-alist)
    (should (hywiki-org-set-publish-project))
    (should (assoc "hywiki" org-publish-project-alist))
    (should (string= "hywiki" (car hywiki-org-publish-project-alist)))))

(ert-deftest hywiki-tests--org-get-publish-project ()
  "Verify `hywiki-org-get-publish-project' gets project or creates one if not found."
  ;; Gets project that exists
  (let ((org-publish-project-alist '(("hywiki"))) ; hywiki exists
        (hywiki-org-publish-project-alist 'var-has-a-value))
    (should (equal '("hywiki") (hywiki-org-get-publish-project))))
  ;; Created project if not exists
  (let (org-publish-project-alist)      ; hywiki does not exist
    (mocklet (((hywiki-org-set-publish-project) => '("project")))
      (should (equal '("project") (hywiki-org-get-publish-project))))))

(ert-deftest hywiki-tests--reference-to-referent ()
  "Verify `hywiki-reference-to-referent' resolves a reference to a referent."
  (should-not (hywiki-reference-to-referent 88)) ; Number
  (should-not (hywiki-reference-to-referent '("string"))) ; List
  (hywiki-tests--preserve-hywiki-mode
    (should-not (hywiki-reference-to-referent "NoWikiWord"))
    (should (when wiki-page (string= wiki-page (hywiki-reference-to-referent "WikiWord"))))
    (should (when wiki-page (string= wiki-page (hywiki-reference-to-referent "hy:WikiWord"))))
    (should (when wiki-page (string= (concat wiki-page "::section")
				     (hywiki-reference-to-referent "WikiWord#section"))))))

(ert-deftest hywiki-tests--org-link-export ()
  "Verify `hywiki-org-link-export' output for different formats."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((filename (when wiki-page (file-name-nondirectory wiki-page)))
	   (filename-stem (when filename (file-name-sans-extension filename)))
           (info "environment"))
      (find-file wiki-page)
      (should (string-match-p
               (format "\\[hy\\] <doc:.*%s>" filename)
               (hywiki-org-link-export "WikiWord" "doc" 'ascii info)))
      ;; FIXME: Solving this case with a mock for now.
      (mocklet (((hywiki--org-link-html-format "WikiWord" "" "doc" "environment") => (format "<a href=\".*%s.html\">doc</a>" "WikiWord")))
        (should (string-match-p
                 (format "<a href=\".*%s.html\">doc</a>" filename-stem)
                 (hywiki-org-link-export "WikiWord" "doc" 'html info))))
      (should (string-match-p
               (format "\\[doc\\](.*%s.md)" filename-stem)
               (hywiki-org-link-export "WikiWord" "doc" 'md info)))
      (should (string-match-p
               (format "\\href{.*%s.latex}{doc}" filename-stem)
               (hywiki-org-link-export "WikiWord" "doc" 'latex info)))
      (should (string-match-p
               (format "@uref{.*%s.texi,doc}" filename-stem)
               (hywiki-org-link-export "WikiWord" "doc" 'texinfo info)))
      (should (string-match-p
               (format ".*%s" filename)
               (hywiki-org-link-export "WikiWord" "doc" 'unknown info)))
      (should (string= "NotAWikiPage" (hywiki-org-link-export "NotAWikiPage" "doc" 'ascii nil))))))

(ert-deftest hywiki-tests--action-key-moves-to-word-and-section ()
  "Verify action key on a WikiWord with section, line and column works."
  (hywiki-tests--preserve-hywiki-mode
    (let ((words '(("WikiWord:L1" . "First line")
                   ("WikiWord:L1:C2" . "rst line")
                   ("WikiWord#Asection" . "* Asection")
                   ("WikiWord#Asection:L1" . "* Asection")
                   ("WikiWord#Asection:L2" . "body A")
                   ("WikiWord#Asection:L2:C2" . "dy A")
                   ("WikiWord#Bsection-subsection" . "** Bsection subsection")
                   ("WikiWord#Bsection-subsection:L2" . "body B")
                   ("WikiWord#Bsection-subsection:L2:C2" . "dy B")
                   ("(WikiWord#Bsection subsection)" . "** Bsection subsection")
                   ("(WikiWord#Asection)" . "* Asection"))))
      ;; Setup target WikiWord
      (with-current-buffer (find-file-noselect wiki-page)
        (hywiki-tests--insert "\
First line
* Asection
body A
** Bsection subsection
body B
")
        (hypb:save-buffer-silently))
      ;; Create temp buffers with WikiWord links to the target
      ;; WikiWord page and verify they work.
      (with-temp-buffer
        (let (wiki-link
	      expected-str-at-pos)
	  (condition-case err-msg
	      (dolist (w words)
                (setq wiki-link (car w)
		      expected-str-at-pos (regexp-quote (cdr w)))
		(erase-buffer)
		(hywiki-tests--insert wiki-link)
		(goto-char 4)
		(save-excursion
		  (action-key)
		  (should (looking-at-p expected-str-at-pos))))
	    (error (error "'%s', '%s' - Error: %s"
			  wiki-link expected-str-at-pos err-msg))))))))

(ert-deftest hywiki-tests--action-key-moves-to-word-and-section-using-dash-to-space-conversion ()
  "Verify action key on a WikiWord with section, line and column works.
Verify dash in the header matches a target with dash replaced by space."
  (hywiki-tests--preserve-hywiki-mode
    (let ((words '(("WikiWord#first" . "* first")
                   ("WikiWord#header-one" . "* header one")
                   ("WikiWord#first one" . "* first")
                   ("(WikiWord#header one)" . "* header one")
                   ("WikiWord#header--two" . "* header  two")
                   ("(WikiWord#header--three)" . "* header  three")
                   ("WikiWord#header---four" . "* header   four"))))
      ;; Setup target WikiWord
      (with-current-buffer (find-file-noselect wiki-page)
        (hywiki-tests--insert "\
* first
* header one
* header  two
* header  three
* header   four
")
        (hypb:save-buffer-silently))
      ;; Create temp buffers with WikiWord links to the target
      ;; WikiWord page and verify they work.
      (with-temp-buffer
	(dolist (w words)
          (let ((wiki-link (car w))
		(expected-str-at-pos (regexp-quote (cdr w))))
            (ert-info ((format "Link: %s Header: %s" wiki-link expected-str-at-pos))
	      (erase-buffer)
	      (hywiki-tests--insert wiki-link)
	      (goto-char 4)
	      (save-excursion
		(action-key)
		(should (looking-at-p expected-str-at-pos))))))))))

(defun hywiki-tests--search-section (section)
  "Find SECTION in current buffer and return the id string.
Search for elements of type <h?>...</h?> for the id string.  Example:
<h4 id=\"org7c18f23\"><span class=\"section-number-4\">1.1.1.</span> section</h4>
would return org7c18f23."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (format "<h. id=\"\\(.*?\\)\">.*</span> %s</h.>" section) nil t)
      (match-string-no-properties 1))))

(ert-deftest hywiki-tests--published-html-links-to-word-and-section ()
  "Verify published html links to WikiWord and section."
  ;; org-publish does not work properly to support HyWiki export prior
  ;; to version 9.7, so this will be skipped for Emacs 28 and 29.
  (skip-unless (string-greaterp org-version "9.6.999"))
  (hywiki-tests--preserve-hywiki-mode
    (let* (org-publish-project-alist
	   (hywiki-org-publishing-directory (make-temp-file "public_html_" t))
	   (wikipage (cdr (hywiki-add-page "WikiPage")))
	   (wikipage-html (expand-file-name "WikiPage.html" hywiki-org-publishing-directory))
	   (wikiword (cdr (hywiki-add-page "WikiWord")))
	   (wikiword-html (expand-file-name "WikiWord.html" hywiki-org-publishing-directory)))
      (unwind-protect
	  (progn
	    (hywiki-org-set-publish-project)
	    (should (file-exists-p hywiki-directory))
	    (should (file-exists-p wikipage))
	    (should (file-exists-p wikiword))

	    ;; Setup wiki pages for WikiWord and WikiPage.
	    (find-file wikiword)
	    (hywiki-tests--insert "\
First line
* Asection
body A
** Bsection subsection
body B
*** Csection subsection
body C
")
	    (hypb:save-buffer-silently)
	    (find-file wikipage)
	    (hywiki-tests--insert "\
WikiWord
WikiWord#Asection
\"WikiWord#Bsection subsection\"
WikiWord#Csection-subsection
")
	    (hypb:save-buffer-silently)

	    ;; Export the wiki
	    (hywiki-publish-to-html t)

	    ;; Verify files and folder are generated
	    (should (file-exists-p hywiki-org-publishing-directory))
	    (should (file-exists-p wikipage-html))
	    (should (file-exists-p wikiword-html))

            (let (idA idB idC)
              ;; Verify anchors are generated and fetch their ids
              (with-current-buffer (find-file-noselect wikiword-html)
		(setq idA (should (hywiki-tests--search-section "Asection")))
		(setq idB (should (hywiki-tests--search-section "Bsection subsection")))
		(setq idC (should (hywiki-tests--search-section "Csection subsection"))))

	      ;; Verify links are generated
	      (find-file wikipage-html)
	      ;; (First check we even get the wikipage with sections)
	      (should (<= 1 (count-matches (regexp-quote "WikiWord") (point-min) (point-max))))
	      (should (= 1 (count-matches (regexp-quote "WikiWord#Asection") (point-min) (point-max))))
	      (should (= 1 (count-matches (regexp-quote "WikiWord#Bsection subsection") (point-min) (point-max))))
	      (should (= 1 (count-matches (regexp-quote "WikiWord#Csection-subsection") (point-min) (point-max))))

	      ;; Then verify the href links are generated
	      (should (= 1 (count-matches (regexp-quote "<a href=\"WikiWord.html\">WikiWord</a>") (point-min) (point-max))))
	      (should (= 1 (count-matches
                            (format "<a href=\"WikiWord.html#%s\">WikiWord#Asection</a>" idA) (point-min) (point-max))))
	      (should (= 1 (count-matches
                            (format "<a href=\"WikiWord.html#%s\">WikiWord#Bsection subsection</a>" idB) (point-min) (point-max))))
	      (should (= 1 (count-matches
                            (format "<a href=\"WikiWord.html#%s\">WikiWord#Csection-subsection</a>" idC) (point-min) (point-max))))))
	(hy-delete-files-and-buffers (list wikipage wikiword wikipage-html wikiword-html
					   (expand-file-name "index.org" hywiki-directory)
					   (expand-file-name "index.html" hywiki-org-publishing-directory)))
	(hy-delete-dir-and-buffer hywiki-org-publishing-directory)))))

(ert-deftest hywiki-tests--publish-special-cases ()
  "Verify different special cases."
  ;; org-publish does not work properly to support HyWiki export prior
  ;; to version 9.7, so this will be skipped for Emacs 28 and 29.
  (skip-unless (string-greaterp org-version "9.6.999"))
  (hywiki-tests--preserve-hywiki-mode
    (let* (org-publish-project-alist
	   (hywiki-org-publishing-directory (make-temp-file "public_html_" t))
	   (wikipage (cdr (hywiki-add-page "WikiPage")))
	   (wikipage-html (expand-file-name "WikiPage.html" hywiki-org-publishing-directory))
	   (wikiword (cdr (hywiki-add-page "WikiWord")))
	   (wikiword-html (expand-file-name "WikiWord.html" hywiki-org-publishing-directory))
           (href "<a href=\"WikiWord.html\">WikiWord</a>"))
      (unwind-protect
	  (progn
	    (hywiki-org-set-publish-project)

            (find-file wikiword)
            (erase-buffer)
            (hywiki-tests--insert "Text\n")
	    (hypb:save-buffer-silently)

            (should (file-exists-p hywiki-directory))
	    (should (file-exists-p wikipage))
	    (should (file-exists-p wikiword))

            (dolist (v `(("WikiWord WikiWord" . ,(format "%s %s" href href))
			 ("\"WikiWord WikiWord\"" . ,(format "\"%s %s\"" href href))
			 ("WikiWord Text WikiWord" . ,(format "%s Text %s" href href))
			 ("\"WikiWord Text WikiWord\"" . ,(format "\"%s Text %s\"" href href))
			 ("WikiWord WikiWord WikiWord" . ,(format "%s %s %s" href href href))
			 ("\"WikiWord WikiWord WikiWord\"" . ,(format "\"%s %s %s\"" href href href))))
              (let ((input (car v))
                    (regex-output (cdr v))
                    (revert-without-query '(".*")))
		;; Setup WikiPage.
		(find-file wikipage)
                (erase-buffer)
                (hywiki-tests--insert input)
	        (hypb:save-buffer-silently)

		;; Export the wiki
		(hywiki-publish-to-html t)

		;; Verify Export
		(ert-info ((format "Publish '%s' => Expect '%s'"
				   input
				   regex-output))
	          (find-file wikipage-html t)
                  (revert-buffer t t)
                  (should (= 1 (count-matches (regexp-quote regex-output)
					      (point-min) (point-max))))))))
	;; Unwind
	(hy-delete-files-and-buffers (list wikipage wikiword wikipage-html wikiword-html
					   (expand-file-name "index.org" hywiki-directory)
					   (expand-file-name "index.html" hywiki-org-publishing-directory)))
	(hy-delete-dir-and-buffer hywiki-org-publishing-directory)))))

(ert-deftest hywiki-tests--get-singular-wikiword ()
  "Verify plural WikiWord is converted to singular.
Note special meaning of `hywiki-allow-plurals-flag'."
  (let ((hywiki-allow-plurals-flag t))
    (should (string= "WikiWord" (hywiki-get-singular-wikiword "WikiWord")))
    (should (string= "WikiWord" (hywiki-get-singular-wikiword "WikiWords"))))
  (let ((hywiki-allow-plurals-flag nil))
    (should (string= "WikiWord" (hywiki-get-singular-wikiword "WikiWord")))
    (should (string= "WikiWords" (hywiki-get-singular-wikiword "WikiWords")))))

(ert-deftest hywiki-tests--get-plural-wikiword ()
  "Verify singular WikiWord is converted to plural."
  ;; Note: Should not this also respect `hywiki-allow-plurals-flag' so
  ;; this can be disabled completely?
  (should (string= "WikiWords" (hywiki-get-plural-wikiword "WikiWord")))
  (should (string= "Taxes" (hywiki-get-plural-wikiword "Tax")))
  ;; Exceptions
  (should (string= "Monarchs" (hywiki-get-plural-wikiword "Monarchs"))))

(ert-deftest hywiki-tests--add-referent ()
  "Verify `hywiki-add-referent'."
  (defvar hywiki-add-referent-hook)
  (hywiki-tests--preserve-hywiki-mode
    (let* ((referent '(path-link . "/tmp/a.org")))
      (should-not (hywiki-add-referent "notawikiword" referent))
      (should (hywiki-add-referent "WikiWord" referent))
      (should (equal referent (hywiki-get-referent "WikiWord"))))))

(ert-deftest hywiki-tests--add-activity ()
  "Verify `hywiki-add-activity'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((wikiword "WikiWord"))
      (mocklet (((hypb:require-package 'activities) => t)
                (activities-completing-read => "activity"))
        (hywiki-add-activity wikiword)
        (should (equal '(activity . "activity")
		       (hywiki-get-referent wikiword)))))))

(ert-deftest hywiki-tests--add-bookmark ()
  "Verify `hywiki-add-bookmark'."
  (require 'bookmark)
  (hywiki-tests--preserve-hywiki-mode
    (let ((bookmark-alist nil)
          (file (make-temp-file "hypb.txt")))
      (unwind-protect
          (progn
            (find-file file)
            (hy-test-helpers:ert-simulate-keys "\r"
              (should-error (hywiki-add-bookmark "")))
            (hy-test-helpers:ert-simulate-keys "WikiWord\r"
              (hywiki-add-bookmark "WikiWord")
              (should (equal '(bookmark . "WikiWord")
			     (hywiki-get-referent "WikiWord")))))
        (hy-delete-file-and-buffer file)))))

(ert-deftest hywiki-tests--add-command ()
  "Verify `hywiki-add-command'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((wikiword "WikiWord"))
      (hy-test-helpers:ert-simulate-keys "hpath:find\r/tmp/a.txt\r"
	(hywiki-add-command wikiword)
        (let* ((referent (hywiki-get-referent wikiword))
               (action (cdr referent))
               (cmd (if (consp action)
                        (car action)
                      action)))
          (should (equal (car referent) 'command))
          (should (equal cmd 'hpath:find)))))))

(ert-deftest hywiki-tests--add-find ()
  "Verify `hywiki-add-find'."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiword "WikiWord")
	   (referent '(find . hywiki-word-grep)))
      (hywiki-add-find wikiword)
      (should (equal referent (hywiki-get-referent wikiword))))))

(ert-deftest hywiki-tests--add-global-button ()
  "Verify `hywiki-add-global-button'."
  (hywiki-tests--preserve-hywiki-mode
    (mocklet ((hargs:read-match => "gbtn"))
      (should (equal '(global-button . "gbtn") (hywiki-add-global-button "WikiWord"))))))

(ert-deftest hywiki-tests--add-hyrolo ()
  "Verify `hywiki-add-hyrolo'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-add-hyrolo "WikiWord")
    (should (equal '(hyrolo . hyrolo-fgrep) (hywiki-get-referent "WikiWord")))))

(ert-deftest hywiki-tests--add-info-index ()
  "Verify `hywiki-add-info-index'."
  (hywiki-tests--preserve-hywiki-mode
    (hy-test-helpers:ert-simulate-keys "files\r"
      (info "emacs")
      (hywiki-add-info-index "WikiWord")
      (should (equal '(info-index . "(emacs)files") (hywiki-get-referent "WikiWord"))))))

(ert-deftest hywiki-tests--add-info-node ()
  "Verify `hywiki-add-info-node'."
  (hywiki-tests--preserve-hywiki-mode
    (hy-test-helpers:ert-simulate-keys "(emacs)\r"
      (hywiki-add-info-node "WikiWord")
      (should (equal '(info-node . "(emacs)") (hywiki-get-referent "WikiWord"))))))

(ert-deftest hywiki-tests--add-key-series ()
  "Verify `hywiki-add-key-series'."
  (hywiki-tests--preserve-hywiki-mode
    (hy-test-helpers:ert-simulate-keys "ABC\r"
      (hywiki-add-key-series "WikiWord")
      (should (equal '(key-series . "{ABC}") (hywiki-get-referent "WikiWord"))))
    (hy-test-helpers:ert-simulate-keys "{ABC}\r"
      (hywiki-add-key-series "WikiWord")
      (should (equal '(key-series . "{ABC}") (hywiki-get-referent "WikiWord"))))))

(ert-deftest hywiki-tests--add-path-link ()
  "Verify `hywiki-add-path-link'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((wikiword "WikiWord"))
      (hywiki-add-path-link wikiword "file" 20)
      (should (equal '(path-link . "file:L1")
		     (hywiki-get-referent wikiword))))))

(ert-deftest hywiki-tests--add-org-id ()
  "Verify `hywiki-add-org-id' and read back with `hywiki-get-referent'."
  ;; Error case - Non org-mode buffer
  (hywiki-tests--preserve-hywiki-mode
    (let ((wikiword "WikiWord")
          (filea (make-temp-file "hypb" nil ".txt")))
      (unwind-protect
          (with-current-buffer (find-file filea)
            ;; Error because not in Org mode
            (should-error (hywiki-add-org-id wikiword) :type '(error)))
	(hy-delete-file-and-buffer filea))

      (let ((filea (make-temp-file "hypb" nil ".org")))
        (unwind-protect
            (with-current-buffer (find-file filea)
              (hywiki-tests--insert "* header\n")

              ;; Error-case - No Org ID and read only
              (setq buffer-read-only t)
	      (should-error (hywiki-add-org-id wikiword) :type '(error))

              ;; Normal case - Org-mode with Org ID
              (goto-char (point-max))
              (setq buffer-read-only nil)
              (hywiki-add-org-id wikiword)
	      (let* ((referent (hywiki-get-referent wikiword))
                     (referent-type (car referent))
                     (referent-value (cdr referent)))
                (should (eq referent-type 'org-id))
		(should (and (stringp referent-value) (not (string-empty-p referent-value))))))
	(hy-delete-file-and-buffer filea))))))

(ert-deftest hywiki-tests--add-org-roam-node ()
  "Verify `hywiki-add-org-roam-node'."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiword (hy-make-random-wikiword)))
      (mocklet ((cl-struct-org-roam-node-tags => nil)
		((hypb:require-package 'org-roam) => t)
		((org-roam-node-read) => "node")
		(org-roam-node-title => "node-title"))
	(hywiki-add-org-roam-node wikiword)
        (should (equal '(org-roam-node . "node-title")
		       (hywiki-get-referent wikiword)))))))

(ert-deftest hywiki-tests--referent-cache-test ()
  "Test to check that a HyWiki referent read back from cache is as expected."
  (let* ((hsys-consult-flag nil)
	 (hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t)))
         (file (make-temp-file "hypb"))
	 (wiki-word-non-page "WikiReferent")
         (mode-require-final-newline nil))
    (unwind-protect
        (progn
          (find-file file)
          (hy-test-helpers:ert-simulate-keys (concat wiki-word-non-page "\r")
            (hywiki-add-bookmark wiki-word-non-page))
          (should (equal (cons 'bookmark wiki-word-non-page)
                         (hywiki-get-referent wiki-word-non-page)))

	  ;; Stop checking existence of cache file since there may be
	  ;; a race condition that makes it not exist yet.
          ;; (should (file-exists-p (hywiki-cache-default-file)))

          ;; Simulate reload from cache
          (hywiki-cache-save)
          (setq hywiki--referent-hasht nil)
          (hywiki-make-referent-hasht)

          (should (equal (cons 'bookmark wiki-word-non-page)
                         (hywiki-get-referent wiki-word-non-page))))
      (hy-delete-files-and-buffers (list file (hywiki-cache-default-file)))
      (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory))))

(ert-deftest hywiki-tests--save-referent-keyseries ()
  "Verify saving and loading a referent keyseries works ."
  (hywiki-tests--referent-test
    (cons 'key-series "{ABC}")
    (hy-test-helpers:ert-simulate-keys "ABC\r"
      (hywiki-add-key-series wiki-word-non-page))))

(ert-deftest hywiki-tests--save-referent-keyseries-use-menu ()
  "Verify saving and loading a referent keyseries works using Hyperbole's menu."
  ;; !! TODO: Fix.
  ;; This fails intermittently, so is essentially disabled by backquoting
  ;; the code.  See expanded test case below.
  (skip-unless (not noninteractive))
  (hywiki-tests--preserve-hywiki-mode
    `(let* ((my-wiki-page (cdr (hywiki-add-page "MyWikiPage")))
            (mode-require-final-newline nil))
       (unwind-protect
	   (hy-test-helpers:with-current-buffer (find-file my-wiki-page)
	     (erase-buffer)
	     (hywiki-tests--insert "WikiWord")
             (hypb:save-buffer-silently)
             (goto-char 4)
	     (should (hact 'kbd-key "C-u C-h hhck {C-e SPC ABC} RET"))
	     (hy-test-helpers:consume-input-events)
	     (should (equal (cons 'key-series "C-e SPC {ABC}")
			    (hywiki-get-referent "WikiWord")))
	     (should (string-equal "Wiki{C-e ABC}Referent"
				   (buffer-substring-no-properties
				    (point-min)
				    (point-max)))))
         (hy-delete-file-and-buffer my-wiki-page)))))

;; Bookmark
(ert-deftest hywiki-tests--save-referent-bookmark ()
  "Verify saving and loading a referent bookmark works."
  (hywiki-tests--referent-test
    (cons 'bookmark wiki-word-non-page)
    (let ((file (make-temp-file "hypb")))
      (unwind-protect
          (progn
            (find-file file)
            (hy-test-helpers:ert-simulate-keys (concat wiki-word-non-page "\r")
              (hywiki-add-bookmark wiki-word-non-page)))
        (hy-delete-file-and-buffer file)))))

;; Command
(defun hywiki-tests--command (wikiword)
  "Verify WIKIWORD is WikiReferent."
  (interactive (list "WikiReferent"))
  (should (string= "WikiReferent" wikiword)))

(ert-deftest hywiki-tests--save-referent-command ()
  "Verify saving and loading a referent command works."
  (hywiki-tests--referent-test
    (cons 'command #'hywiki-tests--command)
    (hy-test-helpers:ert-simulate-keys "hywiki-tests--command\r"
      (hywiki-add-command wiki-word-non-page))))

(ert-deftest hywiki-tests--save-referent-command-use-menu ()
  "Verify saving and loading a referent command works using Hyperbole's menu."
  (skip-unless (not noninteractive))
  (hywiki-tests--referent-test
    (cons 'command #'hywiki-tests--command)
    (hy-test-helpers:with-current-buffer (current-buffer)
      (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET c hywiki-tests--command RET"))
      (hy-test-helpers:consume-input-events))))

;; Find
(ert-deftest hywiki-tests--save-referent-find ()
  "Verify saving and loading a referent find works."
  (hywiki-tests--referent-test
    (cons 'find #'hywiki-word-grep)
    (hywiki-add-find wiki-word-non-page)))

(ert-deftest hywiki-tests--save-referent-find-use-menu ()
  "Verify saving and loading a referent find works using Hyperbole's menu."
  (skip-unless (not noninteractive))
  ;; FIXME: Double check this - two wiki folders
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--referent-test
      (progn
        (sit-for 0.2)
        (cons 'find #'hywiki-word-grep))
      (hy-test-helpers:with-current-buffer (find-file wiki-page)
        (hywiki-tests--insert "\nWikiReferent\n")
        (hypb:save-buffer-silently)
        (goto-char (point-min))
        (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET f RET"))
        (hy-test-helpers:consume-input-events)))))

;; Global-button
(ert-deftest hywiki-tests--save-referent-global-button ()
  "Verify saving and loading a referent global-button works."
  (hywiki-tests--referent-test
    (cons 'global-button "gbtn")
    (mocklet ((hargs:read-match => "gbtn"))
      (hywiki-add-global-button wiki-word-non-page))))

(ert-deftest hywiki-tests--save-referent-global-button-use-menu ()
  "Verify saving and loading a referent global-button works using Hyperbole's menu."
  (skip-unless (not noninteractive))
  (hywiki-tests--referent-test
    (cons 'global-button "global")
    (let* ((gbut-file (make-temp-file  nil nil))
	   (hbmap:filename (file-name-nondirectory gbut-file))
	   (hbmap:dir-user (file-name-directory gbut-file))
	   (hbmap:dir-filename (expand-file-name  "HBMAP" hbmap:dir-user))
           (gbut-buffer (find-file-noselect gbut-file)))
      (unwind-protect
	  (hy-test-helpers:with-current-buffer gbut-buffer
            (gbut:ebut-program "global" 'link-to-file gbut-file)
            (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET g global RET"))
            (hy-test-helpers:consume-input-events))
        ;; Don't delete hbmap:filename here since it is a relative filename and may expand improperly.
        ;; It has the same absolute path as gbut-file, so including that will delete the file.
        (hy-delete-files-and-buffers (list gbut-file hbmap:dir-filename))))))


;; HyRolo
(ert-deftest hywiki-tests--save-referent-hyrolo ()
  "Verify saving and loading a referent hyrolo works."
  (hywiki-tests--referent-test
    (cons 'hyrolo #'hyrolo-fgrep)
    (hywiki-add-hyrolo wiki-word-non-page)))

;; Info index
(ert-deftest hywiki-tests--save-referent-info-index ()
  "Verify saving and loading a referent info index works."
  (hywiki-tests--referent-test
    (cons 'info-index "(emacs)files")
    (save-excursion
      (hy-test-helpers:ert-simulate-keys "files\r"
        (info "emacs")
        (hywiki-add-info-index wiki-word-non-page)))))

(ert-deftest hywiki-tests--save-referent-info-index-use-menu ()
  "Verify saving and loading a referent info index works using Hyperbole's menu."
  (skip-unless (not noninteractive))
  (hywiki-tests--referent-test
    (progn
      (sit-for 0.2)
      (cons 'info-index "(emacs)files"))
    (hy-test-helpers:with-current-buffer (current-buffer)
      (save-excursion
        (unwind-protect
            (progn
	      ;; (info "(emacs)Files")
              (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET i (emacs)Files RET"))
              (hy-test-helpers:consume-input-events)
              (hywiki-display-referent "WikiReferent")
              (should (equal (file-name-nondirectory Info-current-file)
                             "emacs"))
              (should (equal Info-current-node "Files")))
          (when (get-buffer "*info*")
            (kill-buffer "*info*")))))))

;; Info node
(ert-deftest hywiki-tests--save-referent-info-node ()
  "Verify saving and loading a referent info node works."
  (hywiki-tests--referent-test
    (cons 'info-node "(emacs)")
    (save-excursion
      (unwind-protect
          (hy-test-helpers:ert-simulate-keys "(emacs)\r"
            (hywiki-add-info-node wiki-word-non-page))
        (kill-buffer "*info*")))))

(ert-deftest hywiki-tests--save-referent-info-node-use-menu ()
  "Verify saving and loading a referent info node works using Hyperbole's menu."
  (skip-unless (not noninteractive))
  (hywiki-tests--referent-test
    (progn
      (sit-for 0.2)
      (cons 'info-node "(emacs)"))
    (save-excursion
      (unwind-protect
	  (hy-test-helpers:with-current-buffer (current-buffer)
            (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET n (emacs) RET"))
            (hy-test-helpers:consume-input-events))
        (when (get-buffer "*info*")
          (kill-buffer "*info*"))))))

;; Path link
(ert-deftest hywiki-tests--save-referent-path-link ()
  "Verify saving and loading a referent path link works."
  (hywiki-tests--referent-test
    (cons 'path-link "file:L1")
    (hywiki-add-path-link wiki-word-non-page "file" 1)))

;; Org id
(ert-deftest hywiki-tests--save-referent-org-id ()
  "Verify saving and loading a referent org id works."
  (hywiki-tests--referent-test
    (cons 'org-id "generated-org-id")
    (save-excursion
      (let ((filea (make-temp-file "hypb" nil ".org")))
        (unwind-protect
            (with-current-buffer (find-file filea)
              (hywiki-tests--insert "* header\n")
              (mocklet (((org-id-get) => "generated-org-id"))
                (goto-char (point-max))
	        (hywiki-add-org-id wiki-word-non-page)))
	  (hy-delete-file-and-buffer filea))))))

;; !! TODO FIXME: Add Org-id links tests.

;; Org roam
(ert-deftest hywiki-tests--save-referent-org-roam-node ()
  "Verify saving and loading a referent org roam node works."
  (hywiki-tests--referent-test
    (cons 'org-roam-node "node-title")
    (mocklet (((hypb:require-package 'org-roam) => t)
	      ((org-roam-node-read) => "node")
	      ((org-roam-node-title "node") => "node-title"))
      (hywiki-add-org-roam-node wiki-word-non-page))))

;; !! TODO FIX: RSW having problems with this test so disabled for now
;; (ert-deftest hywiki-tests--save-referent-org-roam-node-use-menu ()
;;   "Verify saving and loading a referent org roam node works using Hyperbole's menu."
;;   (skip-unless (not noninteractive))
;;   (hywiki-tests--referent-test
;;     (progn
;;       (sit-for 0.2)
;;       (cons 'org-roam-node "node-title"))
;;     ;; Ensure point remains in the same buffer before and after SEXP
;;     ;; evaluation.  This prevents false switching to the *ert* test
;;     ;; buffer when debugging.
;;     (hy-test-helpers:with-current-buffer (current-buffer)
;;       (mocklet (
;;                 ((hypb:require-package 'org-roam) => t)
;; 	        ((org-roam-node-read) => "node")
;; 	        ((org-roam-node-title "node") => "node-title")
;;                 ((hywiki-add-org-roam-node "WikiReferent") => t)
;;                 ((hywiki-display-org-roam-node "WikiReferent" "node-title") => t)
;;                 ((hywiki-create-referent-and-display "WikiReferent") => t)
;;                 )
;;         (should (hact 'kbd-key "C-u C-h hhc WikiReferent RET r"))
;;         (hy-test-helpers:consume-input-events)))))

(ert-deftest hywiki-tests--delete-parenthesised-char ()
  "Verify removing a char between parentheses only removes the char.
See gh#rswgnu/hyperbole/669."
  (with-temp-buffer
    (hywiki-tests--insert "(a)")
    (goto-char 2)
    (hywiki-tests--command-execute #'delete-char 1)
    (should (string= "()" (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest hywiki-tests--word-face-at-p ()
  "Verify `hywiki-word-face-at-p'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-mode nil)
    (hywiki-tests--insert "WikiWor")
    (hywiki-tests--command-execute #'self-insert-command 1 ?d)
    (goto-char 4)
    (should-not (hywiki-word-face-at-p))

    (erase-buffer)
    (hywiki-mode :all)
    (hywiki-tests--insert "WikiWor")
    (hywiki-tests--command-execute #'self-insert-command 1 ?d)
    (goto-char 4)
    (should (hywiki-word-face-at-p))))

(defun hywiki-tests--hywiki-face-regions (&optional beg end)
  "Return (start . end) for all hywiki--word-face overlays in buffer.
  The result is returned as a lexicographical sorted list to make
  comparison with expected overlays stable."
  (let (overlay-list)
    (dolist (overlay (overlays-in (or beg (point-min)) (or end (point-max))))
      (when (equal (overlay-get overlay 'face) 'hywiki--word-face)
        (push (cons (overlay-start overlay) (overlay-end overlay)) overlay-list)))
    (sort overlay-list
          (lambda (x y)
            (or (< (car x) (car y))
                (and (= (car x) (car y))
                     (< (cdr x) (cdr y))))))))

(defvar hywiki-tests--with-face-test t
  "Non-nil to perform face validation of WikiWord.")

(defun hywiki-tests--word-at ()
  "Return potential HyWikiWord and optional #section:Lnum:Cnum at point or nil.
  When `hywiki-tests--with-face-test' is non-nil the HyWikiWord must be
  highlighted to be returned.  When it is highlighted, the range of the
  highlighting and the range of the HyWikiWord is, as a side effect,
  checked for consistency.  When a HyWikiWord is not found `thing-at-point'
  is checked for consistency that it is not highlighted."
  (let* ((range (hywiki-referent-exists-p :range))
         (wikiword (car range)))
    (if wikiword
      (if (not hywiki-tests--with-face-test)
          wikiword
        (save-excursion
          (goto-char (round (/ (+ (cadr range) (caddr range)) 2.0)))
          (let* ((highlighted-range (hywiki-highlighted-word-at :range))
                 (highlighted-wikiword (car highlighted-range)))
            (when highlighted-wikiword
              (should (equal range highlighted-range)))
            highlighted-wikiword)))
      (when hywiki-tests--with-face-test
        (when-let* ((bounds (bounds-of-thing-at-point 'word)))
          (should-not (hywiki-tests--hywiki-face-regions (car bounds) (cdr bounds))))))))

(defun hywiki-tests--verify-hywiki-word (step expected)
  "Verify that `hywiki-word-at' returns t if a wikiword is EXPECTED.
  If EXPECTED is a string, also verify that the wikiword matches the
  string."
  (ert-info ((format (concat "buffer name = \"%s\"\n"
			     "major-mode = %s\n"
			     "(hywiki-active-in-current-buffer-p) = %s\n"
			     "pre-command-hook = %s\n"
			     "buffer contents = %S\n"
			     "point = %d\n"
			     "hywiki-tests--with-face-test = %s\n"
			     "Test step = %S\n"
			     "expected = %S")
		     (buffer-name)
		     major-mode
		     (hywiki-active-in-current-buffer-p)
		     pre-command-hook
		     (buffer-substring-no-properties (point-min) (point-max))
		     (point)
		     hywiki-tests--with-face-test
		     step
		     expected))
    (if (not expected)
	(should-not (hywiki-tests--word-at))
      (let ((hywiki-reference (hywiki-tests--word-at)))
	(if (stringp expected)
            (should (string= expected hywiki-reference))
          (should hywiki-reference))
	(should (hywiki-word-is-p hywiki-reference))))))

(defun hywiki-tests--run-test-case (test-case)
  "Run the TEST-CASE from point.
  Each test case consists of cons cells with an operation and the
  expected state of the highlighted WikiWord reference being
  constructed.  Operations are either a string to be inserted, a
  number of chars to be deleted or a symbol p<number> for where to
  move point.  The expected state is either nil for not a wikiword
  or non-nil for a wikiword.  The state is checked after all chars
  of the string are inserted.  If equal to a string, it is checked
  for match with the wikiword.  Movement of point is relative to
  point when the function is called."
  (let ((origin (point)))
    (ert-info ((format "Test case => '%s'" test-case))
      (dolist (steps test-case)
	(let ((step (car steps))
              (vfy (cdr steps)))
          (cond ((stringp step)
		 (dolist (ch (string-to-list step))
                   (hywiki-tests--command-execute #'self-insert-command 1 ch))
		 (save-excursion
                   (goto-char (1- (point)))
                   (hywiki-tests--verify-hywiki-word step vfy)))
		((integerp step)
		 (let ((forward (> step 0)))
                   (dotimes (_ (abs step))
                     (if forward
			 (hywiki-tests--command-execute #'delete-forward-char 1)
                       (hywiki-tests--command-execute #'backward-delete-char 1)))
                   (hywiki-tests--verify-hywiki-word step vfy)))
		((and (symbolp step) (string-prefix-p "p" (symbol-name step)))
                 (let* ((pos (string-to-number (substring (symbol-name step) 1)))
                        (newpos (+ origin (1- pos))))
                   (when (or (> (point-min) newpos) (< (point-max) newpos))
                     (ert-fail (format "Error in test specification. Step '%s' moves point to pos '%s' outside of buffer" step newpos)))
                   (goto-char newpos))
		 (hywiki-tests--verify-hywiki-word step vfy))
		(t (ert-fail (format "Unknown step: '%s' in WikiWord verification" step)))))))))

(defconst hywiki-tests--wikiword-step-check
  '(
    (("Hi" . "Hi"))
    (("Hi" . "Hi") (p1 . "Hi") ("."))
    (("Hi" . "Hi") (p1 . "Hi") ("a"))
    ;; FIXME: Below works in interactive but not in batch
    ;; (("HiHo" . t) ("#"))
    (("HiHo" . t) ("# "))
    (("HiHo" . t) ("#s " . "HiHo#s"))
    (("HiHo" . t) ("#s" . t) (-2 . "HiHo"))
    (("HiHo#s" . t) (-4 . t) (-1) ("i" . "Hi"))
    (("HiHo#s " . t) ("n"))
    (("HiHo#s " . t) (" n"))
    ;; With delimiters
    (("(HiHo#s" . "HiHo#s") (" " . "HiHo#s"))
    (("(HiHo#s" . "HiHo#s") (")" . "HiHo#s")) ; Delimiter part of WikiWord. See below too.
    (("(HiHo#s" . "HiHo#s") ("-" . "HiHo#s-") ("n" . "HiHo#s-n") (")" . "HiHo#s-n"))
    ;; Insert and delete between WikiWords and non WikiWords
    (("HiHo" . t) (p3 . t) (" " . "Hi") (p4 . "Ho") (-1 . "HiHo"))
    (("Hiho" . t) (p3 . t) (" " . "Hi") (p4) (-1 . "Hiho"))
    (("hiHo") (p3) (" ") (p4 . "Ho") (-1))
    ;; With double quotes
    (("\"HiHo\"" . t) (p4 . t) (" " . "Hi") (p5 . "Ho") (-1 . "HiHo"))
    (("\"Hiho\"" . t) (p4 . t) (" " . "Hi") (p5) (-1 . "Hiho"))
    (("\"hiHo\"") (p4) (" ") (p5 . "Ho") (-1))
    (("\"Hi\"Ho" . t) (p5 . "Ho") (" " . "Ho") (p4 . "Hi"))
    (("Hi\"Ho\"" . t) (p3 . "Hi") (" " . "Hi") (p4) (p5 . "Ho"))
    )
  "List of test cases for WikiWords.")

(ert-deftest hywiki-tests--wikiword-step-check-verification ()
  "Run the step check to verify WikiWord is identified under change.
  Performs each operation from the step check and verifies if the
  resulting state at point is a WikiWord or not."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHiHo (cdr (hywiki-add-page "HiHo")))
           (wikiHiho (cdr (hywiki-add-page "Hiho")))
           (wikiHi (cdr (hywiki-add-page "Hi")))
           (wikiHo (cdr (hywiki-add-page "Ho")))
           (wiki-page-list (list wikiHiHo wikiHiho wikiHi wikiHo))
           (hywiki-tests--with-face-test nil))
      (unwind-protect
          (dolist (testcase hywiki-tests--wikiword-step-check)
	    (erase-buffer)
            (hywiki-tests--run-test-case testcase))
        (hy-delete-files-and-buffers wiki-page-list)))))

(ert-deftest hywiki-tests--wikiword-step-check-verification-with-faces ()
  "Run the step check to verify WikiWord is identified under change.
  Perform each operation from the step check and verify whether there
  is a WikiWord at point or not."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHiHo (cdr (hywiki-add-page "HiHo")))
           (wikiHiho (cdr (hywiki-add-page "Hiho")))
           (wikiHi (cdr (hywiki-add-page "Hi")))
           (wikiHo (cdr (hywiki-add-page "Ho")))
           (wiki-page-list (list wikiHiHo wikiHiho wikiHi wikiHo)))
      (unwind-protect
          (dolist (testcase hywiki-tests--wikiword-step-check)
	    (erase-buffer)
            (hywiki-tests--run-test-case testcase))
        (hy-delete-files-and-buffers wiki-page-list)))))

(defconst hywiki-tests--lorem-ipsum "\
  Lorem ipsum dolor sit amet, consectetur adipiscing elit. Suspendisse
  aliquet diam euismod turpis ultricies, et porta sem blandit. Sed vitae."
  "Bulk text for in the middle of text tests.")

(ert-deftest hywiki-tests--wikiword-step-check-verification-with-surrounding-text ()
  "Run the step check to verify WikiWord is identified under change.
  Insert test in the middle of other text."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHiHo (cdr (hywiki-add-page "HiHo")))
           (wikiHiho (cdr (hywiki-add-page "Hiho")))
           (wikiHi (cdr (hywiki-add-page "Hi")))
           (wikiHo (cdr (hywiki-add-page "Ho")))
           (wiki-page-list (list wikiHiHo wikiHiho wikiHi wikiHo)))
      (unwind-protect
          (progn
            (insert hywiki-tests--lorem-ipsum)
            (goto-char (/ (point-max) 2))
            (let ((pos (point)))
              (hywiki-tests--insert " HiHo ")
              (goto-char (1+ pos))
              (should (looking-at-p "HiHo ")))
            (hywiki-tests--run-test-case
             '((p3 . t)
               (" " . "Hi")
               (p1 . t) (p4 . t) (-1 . t)))

            (erase-buffer)
            (insert hywiki-tests--lorem-ipsum)
            (goto-char (/ (point-max) 2))
            (let ((pos (point)))
              (hywiki-tests--insert " Hiho ")
              (goto-char (1+ pos))
              (should (looking-at-p "Hiho ")))
            (hywiki-tests--run-test-case
             '((p3 . t)
               (" " . "Hi")
               (p1 . t) (p4) (-1 . "Hiho"))))
        (hy-delete-files-and-buffers wiki-page-list)))))

(ert-deftest hywiki-tests--wikiword-step-check-edit-wikiword-in-emacs-lisp-mode ()
  "Run the step check to verify WikiWord is identified under change in a docstring.
  A WikiWord is completed, then last char is deleted and reinserted.  The
  face is verified during the change."
  (hywiki-tests--preserve-hywiki-mode
    (emacs-lisp-mode)
    (hywiki-tests--insert "\
  (defun func ()
    \"WikiWor\"
    ")
    ;; Set point after WikiWor
    (goto-char 1)
    (should (search-forward "WikiWor"))

    ;; Complete WikiWord and verify highlighting
    (hywiki-tests--run-test-case
     '(("d" . "WikiWord") ("\"" . "WikiWord") (p2 . t) (-1) ("d" . "WikiWord")))))

(ert-deftest hywiki-tests--wikiword-identified-in-emacs-lisp-mode ()
  "Verify WikiWord is identified when surrounded by delimiters in `emacs-lisp-mode'."
  (hywiki-tests--preserve-hywiki-mode
    (emacs-lisp-mode)
    (let* ((hsys-org-enable-smart-keys t)
	   str)
      ;; Matches a WikiWord
      (dolist (v '("WikiWord" "[WikiWord]" "{WikiWord}" "(WikiWord)"
                   "<WikiWord>" "[WikiWord AnotherWord]"
                   ))
	(erase-buffer)
        (hywiki-tests--insert (setq str (format " ;; %s" v)))
    (hywiki-tests--command-execute #'newline 1 'interactive)
    (goto-char 9)
    (ert-info ((format "str = \"%s\"" str))
      (should (string= "WikiWord" (hywiki-tests--word-at))))

    (erase-buffer)
    (hywiki-tests--insert (setq str (format "(setq var \"%s\")" v)))
    (hywiki-tests--command-execute #'newline 1 'interactive)
    (goto-char 16)
    (ert-info ((format "str = \"%s\"" str))
      (should (string= "WikiWord" (hywiki-tests--word-at)))))

  ;; Does not highlight as a WikiWord
  (dolist (v '("WikiWord#" "WikiWord# " "[[WikiWord]]" "<<WikiWord>>"
	       "{[[WikiWord]]}" "([[WikiWord]])"))
    (erase-buffer)
    (hywiki-tests--insert (setq str (format ";; %s" v)))
    (hywiki-tests--command-execute #'newline 1 'interactive)
    (goto-char 9)
    (ert-info ((format "str = \"%s\"" str))
      (should-not (hywiki-tests--word-at)))

    (erase-buffer)
    (hywiki-tests--insert (setq str (format  "(setq var \"%s\")" v)))
    (hywiki-tests--command-execute #'newline 1 'interactive)
    (goto-char 16)
    (ert-info ((format "str = \"%s\"" str))
      (should-not (hywiki-tests--word-at)))))))

(ert-deftest hywiki-tests--wikiword-identified-in-strings-in-emacs-lisp-mode ()
  "Verify WikiWord is identified when in strings in `emacs-lisp-mode'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((words '("Foo" "Bar" "Baz" "Qux")))
      (emacs-lisp-mode)
      (insert
       (format "\
(defun a ()
  \"%s.\"
  nil)
" (mapconcat 'identity words " ")))
      (goto-char (point-min))
      (forward-line 1)
      (dolist (v words)
        (should (search-forward v))
        (should (string= v (hywiki-word-at)))))))

(ert-deftest hywiki-tests--filename-same-as-wiki-word ()
  "Regular files should not be WikiWords even when hywiki-mode is active."
  (hywiki-tests--preserve-hywiki-mode
    (let ((default-directory hywiki-directory))
      (hywiki-tests--insert "\"WikiWord\" \"WikiWord.org\"\n")
      (goto-char 2)
      (should (looking-at-p "WikiWord\" "))
      (hywiki-mode nil)
      (should-not (ibtype:test-p 'hywiki-existing-word))
      (hywiki-mode :all)
      (should (ibtype:test-p 'hywiki-existing-word))
      (goto-char 13)
      ;; Verify that using the org extension selects the WikiWord.
      (should (looking-at-p "WikiWord\\.org\""))
      (should (ibtype:test-p 'pathname)))))

(ert-deftest hywiki-tests--nonexistent-wikiword-with-section-should-create-wikiword ()
  "Verify action-key on a new WikiWord#section creates proper page filename."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiword "WikiWd")
	   (section "#section")
	   (wikifile (expand-file-name
		      (concat wikiword hywiki-file-extension)
		      hywiki-directory)))
      (unwind-protect
	  (progn
	    (hywiki-tests--insert (concat wikiword section))
	    (goto-char 4)
            (condition-case ()
	        (progn (action-key)
	               (sit-for 0.01))
              (error nil))
	    (should-not (file-exists-p (expand-file-name
					(concat wikiword
                                                hywiki-file-extension
                                                section)
					hywiki-directory)))
	    (should (file-exists-p wikifile)))
	(hy-delete-file-and-buffer wikifile)))))

(ert-deftest hywiki-tests--verify-removal-of-delimiter-updates-face ()
  "Verify WikiWord highlight face change when adding/removing a delimiter."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hi-page (cdr (hywiki-add-page "Hi"))))
      (unwind-protect
	  (dolist (testcase
		   '((("\"Hi#a b c\"" . "Hi#a b c") (p3 . "Hi#a b c")
		      (p11) (-1) (p3 . "Hi#a") (p10) ("\" ") (p3 . "Hi#a b c"))
                     (("(Hi#s n)" . "Hi#s n") (-1) (p3 . "Hi#s") (p8) (")" . "Hi#s n"))))
	    (erase-buffer)
            (hywiki-tests--run-test-case testcase))
	(hy-delete-file-and-buffer hi-page)))))

(ert-deftest hywiki-tests--wikiword-yanked-with-extra-words ()
  "Verify that a yanked in WikiWord highlights properly."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHi (cdr (hywiki-add-page "Hi")))
           (wikiHo (cdr (hywiki-add-page "Ho"))))
      (unwind-protect
          (progn
            ;; Left part of WikiWord yanked in.
            (hywiki-tests--insert "i#s")
            (goto-char 1)
            (let ((kill-ring (list "H"))
                  interprogram-paste-function)
              (yank))
            (hywiki-tests--verify-hywiki-word "Hi#s^" "Hi#s")

            ;; Right part of WikiWord yanked in.
	    (erase-buffer)
            (hywiki-tests--insert "H")
            (let ((kill-ring (list "i#s"))
                  interprogram-paste-function)
              (yank))
            (goto-char 2)
            (hywiki-tests--verify-hywiki-word "H^i#s" "Hi#s")

            ;; Non WikiWords in front of WikiWord.
	    (erase-buffer)
            (let ((kill-ring (list "a b Hi#c"))
                  interprogram-paste-function)
              (yank))
            (goto-char 1)
            (hywiki-tests--verify-hywiki-word "^a b Hi#c" nil)
            (goto-char 6)
            (hywiki-tests--verify-hywiki-word "a b H^i#c" "Hi#c")

            ;; Non WikiWords after WikiWord.
	    (erase-buffer)
            (let ((kill-ring (list "Hi#a b c"))
                  interprogram-paste-function)
              (yank))
            (goto-char 2)
            (hywiki-tests--verify-hywiki-word "H^i#a b c" "Hi#a")

            ;; Multiple WikiWords with non WikiWords.
	    (erase-buffer)
            (let ((kill-ring (list "a Hi#b c Ho#d e"))
                  interprogram-paste-function)
              (yank))
            (goto-char 4)
            (hywiki-tests--verify-hywiki-word "a H^i#b c Ho#d e" "Hi#b")
            (goto-char 11)
            (hywiki-tests--verify-hywiki-word "a Hi#b c H^o#d e" "Ho#d"))
        (hy-delete-files-and-buffers (list wikiHi wikiHo))))))

(ert-deftest hywiki-tests--create-wikiword-file-highlights-wikiword ()
  "Verify creating a WikiWord-file highlights the WikiWord in another file."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHi (cdr (hywiki-add-page "Hi")))
           wikiHo)
      (unwind-protect
          (progn
            (with-current-buffer (find-file wikiHi)
              (hywiki-tests--insert "Ho")
              (hypb:save-buffer-silently)
              (setq wikiHo (cdr (hywiki-add-page "Ho")))
              (goto-char 2)
              (hywiki-tests--verify-hywiki-word "Ho" "Ho")))
        (hy-delete-files-and-buffers (list wikiHi wikiHo))))))

(ert-deftest hywiki-tests--maybe-highlight-page-names ()
  "Verify `hywiki-maybe-highlight-references'.
Start and stop point of all highlighted regions in the buffer, as
computed by `hywiki-tests--hywiki-face-regions', are compared to the
expected result."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiword-file (cdr (hywiki-add-page "WiWo")))
	   input
	   overlay-regions)
      (unwind-protect
          (dolist (v `(("WiWo" . ((1 . 5)))
                       ("WiWo text" . ((1 . 5)))
                       ("WiWo WiWo" . ((1 . 5) (6 . 10)))
                       ("WiWo text WiWo" . ((1 . 5) (11 . 15)))
                       ("\"WiWo\"" . ((2 . 6)))
                       ("\"WiWo text\"" . ((2 . 6)))
                       ;; Failing tests below.
                       ("\"WiWo WiWo\"" . ((2 . 6) (7 . 11)))
                       ("\"WiWo text WiWo\"" . ((2 . 6) (12 . 16)))
                       ("\"WiWo WiWo WiWo\"" . ((2 . 6) (7 . 11) (12 . 16)))))
            (setq input (car v)
                  overlay-regions (cdr v))
            (erase-buffer)
            (hywiki-tests--insert input)
	    (hywiki-maybe-highlight-references (point-min) (point-max))
	    ;; Verify Overlays
            (ert-info ((format "Text '%s' => Expected overlays '%s'" input overlay-regions))
              (should (equal (hywiki-tests--hywiki-face-regions) overlay-regions)))
	    (erase-buffer))
        ;; Unwind
        (hy-delete-file-and-buffer wikiword-file)))))

(ert-deftest hywiki-tests--consult-grep ()
  "Verify `hywiki-consult-grep' calls `hsys-consult-grep'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-consult-flag nil))
      ;; No path list
      (mocklet (((hsys-consult-grep "--include *.org" "--glob *.org" "regexp" 0 (list hywiki-directory) "prompt") => "match"))
        (should (string= (hywiki-consult-grep "regexp" 0 nil "prompt") "match")))
      ;; Path list
      (mocklet (((hsys-consult-grep "--include *.org" "--glob *.org" "regexp" 0 '("path") "prompt") => "match"))
        (should (string= (hywiki-consult-grep "regexp" 0 '("path") "prompt") "match")))
      ;; No Prompt, max-matches = 0
      (mocklet (((hsys-consult-grep "--include *.org" "--glob *.org" "regexp" 0 '("path") "Grep HyWiki dir headlines") => "match"))
        (should (string= (hywiki-consult-grep "regexp" 0 '("path")) "match")))
      ;; No Prompt, max-matches != 0
      (mocklet (((hsys-consult-grep "--include *.org" "--glob *.org" "regexp" 1 '("path") "Grep HyWiki dir") => "match"))
        (should (string= (hywiki-consult-grep "regexp" 1 '("path")) "match"))))))

(ert-deftest hywiki-tests--hywiki-help ()
  "Verify `hywiki-help'."
  (mocklet (((hkey-actions) => t)
            ((hkey-help) => "hkey-help"))
    (should (string= (hywiki-help) "hkey-help")))
  (let ((help-bn "*Help: HyWikiWords*"))
    (unwind-protect
        (progn
          (when (get-buffer help-bn)
            (kill-buffer help-bn))
          (mocklet (((hkey-actions) => nil)
                    (hkey-help not-called))
            (hywiki-help)
            (should (get-buffer help-bn))
            (with-current-buffer help-bn
              (should (string-prefix-p "On a HyWikiWord" (buffer-string))))))
      (kill-buffer help-bn))))

(ert-deftest hywiki-tests--add-path-link-v2 ()
  "Verify path links."
  (hywiki-tests--preserve-hywiki-mode
    (let ((wikiHi (cdr (hywiki-add-page "Hi")))
          (wikiHo (cdr (hywiki-add-page "Ho"))))
      (unwind-protect
          (progn
            (hywiki-mode :all)
            (with-current-buffer (find-file wikiHo)
              (hywiki-tests--insert "123"))
            (with-current-buffer (find-file wikiHi)
              (hywiki-add-path-link "HoRef" wikiHo 3)
              (should (string= (concat (file-name-nondirectory wikiHo) ":L1:C2")
			       (cdr (hywiki-get-referent "HoRef"))))))
        (hywiki-tests--kill-empty-wiki-buffer wikiHi)
        (hy-delete-file-and-buffer wikiHo)))))

(ert-deftest hywiki-test--hywiki-mode ()
  "Verify activating local and global `hywiki-mode'."
  (hywiki-tests--preserve-hywiki-mode
    (should (eq nil (hywiki-mode 0)))
    (should (eq nil (hywiki-mode -1)))
    (should (eq nil (hywiki-mode nil)))
    (should (eq :pages (hywiki-mode 2)))
    (should (eq :all (hywiki-mode 1)))
    (should (eq :all (hywiki-mode t)))
    (should (eq :all (hywiki-mode :all)))

    ;; Toggle
    (should (eq nil (call-interactively #'hywiki-mode)))
    (should (eq :all (call-interactively #'hywiki-mode)))
    (should (eq nil (hywiki-mode 'toggle)))
    (should (eq :all (hywiki-mode 'toggle)))))

(ert-deftest hywiki-tests--interactive-hywiki-mode-toggles ()
  "Verify `hywiki-mode' called interactively toggles mode."
  (hywiki-tests--preserve-hywiki-mode
    (should hywiki-mode)
    ;; Toggle
    (call-interactively #'hywiki-mode)
    (should-not hywiki-mode)
    (call-interactively #'hywiki-mode)
    (should hywiki-mode)))

(ert-deftest hywiki-tests--directory-dired-edit ()
  "Verify Dired is activated."
  (hywiki-tests--preserve-hywiki-mode
    (let* ((wikiHi (cdr (hywiki-add-page "Hi")))
           (action-key-modeline-buffer-id-function nil)) ; Avoid treemacs.
      (unwind-protect
          (progn
            (hywiki-directory-edit)
            (should (equal 'dired-mode major-mode))
            (should (string= default-directory (file-name-as-directory hywiki-directory))))
        (hy-delete-files-and-buffers (list wikiHi))))))

(ert-deftest hywiki-tests--tags-view ()
  "Verify `hywiki-tag-view' calls `org-tags-view' and sets up `org-redo-cmd'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--insert "1\n2\n3\n4\n5\n")
    (goto-char 1)
    (let ((bn (buffer-name)))
      (mocklet (((org-tags-view nil "match") => t))
        (hywiki-tags-view nil "match" bn)
        (should (equal (get-text-property 1 'org-redo-cmd)
                       (list #'hywiki-tags-view nil nil bn)))
        (should (= (line-number-at-pos) 3)))

      ;; todo-only
      (erase-buffer)
      (hywiki-tests--insert "1\n2\n3\n4\n5\n")
      (goto-char 1)
      (mocklet (((org-tags-view t "match") => t))
        (hywiki-tags-view t "match" bn)
        (should (equal (get-text-property 1 'org-redo-cmd)
		       (list #'hywiki-tags-view t nil bn)))
        (should (= (line-number-at-pos) 3))))))

(defun hywiki-display-hywiki-test (wikiword value)
  "Test helper for display-referent-type."
  (format "%s:%s" wikiword value))

(ert-deftest hywiki-tests--display-referent-type ()
  "Verify `hywiki-display-referent-type'.
See helper `hywiki-display-hywiki-test' above for verifying display call."
  (hywiki-tests--preserve-hywiki-mode
    (insert "WikiWord")
    (goto-char 4)

    (ert-info ("Error cases")
      (let ((err (should-error (hywiki-display-referent-type "WikiWord" (cons "unknown-type" 'value)) :type 'error)))
        (should (string-match-p "Referent type must be a symbol" (cadr err))))
      (let ((err (should-error (hywiki-display-referent-type "WikiWord" (cons 'unknown-type 'value)) :type 'error)))
        (should (string-match-p "No hywiki-display function for referent type .unknown-type." (cadr err)))))

    (ert-info ("Display hywiki-test with Value")
      (hattr:clear 'hbut:current)
      (should (string= "WikiWord:Value" (hywiki-display-referent-type "WikiWord" (cons 'hywiki-test 'Value))))
      (should (string= "hywiki-test" (hattr:get 'hbut:current 'referent-type)))
      (should (equal 'Value (hattr:get 'hbut:current 'referent-value))))))

(ert-deftest hywiki-tests--create-referent ()
  "Verify `hywiki-create-referent'."
  (let* ((hywiki-directory (file-name-as-directory (make-temp-file "hywiki" t))))
    (unwind-protect
	(progn
          (mocklet ((hui:menu-act => nil)
		    ((hywiki-get-referent "WikiWord") => '(referent)))
            (should (equal '(referent) (hywiki-create-referent "WikiWord")))
            (ert-with-message-capture cap
              (should (hywiki-create-referent "WikiWord" t))
              (string-match-p "HyWikiWord .WikiWord. referent: (referent)" cap))
            (mocklet ((hywiki-word-read-new => "WikiWord"))
              (should (equal '(referent) (hywiki-create-referent nil)))))
          (mocklet ((hui:menu-act => nil)
		    ((hywiki-get-referent "WikiWord") => nil))
            (let ((err (should-error (hywiki-create-referent "WikiWord") :type 'user-error)))
              (should (string-match-p "Referent creation failed: .WikiWord.; ensure HyWikiWord is capitalized and all alpha" (cadr err))))))
    (hywiki-tests--delete-hywiki-dir-and-buffer hywiki-directory))))

(ert-deftest hywiki-tests--find-page ()
  "Verify `hywiki-find-page' runs hook and calls `hywiki-display-page'."
  (let* (run-hook (hook (lambda () (setq run-hook t))))
    (unwind-protect
        (mocklet (((hywiki-display-page "WikiWord") => "WikiWord"))
          (with-temp-buffer
            (add-hook 'hywiki-find-page-hook hook)
            (should (string= "WikiWord" (hywiki-find-page "WikiWord"))))
          (should run-hook))
      (remove-hook 'hywiki-find-page-hook hook))))

(ert-deftest hywiki-tests--get-page/wikiword-list ()
  "Verify `hywiki-get-page-list' and `hywiki-get-wikiword-list'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-add-find "WikiPage")
    (should (equal '("WikiWord") (hywiki-get-page-list)))
    (should (set:equal '("WikiPage" "WikiWord") (hywiki-get-wikiword-list)))))

(ert-deftest hywiki-tests--org-link-store ()
  "Verify storing org links with `hywiki-org-link-store'."
  (hywiki-tests--preserve-hywiki-mode
    (insert "WikiWord\n")
    (goto-char 3)
    (let ((hywiki-org-link-type-required t))
      (mocklet (((org-link-store-props
                  :type hywiki-org-link-type
                  :link (concat hywiki-org-link-type ":WikiWord")
                  :description "WikiWord")))
        (hywiki-org-link-store)))
    (let (hywiki-org-link-type-required)
      (mocklet (((org-link-store-props
                  :type hywiki-org-link-type
                  :link "WikiWord"
                  :description "WikiWord")))
        (hywiki-org-link-store)))))

(ert-deftest hywiki-tests--get-buttonize-characters ()
  "Verify `hywiki-get-buttonize-characters'."
  (should (string= "!&'+,./;=?@\\^`|~" (hywiki-get-buttonize-characters))))

(ert-deftest hywiki-tests--non-hook-context-p ()
  "Verify `hywiki-non-hook-context-p'."
  (ert-info ("General case")
    (should-not (hywiki-non-hook-context-p)))
  (ert-info ("Minibuffer active and selected")
    (mocklet ((minibuffer-window-active-p => t))
      (should (hywiki-non-hook-context-p))))
  ;; (ert-info ("Minibuffer active and debugging")
  ;;   (let ((edebug-active t))
  ;;     (mocklet ((active-minibuffer-window => t))
  ;;       (should (hywiki-non-hook-context-p)))))
  (with-temp-buffer
    (insert "\"string\"")
    (goto-char 3)
    (ert-info ("Fundamental-mode")
      (fundamental-mode)
      (should-not (hywiki-non-hook-context-p)))
    (ert-info ("Prog-mode and point in a string")
      (python-mode)
      (should-not (hywiki-non-hook-context-p)))
    (ert-info ("Highlight all in prog-mode, match current mode")
      (let ((hywiki-highlight-all-in-prog-modes '(python-mode)))
        (should-not (hywiki-non-hook-context-p))))
    (ert-info ("Prog-mode outside string")
      (goto-char 1)
      (should (hywiki-non-hook-context-p)))))

(ert-deftest hywiki-tests--create-page ()
  "Verify `hywiki-create-page'."
  (mocklet (((hywiki-add-page "WikiWord" t) => '(page . "WikiWord.org")))
    (should (string= "WikiWord.org" (hywiki-create-page "WikiWord")))
    (should (string= "WikiWord.org" (hywiki-create-page "WikiWord" t)))
    (mocklet (((hywiki-word-read-new "Create/Edit HyWikiWord: ") => "WikiWord"))
      (should (string= "WikiWord.org" (hywiki-create-page nil)))
      (unless noninteractive ;FIXME: Disabled in batch - called-interactively-p issue?
        (should (string= "WikiWord.org" (call-interactively #'hywiki-create-page))))))

  ;; Error case - WikiWord is not created
  (mocklet (((hywiki-add-page "wikiword" t) => nil))
    (should-not (hywiki-create-page "wikiword"))
    (let ((err (should-error (hywiki-create-page "wikiword" t) :type 'error)))
      (should (string-match-p "(hywiki-create-page): Invalid HyWikiWord: .wikiword.; must be capitalized, all alpha" (cadr err))))))

(ert-deftest hywiki-tests--word-create ()
  "Verify `hywiki-word-create'."
  (mocklet (((hywiki-create-referent "WikiWord" t) => 'referent)
            (hywiki-create-page not-called))
    (let ((hywiki-referent-prompt-flag t))
      (should (equal 'referent (hywiki-word-create "WikiWord")))
      (should (equal 'referent (hywiki-word-create "WikiWord" t))))
    (let (hywiki-referent-prompt-flag)
      (should (equal 'referent (hywiki-word-create "WikiWord" t)))))
  (mocklet ((hywiki-create-referent not-called)
            ((hywiki-create-page "WikiWord" t) => 'page))
    (let (hywiki-referent-prompt-flag)
      (should (equal 'page (hywiki-word-create "WikiWord"))))))

(ert-deftest hywiki-tests--get-page-headings ()
  "Verify headings are found."
  (hywiki-tests--preserve-hywiki-mode
    (with-current-buffer (find-file wiki-page)
      (insert "\
* Header
** SubHeader
*** SubSubHeader
")
      (hypb:save-buffer-silently))
    (should (set:equal '("Header" "SubHeader" "SubSubHeader")
                       (hywiki-get-page-headings wiki-page)))))

(ert-deftest hywiki-tests--get-references-at-al ()
  "Verify `hywiki-get-references' and `hywiki-get-reference-positions'."
  (hywiki-tests--preserve-hywiki-mode
    (hywiki-tests--insert "WikiWord")
    (should (hywiki-get-references))
    (should (hywiki-get-references (point-min) (point-max)))
    (should (equal (list (cons 1 9))
                   (hywiki-get-reference-positions)))
    (should (equal (list (cons 1 9))
                   (hywiki-get-reference-positions (point-min) (point-max))))))

(defun hywiki-tests--remove-keyword-args (lst)
  "Return LST with keyworded args removed."
  (let ((result nil)
        (skip nil))
    (dolist (item lst result)
      (cond
       (skip (setq skip nil))
       ((keywordp item) (setq skip t))
       (t (push item result))))
    (nreverse result)))

(ert-deftest hywiki-tests--completion-at-point ()
  "Verify `hywiki-completion-at-point' returns proper completion candidates."
  (hywiki-tests--preserve-hywiki-mode
    (ert-info ("Nothing to complete")
      (should-not (hywiki-completion-at-point)))
    (ert-info ("String 'ab' can't be completed")
      (insert "ab")
      (should-not (hywiki-completion-at-point)))
    (ert-info ("Word 'Wi' can be completed")
      (erase-buffer)
      (insert "Wi")
      (should (equal (list 1 3 '("WikiWord"))
                     (hywiki-tests--remove-keyword-args (hywiki-completion-at-point)))))
    (ert-info ("Word is extended to 'Wixx' so it can't be completed")
      (insert "xx")
      (should-not (hywiki-completion-at-point)))
    (save-excursion
      (with-current-buffer (find-file wiki-page)
        (insert "\
* Header
** SubHeader
*** SubSubHeader
")
        (hypb:save-buffer-silently)))
    (ert-info ("Word 'Wixx' can't be completed, no headers are returned")
      (should-not (hywiki-completion-at-point)))
    (ert-info ("Word 'Wiki' can be completed so headers are returned")
      (erase-buffer)
      (insert "Wiki")
      (should (equal (list 1 5 '("WikiWord" "WikiWord#Header"
                                 "WikiWord#SubHeader" "WikiWord#SubSubHeader"))
                     (hywiki-tests--remove-keyword-args (hywiki-completion-at-point)))))))

(ert-deftest hywiki-tests--verify-hook-functions ()
  "Verify that the hook functions are set and torn down."
  (cl-flet* ((hooks-exist: (info)
               (ert-info ((format "Hywiki-mode %s - %s" hywiki-mode info))
                 (should (memq 'hywiki-word-store-around-point pre-command-hook))
                 (should (memq 'hywiki-word-highlight-post-self-insert post-self-insert-hook))
                 (should (memq 'hywiki-word-highlight-post-command post-command-hook))))
             (hooks-removed: (info)
               (ert-info ((format "Hywiki-mode %s - %s" hywiki-mode info))
                 (should-not (memq 'hywiki-word-store-around-point pre-command-hook))
                 (should-not (memq 'hywiki-word-highlight-post-self-insert post-self-insert-hook))
                 (should-not (memq 'hywiki-word-highlight-post-command post-command-hook)))))
    (hywiki-tests--preserve-hywiki-mode
      (hooks-exist: "In temp buffer")
      (save-excursion
        (with-current-buffer (find-file-noselect wiki-page)
          (hooks-exist: "In wiki-page")))
      (hywiki-mode :pages)
      (hooks-removed: "In temp buffer")
      (save-excursion
        (with-current-buffer (find-file-noselect wiki-page)
          (hooks-exist: "In wiki-page")))
      (hywiki-mode nil)
      (hooks-removed: "In temp buffer")
      (save-excursion
        (with-current-buffer (find-file-noselect wiki-page)
          (hooks-removed: "In wiki-page"))))))

(ert-deftest hywiki-tests--org-link-with-wikiword-in-filename ()
  "Verify Action Key on an Org link HyWikiWord filename activates org-link."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (org-mode)
      (hywiki-tests--insert "[[file:WikiWord.org][Description]]")
      (font-lock-ensure)
      (search-backward "WikiWord")
      (should (eq (org-element-type (org-element-context)) 'link))
      (should (eq (caar (hkey-actions)) 'smart-org)))))

(ert-deftest hywiki-tests--org-link-with-wikiword-in-description ()
  "Verify Action Key on an Org link descrip. HyWikiWord activates the wikiword."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (org-mode)
      (hywiki-tests--insert "[[file:WikiWord.org][WikiWord Description]]")
      ;; (font-lock-ensure)
      (search-backward "WikiWord")
      (should (eq (org-element-type (org-element-context)) 'link))
      (should (ibtype:test-p 'hywiki-existing-word)))))

(ert-deftest hywiki-tests--org-in-buffer-completion ()
  "Verify org in buffer completion works with `hywiki-mode'."
  (hywiki-tests--preserve-hywiki-mode
    (let ((hsys-org-enable-smart-keys t))
      (org-mode)
      (hywiki-tests--insert "* Header\n\n[[*")
      (execute-kbd-macro (kbd "TAB"))
      (save-excursion
        (beginning-of-line)
        (should (looking-at-p (regexp-quote "[[*Header")))))))

(ert-deftest hywiki-tests--potential-buffer-p ()
  "Verify include and exclude mode treatment in `hywiki-potential-buffer-p'.
Verifies the behavior controlled by the variables
`hypb:include-major-modes' and `hypb:exclude-major-modes'."
  (cl-letf (((symbol-function 'minibufferp)
             (lambda (&optional _buffer _live) t)))
    (should-not (hywiki-potential-buffer-p)))
  (with-temp-buffer
    ;; Regular major-mode
    (python-mode)
    (should (hywiki-potential-buffer-p))
    (let ((hypb:include-major-modes '(text-mode))
          (hypb:exclude-major-modes '(python-mode)))
      (should-not (hywiki-potential-buffer-p))
      (let ((hypb:include-major-modes '(python-mode)))
        (should (hywiki-potential-buffer-p))))
    ;; Special major-mode
    (dired-mode)
    (should-not (hywiki-potential-buffer-p))
    (let ((hypb:include-major-modes '(dired-mode)))
      (should (hywiki-potential-buffer-p)))))

(ert-deftest hywiki-tests--bug-81594-file ()
  "Ensure fix for bug#81594 that scrolled window when typing a HyWikiWord."
  ;; We can't use `hywiki-tests--preserve-hywiki-mode' since the
  ;; `hywiki-directory' must be empty.
  (skip-unless (not noninteractive))
  (let* ((prior-hywiki-mode hywiki-mode)
         (hywiki-directory (make-temp-file "hywiki" t))
         (file (make-temp-file "hypb")))
    (unwind-protect
        (progn
          (hywiki-mode :all)
          (find-file file)
          (let ((start (window-start)))
            (hywiki-tests--insert "\n\n\nC")
            (hywiki-tests--command-execute #'self-insert-command 1 ?i)
            (should (= start (window-start)))))
      (hywiki-mode prior-hywiki-mode)
      (hy-delete-file-and-buffer file)
      (hy-delete-dir-and-buffer hywiki-directory))))

(ert-deftest hywiki-tests--bug-81594-buffer ()
  "Ensure fix for bug#81594 that scrolled window when typing a HyWikiWord."
  ;; We can't use `hywiki-tests--preserve-hywiki-mode' since the
  ;; `hywiki-directory' must be empty.
  (skip-unless (not noninteractive))
  (let* ((prior-hywiki-mode hywiki-mode)
         (hywiki-directory (make-temp-file "hywiki" t)))
    (unwind-protect
        (progn
          (hywiki-mode :all)
          (with-temp-buffer
            (set-window-buffer (selected-window) (current-buffer))
            (let ((start (window-start)))
              (sit-for 0)
              (hywiki-tests--insert "\n\n\nC")
              (hywiki-tests--command-execute #'self-insert-command 1 ?i)
              (sit-for 0)
              (should (= start (window-start)))))))
      (hywiki-mode prior-hywiki-mode)
      (hy-delete-dir-and-buffer hywiki-directory)))

(provide 'hywiki-tests)

;; This file can't be byte-compiled without the `el-mock' package
;; which is not a dependency of Hyperbole.
;;
;; Local Variables:
;; no-byte-compile: t
;; End:

;;; hywiki-tests.el ends here
