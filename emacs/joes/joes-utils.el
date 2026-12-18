;;; joes-utils.el --- Collection of useful functions  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Joe Köhler

;; Author: Joe Köhler <joe.fb.kohler@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.	 See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.	 If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; 

;;; Code:

(require 'dom)
(require 'color)
(require 'xref)
(require 'grep)

(defun joes-add-to-color (color-name rgb)
	"Add RGB value to COLOR-NAME."
	(declare-function color-rgb-to-hex "color")
	(let ((old-rgb (color-name-to-rgb color-name)))
		(color-rgb-to-hex
			(+ (nth 0 old-rgb) (nth 0 rgb))
			(+ (nth 1 old-rgb) (nth 1 rgb))
			(+ (nth 2 old-rgb) (nth 2 rgb)))))

(defun joes-header-has-c++-implementation (file-name)
	"Find if c++ source file with FILE-NAME in sibling folders exists."
	(or (joes-search-file-regex-upward
			(concat (file-name-nondirectory
						(file-name-sans-extension file-name))
				".cpp") 2 t)
		(joes-search-file-regex-upward
			(concat (file-name-nondirectory
						(file-name-sans-extension file-name))
				".cc") 2 t)))

(defun joes-blink-minibuffer (&optional time)
	"Blink the minibuffer for a set TIME."
	(unless time (setq time 0.1))
	(invert-face 'mode-line)
	(run-with-timer time nil #'invert-face 'mode-line))

(defun joes-create-scratch-buffer ()
	"Create a new scratch buffer if one does not exist."
	(interactive)
	(switch-to-buffer (get-buffer-create "*scratch*"))
	(lisp-interaction-mode))

(defun joes-buffer-indentation-offset ()
	"Find the indentation offset based on first indetation found."
	(save-excursion
		(goto-char (point-min))
		(if (search-forward-regexp "^\t+[^[:blank:]]" nil t)
			(current-indentation)
			(if (search-forward-regexp "^\s+[^[:blank:]]" nil t)
				(current-indentation)
				tab-width))))

(defun joes-search-file-regex-upward (file-regexp &optional depth recursive)
	"Find FILE-REGEXP moving up folders up to DEPTH.  RECURSIVE."
	(let ((num 0) (file-path "") (cur-path ".")
			 (depth (or depth 2))
			 (recursive (number-to-string (if recursive (+ depth 1) 1))))
		(while (< num depth)
			(setq file-path (shell-command-to-string (concat "find " cur-path " -maxdepth " recursive " -name \"" file-regexp "\"")))
			(setq cur-path (concat "../" cur-path))
			(setq num (1+ num))
			(when (not (string= file-path ""))
				(setq num 999999)))
		(when (not (string= file-path ""))
			(file-truename file-path))))

(defun joes-indent-or-complete ()
	"Try to indent.	 If line is already indented, invoke `completion-at-point'."
	(interactive)
	(if mark-active
		(indent-for-tab-command)
		(let ((initial-indentation (current-indentation))
				 (initial-position (point)))
			(indent-for-tab-command)
			(when (and
					  (eq initial-position (point))
					  (eq initial-indentation (current-indentation)))
				(completion-at-point)
				))))

(defun joes-utils-toggle-eldoc ()
	"Toggle ELDOC window."
	(interactive)
	(let ((eldoc-window (get-buffer-window (eldoc-doc-buffer))))
		(if eldoc-window
			(quit-window nil eldoc-window)
			(save-selected-window
				(switch-to-buffer-other-window
					(eldoc-doc-buffer))))))

(defun joes-multi-replace-regexp-in-string (replace-pairs string)
	"Replace in STRING all keys by the values in REPLACE-PAIRS."
	(seq-reduce
		(lambda (string replace-pair)
			(replace-regexp-in-string
				(concat (car replace-pair) "+")
				(cdr replace-pair)
				string
				t))
		replace-pairs
		string))

(defun joes-toggle-window-split ()
	"Toggle two windows from vertical to horizontal split and vice versa."
	(interactive)
	(if (= (count-windows) 2)
		(let* ((this-win-buffer (window-buffer))
				  (next-win-buffer (window-buffer (next-window)))
				  (this-win-edges (window-edges (selected-window)))
				  (next-win-edges (window-edges (next-window)))
				  (this-win-2nd (not (and (<= (car this-win-edges)
											  (car next-win-edges))
										 (<= (cadr this-win-edges)
											 (cadr next-win-edges)))))
				  (splitter
					  (if (= (car this-win-edges)
							  (car (window-edges (next-window))))
						  'split-window-horizontally
						  'split-window-vertically)))
			(delete-other-windows)
			(let ((first-win (selected-window)))
				(funcall splitter)
				(if this-win-2nd (other-window 1))
				(set-window-buffer (selected-window) this-win-buffer)
				(set-window-buffer (next-window) next-win-buffer)
				(select-window first-win)
				(if this-win-2nd (other-window 1))))))

(defun joes-async-shell-command-to-string (callback command &rest args)
	"Execute shell command COMMAND asynchronously in the background.
Return the temporary output buffer which command is writing to
during execution.

When the command is finished, call CALLBACK with the resulting
output as a string.

ARGS are sent to the command."
	(let ((output-buffer (generate-new-buffer "*async-string*")))
		(set-process-sentinel
			(apply #'start-process "Shell" output-buffer command args)
			(lambda (process _)
				(when (memq (process-status process) '(exit signal))
					(let ((output-string
							  (with-current-buffer output-buffer
								  (buffer-substring-no-properties
									  (point-min)
									  (point-max)))))
						(funcall callback output-string)
						(kill-buffer output-buffer)))))))

(defun joes-utils-iterative-apropos ()
	"Asks iteratively for an apropos and run `xref-find-apropos' using it."
	(interactive)
	(let ((orig-buffer (current-buffer)))
		(switch-to-buffer-other-window xref-buffer-name)
		(condition-case _
			(progn
				(completing-read "Regexp I-apropos: "
					(lambda (input _ _)
						(when (> (length input) 2)
							(with-current-buffer orig-buffer
								(condition-case err
									(xref--find-xrefs input 'apropos input nil)
									(invalid-regexp nil)
									(user-error (message "%s" (error-message-string err))))
								(select-window (active-minibuffer-window))))
						nil))
				(switch-to-buffer xref-buffer-name))
			(quit (progn (quit-window (get-buffer-window xref-buffer-name))
					  (select-window (get-buffer-window orig-buffer)))))))

(defun joes-tabify-or-untabify ()
	"Check if using tab or spaces and enforce throught the file."
	(interactive)
	(if indent-tabs-mode
		(tabify (point-min) (point-max))
		(untabify (point-min) (point-max))))

(defun joes-org-cycle-or-complete ()
	"Try to cycle if in beggining of liine, else complete."
	(interactive)
	(if (eq (point) (line-beginning-position))
		(org-cycle)
		(joes-indent-or-complete)))

(defun joes-org-latex-preview-region (beg end)
	"Preview LaTeX fragments between BEG and END.
Meant for `gptel-post-response-functions'."
	(declare-function org-latex-preview "org")
	(when (and (derived-mode-p 'org-mode) (< beg end))
		(let ((transient-mark-mode t)
				 (select-active-regions nil))
			(save-mark-and-excursion
				(goto-char beg)
				(set-mark end)
				(org-latex-preview)))))

(defun joes-org-latex-preview-rescale (&rest _)
	"Resize LaTeX preview images to match the current `text-scale-mode' amount."
	(interactive)
	(defvar text-scale-mode-step)
	(when (derived-mode-p 'org-mode)
		(let ((scale (expt text-scale-mode-step
						   (or (bound-and-true-p text-scale-mode-amount) 0))))
			(dolist (ov (overlays-in (point-min) (point-max)))
				(when (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay)
					(overlay-put ov 'display
								 (cons 'image
									   (plist-put (copy-sequence (cdr (overlay-get ov 'display)))
												  :scale scale))))))))

(defun joes-compilation-buffer-async (callback buffer-name)
	"Call CALLBACK with compilation buffer BUFFER-NAME once it finishes.
Call this before starting the compilation command that writes into BUFFER-NAME."
	(let ((hook nil))
		(setq hook
			(lambda (buf _msg)
				(when (equal (buffer-name buf) buffer-name)
					(remove-hook 'compilation-finish-functions hook)
					(funcall callback buf))))
		(add-hook 'compilation-finish-functions hook)))

(defun joes-get-list-of-ddg-results(html-string)
	"Get a list of search results from HTML-STRING."
	(let* ((dom (with-temp-buffer
					(insert html-string)
					(libxml-parse-html-region (point-min) (point-max))))
			  (class-name "result__snippet")
			  matches)
		(dolist (link (dom-by-class dom class-name))
			(push (cons (concat "https:" (dom-attr link 'href)) (dom-texts link)) matches))
		(nreverse matches)))

(defun joes-limit-matches-text (items limit)
	"Return ITEMS as text: a total count header, then at most LIMIT entries.
LIMIT nil means no limit. The header always reports the total count."
	(let* ((total (length items))
			  (truncated (and limit (> total limit))))
		(format "Number of matches: %d%s\n%s"
			total
			(if truncated (format " (showing first %d)" limit) "")
			(mapconcat #'identity (if truncated (seq-take items limit) items) "\n"))))

(defun joes-rgrep-extract-matches (buffer &optional limit)
	"Return the number of matches in grep BUFFER, followed by the matching lines.
Matches are collected by iterating `compilation-next-error'. LIMIT caps the
number of lines returned; the count stays the total. LIMIT nil means no limit."
	(with-current-buffer buffer
		(let ((matches nil))
			(save-excursion
				(goto-char (point-min))
				(condition-case nil
					(while t
						(compilation-next-error 1)
						(push (buffer-substring-no-properties
								  (line-beginning-position) (line-end-position))
							matches))
					(error nil)))
			(joes-limit-matches-text (nreverse matches) limit))))

(defun joes-split-window-skip-leftmost (&optional window)
	"Avoid splitting WINDOW if it is leftmost window and not the only window."
	(let* ((window (or window (selected-window)))
			  (frame (window-frame window)))
		(unless (and (= (nth 0 (window-edges window)) 0)
					(> (length (window-list frame 'no-minibuf)) 1))
			(split-window-sensibly window))))

(defun joes-goto-symbol (symbol-name line-text line)
	"Move point to SYMBOL-NAME on the line whose trimmed text is LINE-TEXT.
LINE, when non-nil, selects one of several matching lines.	Signal a
`user-error' when the match is missing or ambiguous."
	(save-restriction
		(widen)
		(let* ((lines (vconcat (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n")))
				  (word (concat "\\_<" (regexp-quote symbol-name) "\\_>"))
				  (wanted (string-trim line-text))
				  (found (cl-loop for text across lines
							 for n from 1
							 when (and (string= (string-trim text) wanted)
									  (string-match-p word text))
							 collect n))
				  (chosen (if line (seq-filter (lambda (n) (= n line)) found) found)))
			(cond
				((and (null chosen) line)
					(user-error "No match on line %d. Matching lines: %s" line
						(if found (mapconcat #'number-to-string found ", ") "none")))
				((null chosen)
					(user-error "No line equal to line-text contains %s" symbol-name))
				((cdr chosen)
					(user-error "%s"
						(concat
							(format "Ambiguous: %d matches. Retry with line set to one of: %s\n\n"
								(length chosen) (mapconcat #'number-to-string chosen ", "))
							(mapconcat
								(lambda (n)
									(mapconcat
										(lambda (k)
											(format "%s%5d: %s" (if (= k n) ">" " ") k (aref lines (1- k))))
										(number-sequence (max 1 (- n 2)) (min (length lines) (+ n 2)))
										"\n"))
								(seq-take chosen 10) "\n\n")
							(when (> (length chosen) 10)
								(format "\n\n... %d more not shown" (- (length chosen) 10))))))
				(t
					(goto-char (point-min))
					(forward-line (1- (car chosen)))
					(re-search-forward word (line-end-position) t)
					(goto-char (match-beginning 0)))))))

(defun joes-xrefs-text (xref-func &optional limit)
	"Call XREF-FUNC and return the xrefs it displays as text.
One `file:line: summary' per line.	XREF-FUNC must display its results through
`xref-show-xrefs-function' or `xref-show-definitions-function'.
LIMIT caps the number of entries returned; the count stays the total.
LIMIT nil means no limit. Return \"No results.\" when XREF-FUNC displays none."
	(let* ((xrefs nil)
			  (capture
				  (lambda (fetcher _alist)
					  (setq xrefs (condition-case nil
									  (funcall fetcher)
									  (user-error nil)))))
				  (xref-show-xrefs-function capture)
				  (xref-show-definitions-function capture))
		(funcall xref-func)
		(if (null xrefs)
			"No results."
			(joes-limit-matches-text
				(mapcar
					(lambda (xref)
						(let ((location (xref-item-location xref)))
							(format "%s:%s: %s"
								(xref-location-group location)
								(or (xref-location-line location) "?")
								(string-trim (or (xref-item-summary xref) "")))))
					xrefs)
				limit))))

(defun joes-project-replace-regexp (regexp replacement glob)
	"Replace REGEXP with REPLACEMENT in project files matching GLOB.
Each changed file is saved.	 Files without an open buffer are opened
in the background and killed after saving, so no new buffer stays open."
	(interactive
		(let ((regexp (read-regexp "Replace regexp in project: ")))
			(list regexp
				(read-string "Replace with: ")
				(grep-read-files regexp))))
	(let* ((project (or (project-current t) (user-error "Not in a project")))
			  (name-regexps (mapcar #'wildcard-to-regexp (split-string glob nil t)))
			  (files (seq-filter
						 (lambda (file)
							 (seq-some (lambda (name-regexp)
										   (string-match-p name-regexp (file-name-nondirectory file)))
								 name-regexps))
						 (project-files project)))
			  (matched-files (and files
								 (seq-uniq
									 (mapcar (lambda (xref)
												 (xref-location-group (xref-item-location xref)))
										 (xref-matches-in-files regexp files)))))
			  (count 0))
		(dolist (file matched-files)
			(let* ((existing (find-buffer-visiting file))
					  (buffer (or existing (find-file-noselect file))))
				(with-current-buffer buffer
					(save-excursion
						(when (replace-regexp-in-region regexp replacement
								  (point-min) (point-max))
							(save-buffer)
							(setq count (1+ count)))))
				(unless existing
					(kill-buffer buffer))))
		(message "Replaced regexp in %d file(s)" count)))

(provide 'joes-utils)
;;; joes-utils.el ends here
