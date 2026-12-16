;;; joes-ai-edit-tool.el --- AI file edit tool and edit review -*- lexical-binding: t; -*-

;;; Commentary:
;;; Code:

(require 'gptel)
(require 'diff-mode)
(require 'xdg)
(require 'cl-lib)
(require 'seq)
(require 'project)
(require 'outline)
(require 'joes-ai-tools)

(declare-function joes-ai--sync-visiting-buffers "joes-ai-tools" (paths))
(declare-function joes-ai--planning-p "joes-ai-directives")

(defconst joes-ai--planning-write-error
	"Planning mode: writes are disabled; no files changed"
	"Error message signaled by write tools while planning mode is on.")

(gptel-make-tool
	:name "edit"
	:description "Edit one existing file by replacing whole lines."
	:category "filesystem-write"
	:function (lambda (file-path text-to-replace new-text)
				  (condition-case err
					  (let ((path (expand-file-name file-path)))
						  (unless (file-exists-p path)
							  (error "%s: file does not exist, use create_file" path))
						  (joes-ai--check-change path)
						  (joes-ai--record-base path)
						  (with-temp-buffer
							  (insert-file-contents path)
							  (setq-local buffer-file-coding-system last-coding-system-used)
							  (joes-ai--replace-text path text-to-replace new-text)
							  (joes-ai--guard-forbidden-forms path (buffer-string))
							  (write-region nil nil path nil 'silent))
						  (joes-ai--sync-visiting-buffers path)
						  (ignore-errors (joes-ai-show-edits))
						  "Edit applied and saved.")
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file_path"
					 :type string
					 :description "Absolute path of the existing file to edit.")
			  '(:name "text_to_replace"
				   :type string
				   :description "Exact existing text to replace, the text must match exactly once. Identation is not a factor. To insert, use nearby text as an anchor and repeat it in new_text. Empty only if the existing file is empty, to insert new_text. Must be composed of whole lines.")
			  '(:name "new_text"
				   :type string
				   :description "Replacement text. Empty to delete text_to_replace. Must be composed of whole lines.")))

(gptel-make-tool
	:name "create_file"
	:description "Create one new file with the given content. Fails if the file already exists."
	:category "filesystem-write"
	:function (lambda (file-path content)
				  (condition-case err
					  (let ((path (expand-file-name file-path)))
						  (when (file-exists-p path)
							  (error "%s: file already exists, use edit" path))
						  (joes-ai--check-change path)
						  (let ((content (or content "")))
							  (joes-ai--guard-forbidden-forms path content)
							  (joes-ai--record-base path)
							  (make-directory (file-name-directory path) t)
							  (write-region content nil path nil 'silent))
						  (joes-ai--sync-visiting-buffers path)
						  (ignore-errors (joes-ai-show-edits))
						  "File created and saved.")
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file_path"
					 :type string
					 :description "Absolute path of the file to create.")
			  '(:name "content"
				   :type string
				   :description "Full content of the new file. Empty to create an empty file.")))

(gptel-make-tool
	:name "delete_path"
	:description "Delete one existing file, or one directory with all its contents."
	:category "filesystem-write"
	:function (lambda (file-path)
				  (condition-case err
					  (let ((path (directory-file-name (expand-file-name file-path))))
						  (when (joes-ai--planning-p)
							  (error joes-ai--planning-write-error))
						  (unless (file-exists-p path)
							  (error "%s: file does not exist" path))
						  (if (not (file-directory-p path))
							  (progn
								  (joes-ai--check-change path)
								  (joes-ai--record-base path)
								  (delete-file path)
								  (joes-ai--sync-visiting-buffers path))
							  (let ((base-dir (expand-file-name (joes-ai-base-dir))))
								  (when (or (file-in-directory-p base-dir path)
											(file-in-directory-p path base-dir))
									  (error "Refusing to delete %s: it overlaps %s; no files changed"
										  path base-dir)))
							  (let ((files (directory-files-recursively path "")))
								  (mapc #'joes-ai--check-change files)
								  (joes-ai--record-base files)
								  (delete-directory path t)
								  (joes-ai--sync-visiting-buffers files)))
						  (ignore-errors (joes-ai-show-edits))
						  "File deleted.")
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file_path"
					 :type string
					 :description "Absolute path of the existing file or directory to delete.")))

(gptel-make-tool
	:name "move_path"
	:description "Move or rename one existing file, or one directory with all its contents. Fails if the destination already exists. Missing parent directories of the destination are created."
	:category "filesystem-write"
	:function (lambda (source-path destination-path)
				  (condition-case err
					  (let ((path (directory-file-name (expand-file-name source-path)))
							(dest (directory-file-name (expand-file-name destination-path)))
							(base-dir (expand-file-name (joes-ai-base-dir))))
						  (when (joes-ai--planning-p)
							  (error joes-ai--planning-write-error))
						  (unless (file-exists-p path)
							  (error "%s: file does not exist" path))
						  (when (file-exists-p dest)
							  (error "%s: destination already exists" dest))
						  (when (file-in-directory-p dest path)
							  (error "Refusing to move %s into itself: %s; no files changed" path dest))
						  (dolist (p (list path dest))
							  (when (or (file-in-directory-p base-dir p)
										(file-in-directory-p p base-dir))
								  (error "Refusing to move %s: it overlaps %s; no files changed" p base-dir)))
						  (let* ((sources (if (file-directory-p path)
											  (directory-files-recursively path "")
											  (list path)))
								 (targets (mapcar (lambda (file)
													  (concat dest (substring file (length path))))
												  sources)))
							  (mapc #'joes-ai--check-change (append sources targets))
							  (cl-mapc (lambda (source target)
										   (when (and (string-suffix-p ".el" target)
													  (not (string-suffix-p ".el" source)))
											   (joes-ai--guard-forbidden-forms target (joes-ai--file-text source))))
									   sources targets)
							  (joes-ai--record-base (append sources targets))
							  (make-directory (file-name-directory dest) t)
							  (rename-file path dest)
							  (cl-mapc (lambda (source target)
										   (with-demoted-errors "joes-ai: %S"
											   (when-let* ((buf (find-buffer-visiting source)))
												   (with-current-buffer buf
													   (set-visited-file-name target t t)))))
									   sources targets))
						  (ignore-errors (joes-ai-show-edits))
						  (format "Moved %s to %s." path dest))
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "source_path"
					 :type string
					 :description "Absolute path of the existing file or directory to move.")
			  '(:name "destination_path"
				   :type string
				   :description "Absolute new path of the file or directory. Must not exist.")))

;; -- Write and Path guards

(defun joes-ai--check-change (path)
	"Prepare PATH for an AI change, or signal an error.
Refuse PATH inside `joes-ai-base-dir', refuse all changes while planning is
on, save its modified visiting buffer, and check that PATH, or its nearest
existing parent directory, is writable."
	(when (joes-ai--planning-p)
		(error joes-ai--planning-write-error))
	(let ((dir (expand-file-name (joes-ai-base-dir))))
		(when (file-in-directory-p path dir)
			(error "Refusing to write inside %s: %s; no files changed" dir path)))
	(when-let* ((buf (find-buffer-visiting path)))
		(when (buffer-modified-p buf)
			(with-current-buffer buf
				(save-buffer))))
	(unless (if (file-exists-p path)
				(file-writable-p path)
				(let ((dir (file-name-directory (directory-file-name path))))
					(while (not (file-exists-p dir))
						(setq dir (file-name-directory (directory-file-name dir))))
					(and (file-directory-p dir) (file-writable-p dir))))
		(error "Not writable: %s; no files changed" path)))

;; -- Base copies

(defun joes-ai-base-dir ()
	"Return the directory holding the base copies of AI edited files.
Before the edit, create_file, or delete_file tools first change a file, they
copy the file to `<base-dir>/<absolute path>'."
	(expand-file-name "joes-ai/base/" (xdg-cache-home)))

(defun joes-ai--base-path (path)
	"Return the base copy of PATH, mirrored under `joes-ai-base-dir'."
	(concat (directory-file-name (joes-ai-base-dir)) (expand-file-name path)))

(defun joes-ai--base-target (base)
	"Return the real file path of the BASE copy."
	(substring base (length (directory-file-name (joes-ai-base-dir)))))

(defun joes-ai--file-text (file)
	"Return the raw contents of FILE, or \"\" if FILE does not exist."
	(if (file-exists-p file)
		(with-temp-buffer
			(insert-file-contents-literally file)
			(buffer-string))
		""))

(defun joes-ai--record-base (paths)
	"Create the base copy of each of PATHS that has none yet.
PATHS is a file path or a list of file paths.  The base copy is a copy of the
file, or an empty file if the file does not exist.	Existing base copies are
left alone."
	(dolist (path (ensure-list paths))
		(let ((base (joes-ai--base-path path)))
			(unless (file-exists-p base)
				(make-directory (file-name-directory base) t)
				(if (file-exists-p path)
					(copy-file path base nil t)
					(write-region "" nil base nil 'silent))))))

;; -- Tool Helpers

(defun joes-ai--replace-text (path old new)
	"Replace the unique occurrence of OLD with NEW in the current buffer.
An empty OLD inserts NEW, and is only allowed if the buffer is empty.
PATH is used in error messages."
	(let ((new (or new "")))
		(when (and (not (string-empty-p new))
				  (not (string-suffix-p "\n" new)))
			(setq new (concat new "\n")))
		(if (or (null old) (string-empty-p old))
			(if (> (buffer-size) 0)
				(error "%s: empty text_to_replace is only allowed for new or empty files" path)
				(insert new))
			(let* ((body (if (string-suffix-p "\n" old)
							 (substring old 0 -1)
							 old))
					  (lines (if (string-empty-p body)
								 '("")
								 (split-string body "\n")))
					  (regexp (concat "^"
								  (mapconcat
									  (lambda (line)
										  (let ((core (string-trim line "[ \t]+" "[ \t]+")))
											  (concat "[ \t]*" (regexp-quote core) "[ \t]*")))
									  lines "\n")
								  "$"))
					  (regions nil))
				(let ((case-fold-search nil))
					(save-excursion
						(goto-char (point-min))
						(while (and (< (point) (point-max))
								   (re-search-forward regexp nil t))
							(let ((beg (match-beginning 0))
									 (end (match-end 0)))
								(push (cons beg
										  (if (eq (char-after end) ?\n)
											  (1+ end)
											  end))
									regions)
								(goto-char (1+ beg))))))
				(setq regions (nreverse regions))
				(unless regions
					(error "%s: text_to_replace not found" path))
				(when (cdr regions)
					(error "%s: text_to_replace matches more than once, add surrounding lines to make it unique" path))
				(let ((region (car regions)))
					(delete-region (car region) (cdr region))
					(goto-char (car region))
					(insert new))))))

;; -- Forbidden-form guard

(defconst joes-ai--elisp-guard-forbidden-heads
	'(defmacro cl-defmacro eval-when-compile eval-and-compile cl-eval-when static-if load)
	"Heads of forms that define macros or run code at compile time.")

(defun joes-ai--guard-forbidden-forms (path content)
	"Signal an error if CONTENT changes a forbidden top-level form of PATH.
Only .el paths are checked.	 The baseline is the base copy of PATH, which
holds the content from before the pending edits, or PATH itself if there is
no base copy.  A form is forbidden if it, or any subform, has a head in
`joes-ai--elisp-guard-forbidden-heads'.	 The top-level forms containing a
forbidden form must match the baseline in count, order, and text.  A new
file's base copy is empty, so any forbidden form in it is refused."
	(when (string-suffix-p ".el" path)
		(let* ((base (joes-ai--base-path path))
				  (source (if (file-exists-p base) base path))
				  (baseline (if (file-exists-p source)
								(with-temp-buffer
									(insert-file-contents source)
									(buffer-string))
								"")))
			(cl-labels ((forbidden-p (form)
							(and (consp form)
								(or (memq (car form) joes-ai--elisp-guard-forbidden-heads)
									(let ((tail form)
											 (found nil))
										(while (and (consp tail) (not found))
											(setq found (forbidden-p (car tail))
												tail (cdr tail)))
										found))))
						   (forbidden-toplevel-forms (string)
							   (with-temp-buffer
								   (insert string)
								   (goto-char (point-min))
								   (let ((result nil))
									   (condition-case nil
										   (while t
											   (let ((form (read (current-buffer))))
												   (when (forbidden-p form)
													   (push (prin1-to-string form) result))))
										   (end-of-file nil))
									   (nreverse result)))))
				(unless (equal (forbidden-toplevel-forms baseline)
							(forbidden-toplevel-forms content))
					(error "Guard: %s changes a top-level form containing a forbidden form; no files changed"
						path))))))

;; -- Review commands

(defvar-keymap joes-ai-edits-mode-map
	:doc "Keymap for `joes-ai-edits-mode'.")

(define-minor-mode joes-ai-edits-mode
	"Minor mode for the AI edits diff buffer."
	:lighter " AI-Edits"
	:keymap joes-ai-edits-mode-map
	(when joes-ai-edits-mode
		(setq-local outline-minor-mode-cycle t)
		(outline-minor-mode 1)))

(defun joes-ai--edits-buffer-name (project)
	"Return the name of the buffer showing the diff of AI edited files.
The name is \"*AI Edits*\", followed by the name of PROJECT when it is non-nil."
	(if project
		(format "*AI Edits: %s*" (project-name project))
		"*AI Edits*"))

(defun joes-ai-show-edits ()
	"Show the diff of every base file against its current file.
Only files under the root of `joes-ai-project', or else of `project-current',
are shown.	Without a project, every file is shown.
A deleted file and a created file with similar content are shown as one
rename section.	 The section header names the new
path, followed by `rename from' and `rename to' lines, and the diff of the
original content against the renamed file, if they differ."
	(interactive)
	(defvar joes-ai-project)
	(let* ((project (or joes-ai-project (project-current)))
		   (root (when project (expand-file-name (project-root project))))
		   (dir (joes-ai-base-dir))
		   (paths (when (file-directory-p dir)
					  (seq-filter (lambda (path)
									  (or (not root) (file-in-directory-p path root)))
								  (mapcar #'joes-ai--base-target
										  (directory-files-recursively dir "")))))
		   (renames (joes-ai--pair-renames paths))
		   (buf (get-buffer-create (joes-ai--edits-buffer-name project))))
		(with-current-buffer buf
			(let ((inhibit-read-only t)
				  (hidden (save-excursion
							  (goto-char (point-min))
							  (let ((path nil)
									(keys nil))
								  (while (re-search-forward "^\\(diff \\|@@\\).*$" nil t)
									  (let* ((line (match-string-no-properties 0))
											 (key (if (string-prefix-p "diff " line)
													  (progn (setq path line) line)
													(concat path "\n" line))))
										  (when (outline-invisible-p (min (point-max) (line-beginning-position 2)))
											  (push key keys))))
								  keys))))
				(erase-buffer)
				(dolist (path paths)
					(let ((from (car (rassoc path renames))))
						(cond
							(from
								(insert "diff " path "\n"
									"rename from " from "\n"
									"rename to " path "\n"
									(or (joes-ai--file-diff (joes-ai--base-path from) path from path)
										"")))
							;; The source of a rename is shown in the section of its target.
							((assoc path renames))
							(t
								(when-let* ((text (joes-ai--file-diff (joes-ai--base-path path) path path path)))
									(insert "diff " path "\n" text))))))
				(diff-mode)
				(font-lock-mode 1)
				(read-only-mode 1)
				(joes-ai-edits-mode 1)
				(save-excursion
					(goto-char (point-min))
					(let ((path nil))
						(while (re-search-forward "^\\(diff \\|@@\\).*$" nil t)
							(let* ((line (match-string-no-properties 0))
								   (key (if (string-prefix-p "diff " line)
											(progn (setq path line) line)
										  (concat path "\n" line))))
								(when (member key hidden)
									(save-excursion
										(goto-char (match-beginning 0))
										(outline-hide-entry)))))))
				(setq joes-ai-project project)
				(goto-char (point-min))))
		(unless (get-buffer-window buf)
			(if (called-interactively-p 'interactive)
				(pop-to-buffer buf)
				(display-buffer buf)))))

(defun joes-ai-accept-all-edits ()
	"Accept the AI edits listed in the current edits buffer.
The base file of every path listed in the buffer is deleted, including the
source of each rename.	The edits buffer is killed."
	(interactive)
	(unless joes-ai-edits-mode
		(user-error "Not in an AI edits buffer"))
	(when (y-or-n-p (format "Accept AI edits listed in %s and delete their base files? "
						(buffer-name)))
		(let ((buf (current-buffer))
			  (paths nil))
			(save-excursion
				(goto-char (point-min))
				(while (re-search-forward "^\\(?:diff\\|rename from\\) \\(.+\\)$" nil t)
					(push (match-string 1) paths)))
			(dolist (path (delete-dups paths))
				(let ((base (joes-ai--base-path path)))
					(when (file-exists-p base)
						(delete-file base))))
			(delete-windows-on buf t)
			(kill-buffer buf)
			(message "AI edits accepted."))))

(defun joes-ai-reject-all-edits ()
	"Reject the AI edits listed in the current edits buffer.
Every path listed in the buffer, including the source of each rename, is
restored from its base copy.  A path with an empty base copy was created by
the AI, and is deleted.	 The base copies are deleted, visiting buffers are
reverted or killed, and the edits buffer is killed."
	(interactive)
	(unless joes-ai-edits-mode
		(user-error "Not in an AI edits buffer"))
	(when (y-or-n-p (format "Reject AI edits listed in %s and restore their files? "
						(buffer-name)))
		(let ((buf (current-buffer))
			  (paths nil))
			(save-excursion
				(goto-char (point-min))
				(while (re-search-forward "^\\(?:diff\\|rename from\\) \\(.+\\)$" nil t)
					(push (match-string-no-properties 1) paths)))
			(setq paths (delete-dups paths))
			(dolist (path paths)
				(let ((base (joes-ai--base-path path)))
					(when (file-exists-p base)
						(if (equal (joes-ai--file-text base) "")
							(when (file-exists-p path)
								(delete-file path))
							(make-directory (file-name-directory path) t)
							(copy-file base path t t))
						(delete-file base))))
			(joes-ai--sync-visiting-buffers paths)
			(delete-windows-on buf t)
			(kill-buffer buf)
			(message "AI edits rejected."))))

(defun joes-ai-revert-edit-hunk ()
	"Revert the AI edit hunk at point.
On a file header, every change of that file section is reverted.
Otherwise the hunk is reverse-applied with
`diff-revert-and-kill-hunk', and if the base copy is empty (the file was
created by the AI) and the file ends up empty, the file is deleted.	 The base
copy is discarded once its file is gone or matches it.	Signal an error if a
region is active.  The edits buffer is refreshed."
	(interactive)
	(unless (derived-mode-p 'diff-mode)
		(user-error "Not in an AI edits buffer"))
	(when (use-region-p)
		(user-error "Region revert is not supported; move point to a hunk and deactivate the region"))
	(if (joes-ai--file-header-p)
		(progn
			(dolist (path (joes-ai--section-paths))
				(let ((base (joes-ai--base-path path)))
					(unless (file-exists-p base)
						(user-error "No base copy for %s" path))
					(if (equal (joes-ai--file-text base) "")
						(when (file-exists-p path)
							(delete-file path))
						(make-directory (file-name-directory path) t)
						(copy-file base path t t))
					(delete-file base)
					(joes-ai--sync-visiting-buffers path)))
			(joes-ai-show-edits)
			(goto-char (point-min)))
		(let* ((line (line-number-at-pos))
			   (path (joes-ai--hunk-file-path))
			   (base (joes-ai--base-path path)))
			(unless (file-exists-p base)
				(user-error "No base copy for %s" path))
			(if (not (file-exists-p path))
				(progn
					(make-directory (file-name-directory path) t)
					(copy-file base path nil t)
					(ignore-errors (delete-file (joes-ai--base-path path))))
				(diff-revert-and-kill-hunk)
				(when (and (equal (joes-ai--file-text base) "")
						   (file-exists-p path)
						   (equal (joes-ai--file-text path) ""))
					(delete-file path))
				(when (or (not (file-exists-p path))
						  (equal (joes-ai--file-text base) (joes-ai--file-text path)))
					(ignore-errors (delete-file (joes-ai--base-path path)))))
			(when-let* ((buf (find-buffer-visiting path)))
				(with-current-buffer buf
					(if (file-exists-p path)
						(revert-buffer t t t)
						(set-buffer-modified-p nil)
						(kill-buffer buf))))
			(when-let* ((buf (find-buffer-visiting base)))
				(kill-buffer buf))
			(joes-ai-show-edits)
			(goto-char (point-min))
			(forward-line (1- line)))))

(defun joes-ai-accept-edit-hunk ()
	"Accept the AI edit hunk at point.
On a file header, every change of that file section is accepted.
Otherwise the hunk is applied to the base copy of
its file, then the edits buffer is refreshed."
	(interactive)
	(unless (derived-mode-p 'diff-mode)
		(user-error "Not in an AI edits buffer"))
	(if (joes-ai--file-header-p)
		(progn
			(dolist (path (joes-ai--section-paths))
				(let ((base (joes-ai--base-path path)))
					(when (file-exists-p base)
						(delete-file base))))
			(joes-ai-show-edits)
			(goto-char (point-min)))
		(let* ((line (line-number-at-pos))
			   (path (joes-ai--hunk-file-path))
			   (base (joes-ai--base-path path))
			   (hunk (save-excursion
					   (diff-beginning-of-hunk t)
					   (let ((beg (point)))
						   (buffer-substring-no-properties beg (diff-end-of-hunk))))))
			(unless (file-exists-p base)
				(user-error "No base copy for %s" path))
			(with-temp-buffer
				(insert (format "--- %s\n+++ %s\n" base base) hunk)
				(diff-mode)
				(goto-char (point-min))
				(forward-line 2)
				(let ((diff-advance-after-apply-hunk nil))
					(diff-apply-hunk)))
			(when-let* ((buf (find-buffer-visiting base)))
				(with-current-buffer buf
					(save-buffer)))
			(when (equal (joes-ai--file-text base) (joes-ai--file-text path))
				(ignore-errors (delete-file (joes-ai--base-path path))))
			(when-let* ((buf (find-buffer-visiting base)))
				(kill-buffer buf))
			(joes-ai-show-edits)
			(goto-char (point-min))
			(forward-line (1- line)))))

(defun joes-ai--similarity (a b)
	"Return the share of lines strings A and B have in common, from 0.0 to 1.0.
Lines are compared as a multiset, so order does not matter.	 The share is
taken over the longer of the two."
	(if (equal a b)
		1.0
		(let ((lines-a (split-string a "\n"))
			  (lines-b (split-string b "\n"))
			  (counts (make-hash-table :test #'equal))
			  (common 0))
			(dolist (line lines-a)
				(puthash line (1+ (gethash line counts 0)) counts))
			(dolist (line lines-b)
				(let ((n (gethash line counts 0)))
					(when (> n 0)
						(puthash line (1- n) counts)
						(setq common (1+ common)))))
			(/ (float common) (max (length lines-a) (length lines-b))))))

(defun joes-ai--pair-renames (paths)
	"Return the renames among PATHS as an alist of (FROM . TO).
PATHS are the targets of the base copies.  FROM is a deleted file: it has a
base copy but no longer exists.	 TO is a created file: it exists and its base
copy is empty.	Each created file is paired with the unpaired deleted file
whose original content is most similar, if at least half of their lines are
shared, see `joes-ai--similarity'."
	(let ((deleted (mapcar (lambda (path)
							   (cons path (joes-ai--file-text (joes-ai--base-path path))))
						   (seq-remove #'file-exists-p paths)))
		  (renames nil))
		(dolist (to paths)
			(when (and (file-regular-p to)
					   (equal (joes-ai--file-text (joes-ai--base-path to)) ""))
				(let ((text (joes-ai--file-text to))
					  (best nil)
					  (best-score nil))
					(dolist (entry deleted)
						(let ((score (joes-ai--similarity (cdr entry) text)))
							(when (and (>= score 0.5)
									   (or (null best-score) (> score best-score)))
								(setq best entry
									  best-score score))))
					(when best
						(push (cons (car best) to) renames)
						(setq deleted (delq best deleted))))))
		(nreverse renames)))

(defun joes-ai--file-diff (old new old-name new-name)
	"Return the unified diff of file OLD against file NEW, or nil if equal.
A missing file is treated as empty.	 The header lines name OLD-NAME and
NEW-NAME instead of the files."
	(with-temp-buffer
		(diff-no-select old new '("-u" "-N") t (current-buffer))
		(goto-char (point-min))
		(when (re-search-forward "^--- " nil t)
			(let ((beg (match-beginning 0)))
				;; Drop the trailing "Diff finished" line and its blank line.
				(when (re-search-forward "^\n?Diff finished" nil t)
					(delete-region (match-beginning 0) (point-max)))
				(goto-char beg)
				(delete-region (point) (line-end-position))
				(insert "--- " old-name)
				(forward-line 1)
				(delete-region (point) (line-end-position))
				(insert "+++ " new-name)
				(buffer-substring-no-properties beg (point-max))))))

(defun joes-ai--file-header-p ()
	"Return non-nil if point is on a file header, outside every hunk.
The file header is the `diff' line and the `---', `+++', `rename' lines below
it, before the first `@@' line of the section."
	(save-excursion
		(end-of-line)
		(and (re-search-backward "^\\(?:diff \\|@@\\)" nil t)
			(looking-at "diff "))))

(defun joes-ai--section-paths ()
	"Return the paths of the file section at point.
The result is (PATH) for a content change, or (FROM TO) for a rename."
	(save-excursion
		(end-of-line)
		(when (re-search-backward "^diff \\(.+\\)$" nil t)
			(let ((to (match-string-no-properties 1)))
				(forward-line 1)
				(if (looking-at "rename from \\(.+\\)$")
					(list (match-string-no-properties 1) to)
					(list to))))))

(defun joes-ai--hunk-file-path ()
	"Return the file path from the `diff' header above the hunk at point."
	(save-excursion
		(diff-beginning-of-hunk t)
		(unless (re-search-backward "^diff \\(.+\\)$" nil t)
			(user-error "No file header above hunk"))
		(match-string-no-properties 1)))

(defun joes-ai--flymake-inject-features (orig &rest args)
	"Run ORIG with ARGS, adding a --eval to the Flymake child command.
The --eval marks every pending feature as provided.	 Intended as `:around'
advice on `make-process'."
	(let ((cmd (plist-get args :command)))
		(if (and (equal (plist-get args :name) "elisp-flymake-byte-compile")
				(member "--batch" cmd))
			(let* ((pos (1+ (cl-position "--batch" cmd :test #'equal)))
					  (dir (joes-ai-base-dir))
					  (targets (when (file-directory-p dir)
								   (mapcar #'joes-ai--base-target
									   (seq-filter #'file-regular-p
										   (directory-files-recursively dir "")))))
					  (features (delete-dups
									(mapcar (lambda (path)
												(intern (file-name-sans-extension (file-name-nondirectory path))))
										(seq-filter (lambda (path) (string-suffix-p ".el" path))
											targets))))
					  (eval-form (format "(dolist (f '%S) (add-to-list 'features f))" features)))
				(apply orig (plist-put args :command
								(append (seq-take cmd pos)
									(list "--eval" eval-form)
									(seq-drop cmd pos)))))
			(apply orig args))))

;; Trampolines for advised primitives are generated on the fly by native
;; compilation, which fails with "call-process invoked recursively" when a
;; primitive is advised from a compiling Emacs.	 Disable them for this install.
(let ((native-comp-enable-subr-trampolines nil))
	(advice-add 'make-process :around #'joes-ai--flymake-inject-features))

(provide 'joes-ai-edit-tool)
;;; joes-ai-edit-tool.el ends here.
