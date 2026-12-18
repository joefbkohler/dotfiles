;;; joes-ai-tools.el --- AI assistant tools	 -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Joe Köhler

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
;;; Code:

(require 'project)

(require 'gptel)
(require 'joes-utils)
(require 'xdg)
(require 'flymake)
(require 'package)
(require 'imenu)
(require 'json)
(require 'grep)
(require 'joes-ai-skills)

(defcustom joes-ai-max-results 100
	"Maximum entries returned by search tools (find_files, rgrep, find_* xref tools).
The reported match count is always the total. nil means no limit."
	:group 'joe
	:type '(choice (const :tag "No limit" nil) integer))

(defcustom joes-ai-read-url-max-chars 16000
	"Maximum characters returned by the read_url tool.
Avoids context overloading.	 nil means no limit."
	:group 'joe
	:type '(choice (const :tag "No limit" nil) integer))

(defun joes-ai--sync-visiting-buffers (paths)
	"Revert each buffer visiting one of PATHS, or kill it if its file is gone.
PATHS is a file path or a list of file paths.  Unsaved buffer edits are
discarded in favor of the file on disk.	 Errors are reported, not
signalled."
	(dolist (path (ensure-list paths))
		(with-demoted-errors "joes-ai: %S"
			(when-let* ((buf (find-buffer-visiting path)))
				(with-current-buffer buf
					(if (file-exists-p path)
						(revert-buffer t t t)
						(set-buffer-modified-p nil)
						(kill-buffer buf)))))))

(gptel-make-tool
	:name "search_web"
	:description "Search web for the given string. Returns a list of urls with a short description."
	:category "web"
	:async t
	:function (lambda (callback search-string)
				  (url-retrieve (concat "https://duckduckgo.com/html/?q=" search-string)
					  (lambda (_)
						  (funcall callback (joes-get-list-of-ddg-results (buffer-string)))
						  (kill-buffer (current-buffer)))
					  nil t t))
	:args (list '(:name "search-string"
					 :type string
					 :description "The string used to search the web.")))

(gptel-make-tool
	:name "read_url"
	:description "Returns the content of a web page."
	:category "web"
	:async t
	:function (lambda (ai-callback url)
				  (url-retrieve url
					  (lambda (_)
						  (re-search-forward "<head[^>]*>" nil t)
						  (let ((html-tree (libxml-parse-html-region (point) (point-max)))
								   (tag-to-remove '(style script nav img svg form button)))

							  (dolist (tag tag-to-remove)
								  (dolist (node (dom-by-tag html-tree tag))
									  (dom-remove-node html-tree node)))

							  (with-temp-buffer
								  (dom-print html-tree)
								  (let ((html-text (replace-regexp-in-string ">[[:space:]]+" " " (buffer-substring-no-properties (point-min) (point-max)))))
									  (funcall ai-callback
										  (if (or (null joes-ai-read-url-max-chars)
												  (length< html-text joes-ai-read-url-max-chars))
											  html-text
											  (format "The content of the web page is too long: %i. Use local retriever." (length html-text)))))))
						  (kill-buffer (current-buffer)))
					  nil t t))
	:args (list '(:name "url"
					 :type string
					 :description "The url of the web page to open.")))

(gptel-make-tool
	:name "find_files"
	:description "Find files whose names match a regexp under a directory.
Returns the matching absolute paths. Newly discovered project guidance is
appended as <agents-md path=\"...\"> blocks after the paths, if any."
	:category "filesystem-read"
	:function (lambda (directory regexp)
				  (let* ((directory (expand-file-name directory))
							(files (directory-files-recursively directory regexp nil t)))
					  (joes-ai--append-agents-md
						  (joes-limit-matches-text files joes-ai-max-results) directory directory)))
	:args (list '(:name "directory"
					 :type string
					 :description "Directory to search in.")
			  '(:name "regexp"
				   :type string
				   :description "Regexp matched against file names. NOT extended syntax: ( ) { } | + ? are literal and must be escaped as \\( \\) \\{ \\} \\| \\+ \\? for grouping, intervals, alternation and repetition.")))

(gptel-make-tool
	:name "rgrep"
	:description "Search files under a directory for a regexp.
Returns the match count and matching paths, line numbers, and text. Newly
discovered project guidance is appended as <agents-md path=\"...\"> blocks
after the matches, if any."
	:category "filesystem-read"
	:async t
	:function (lambda (callback directory regexp file-glob)
				  (let* ((directory (expand-file-name directory))
							(default-directory (file-name-as-directory directory))
							(chat (current-buffer))
							(buffer-name (generate-new-buffer-name "*rgrep-ai*"))
							(compilation-buffer-name-function (lambda (_mode) buffer-name)))
					  (save-window-excursion
						  (joes-compilation-buffer-async
							  (lambda (buf)
								  (unwind-protect
									  (when (buffer-live-p chat)
										  (with-current-buffer chat
											  (funcall callback
												  (joes-ai--append-agents-md
													  (joes-rgrep-extract-matches buf joes-ai-max-results) directory directory))))
									  (kill-buffer buf)))
							  buffer-name)
						  (rgrep regexp file-glob directory))))
	:args (list '(:name "directory"
					 :type string
					 :description "Directory to search in.")
			  '(:name "regexp"
				   :type string
				   :description "Regexp to search for in file contents. NOT extended syntax: ( ) { } | + ? are literal and must be escaped as \\( \\) \\{ \\} \\| \\+ \\? for grouping, intervals, alternation and repetition.")
			  '(:name "file-glob"
				   :type string
				   :description "Glob matched against file names to include, e.g. \"*.el\".")))

(gptel-make-tool
	:name "read_file"
	:description "Visit a file and read its contents.
Returns the requested file contents, limited to the given lines (1-based,
inclusive) if specified. Newly discovered project guidance is appended as
<agents-md path=\"...\"> blocks after the contents, if any."
	:category "filesystem-read"
	:function (lambda (file-path &optional start-line end-line)
				  (let* ((file-path (expand-file-name file-path))
							(contents
								(progn
									(joes-ai--sync-visiting-buffers file-path)
									(let* ((created (not (find-buffer-visiting file-path)))
											  (buffer (find-file-noselect file-path)))
										(unwind-protect
											(with-current-buffer buffer
												(if (not (or start-line end-line))
													(buffer-substring-no-properties (point-min) (point-max))
													(let ((start-point (save-excursion
																		   (goto-char (point-min))
																		   (forward-line (1- (or start-line 1)))
																		   (point)))
															 (end-point (if end-line
																			(save-excursion
																				(goto-char (point-min))
																				(forward-line (1- end-line))
																				(line-end-position))
																			(point-max))))
														(buffer-substring-no-properties start-point end-point))))
											(when (and created (buffer-live-p buffer))
												(kill-buffer buffer)))))))
					  (joes-ai--append-agents-md contents (file-name-directory file-path) file-path)))
	:args (list '(:name "file-path"
					 :type string
					 :description "Path of the file to read.")
			  '(:name "start-line"
				   :type integer
				   :optional t
				   :description "First line to return, 1-based.")
			  '(:name "end-line"
				   :type integer
				   :optional t
				   :description "Last line to return, 1-based and inclusive.")))

(gptel-make-tool
	:name "emacs_function_definition"
	:description "Return the whole body of an elisp function"
	:category "emacs"
	:function (lambda (function-name)
				  (let ((function-symbol (intern function-name)))
					  (if (fboundp function-symbol)
						  (let* ((buffer-and-point (find-function-noselect function-symbol))
									(buffer (car buffer-and-point))
									(point (cdr buffer-and-point)))
							  (with-current-buffer buffer
								  (goto-char point)
								  (let ((start (line-number-at-pos)))
									  (end-of-defun)
									  (buffer-substring-no-properties start (point)))))
						  "Function doesn't exist or not loaded")))
	:args (list '(:name "function-name"
					 :type string
					 :description "Name of the function")))

(gptel-make-tool
	:name "emacs_describe_symbol"
	:description "Return the documentation of an Emacs Lisp function or variable with current and default value."
	:category "emacs"
	:function (lambda (name)
				  (let ((symbol (intern-soft name)))
					  (or (cond
							  ((null symbol) (format "No symbol named %s" name))
							  ((fboundp symbol) (documentation symbol t))
							((boundp symbol)
								(format "%s\n\nCurrent value: %S\nDefault value: %S"
									(or (documentation-property symbol 'variable-documentation t)
										"Not documented as a variable.")
									(symbol-value symbol)
									(if (default-boundp symbol)
										(default-value symbol)
										"void"))))
						  (format "No documentation for %s" name))))
	:args (list '(:name "symbol"
					 :type string
					 :description "Name of the function or variable to describe.")))

(gptel-make-tool
	:name "list_installed_packages"
	:description "Return the list of packages installed via package.el, one name-version per line."
	:category "emacs"
	:function (lambda ()
				  (if (null package-alist)
					  "No installed packages."
					  (mapconcat
						  (lambda (entry)
							  (mapconcat #'package-desc-full-name (cdr entry) "\n"))
						  package-alist
						  "\n")))
	:args nil)

(gptel-make-tool
	:name "flymake_diagnostics"
	:description "Return the flymake diagnostics (errors, warnings, notes) for a file."
	:category "programming"
	:confirm nil
	:async t
	:function (lambda (callback file)
				  (if (not (file-name-absolute-p file))
					  (funcall callback (format "Error: path must be absolute: %s" file))
					  (let* ((path (expand-file-name file))
								(created (progn
											 (joes-ai--sync-visiting-buffers path)
											 (not (find-buffer-visiting path))))
								(buf (find-file-noselect path))
								(deadline (+ (float-time) 30)))
						  (cl-labels
							  ((finish (result)
								   (when (and created (buffer-live-p buf))
									   (kill-buffer buf))
								   (funcall callback result))
								  (format-diags ()
									  (with-current-buffer buf
										  (let ((diags (flymake-diagnostics)))
											  (if (null diags)
												  "No flymake diagnostics."
												  (mapconcat
													  (lambda (d)
														  (let* ((beg (flymake-diagnostic-beg d))
																	(line (line-number-at-pos beg t))
																	(col (save-excursion
																			 (goto-char beg)
																			 (current-column))))
															  (format "%s:%d:%d: %s: %s"
																  path line col
																  (string-remove-prefix ":" (format "%s" (flymake-diagnostic-type d)))
																  (flymake-diagnostic-text d))))
													  diags
													  "\n")))))
								  (poll ()
									  (cond
										  ((> (float-time) deadline)
											  (finish
												  (format "Error: timed out waiting for flymake on %s" path)))
										  ((with-current-buffer buf
											   (cl-set-difference (flymake-running-backends)
												   (flymake-reporting-backends)))
											  (run-with-timer 0.2 nil #'poll))
										  (t
											  (finish (format-diags))))))
							  (with-current-buffer buf
								  (unless flymake-mode
									  (flymake-mode 1))
								  (flymake-start))
							  (run-with-timer 0.2 nil #'poll)))))
	:args (list '(:name "file"
					 :type string
					 :description "Absolute path of the file to inspect.")))

(gptel-make-tool
	:name "find_references"
	:description "Find references to a symbol. Returns the number of references, and one file:line: text entry per reference."
	:category "programming"
	:confirm nil
	:function (lambda (file symbol-name line-text &optional line)
				  (condition-case err
					  (progn
						  (unless (file-name-absolute-p file)
							  (user-error "File must be an absolute path: %s" file))
						  (joes-ai--sync-visiting-buffers (expand-file-name file))
						  (let* ((created (not (find-buffer-visiting (expand-file-name file))))
									(buffer (find-file-noselect file)))
							  (unwind-protect
								  (with-current-buffer buffer
									  (save-excursion
										  (joes-goto-symbol symbol-name line-text line)
										  (joes-xrefs-text
											  (lambda () (xref-find-references symbol-name))
											  joes-ai-max-results)))
								  (when (and created (buffer-live-p buffer))
									  (kill-buffer buffer)))))
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file"
					 :type string
					 :description "Absolute path of the file containing the symbol.")
			  '(:name "symbol-name"
				   :type string
				   :description "Identifier to look up, e.g. foo-bar.")
			  '(:name "line-text"
				   :type string
				   :description "Full text of the line containing the symbol, without leading or trailing whitespace.")
			  '(:name "line"
				   :type integer
				   :optional t
				   :description "1-based line number. Set it when a previous call reported more than one matching line.")))

(gptel-make-tool
	:name "find_implementations"
	:description "Find implementations or derived classes of a symbol (interface, class, etc...). It returns indirect implementations/inheritance as well as direct implementation/inheritance. Returns the number of implementations, and one file:line: text entry per implementation."
	:category "programming"
	:confirm nil
	:function (lambda (file symbol-name line-text &optional line)
				  (declare-function eglot-current-server "eglot")
				  (declare-function eglot-find-implementation "eglot")
				  (condition-case err
					  (progn
						  (unless (featurep 'eglot)
							  (user-error "Eglot is not loaded"))
						  (unless (file-name-absolute-p file)
							  (user-error "File must be an absolute path: %s" file))
						  (joes-ai--sync-visiting-buffers (expand-file-name file))
						  (with-current-buffer (find-file-noselect file)
							  (unless (eglot-current-server)
								  (user-error "No Eglot server manages %s" file))
							  (save-excursion
								  (joes-goto-symbol symbol-name line-text line)
								  (joes-xrefs-text #'eglot-find-implementation joes-ai-max-results))))
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file"
					 :type string
					 :description "Absolute path of the file containing the symbol.")
			  '(:name "symbol-name"
				   :type string
				   :description "Identifier to look up, e.g. foo-bar.")
			  '(:name "line-text"
				   :type string
				   :description "Full text of the line containing the symbol, without leading or trailing whitespace. Must be unique within the file.")
			  '(:name "line"
				   :type integer
				   :optional t
				   :description "1-based line number. Set it when a previous call reported more than one matching line.")))

(gptel-make-tool
	:name "find_definition"
	:description "Find the definition/declaration file and position of a symbol (function, class, variable, etc...). Returns file:line: text entry."
	:category "programming"
	:confirm nil
	:function (lambda (file symbol-name line-text &optional line)
				  (condition-case err
					  (progn
						  (unless (file-name-absolute-p file)
							  (user-error "File must be an absolute path: %s" file))
						  (joes-ai--sync-visiting-buffers (expand-file-name file))
						  (let* ((created (not (find-buffer-visiting (expand-file-name file))))
									(buffer (find-file-noselect file)))
							  (unwind-protect
								  (with-current-buffer buffer
									  (save-excursion
										  (joes-goto-symbol symbol-name line-text line)
										  (joes-xrefs-text
											  (lambda () (xref-find-definitions symbol-name))
											  joes-ai-max-results)))
								  (when (and created (buffer-live-p buffer))
									  (kill-buffer buffer)))))
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file"
					 :type string
					 :description "Absolute path of the file containing the symbol.")
			  '(:name "symbol-name"
				   :type string
				   :description "Identifier to look up, e.g. foo-bar.")
			  '(:name "line-text"
				   :type string
				   :description "Full text of the line containing the symbol, without leading or trailing whitespace. Must be unique within the file.")
			  '(:name "line"
				   :type integer
				   :optional t
				   :description "1-based line number. Set it when a previous call reported more than one matching line.")))

(defun joes-ai-outline--collect (entries)
	"Convert imenu ENTRIES into a flat list of nodes, descending into submenus.
Each node is a plist with :kind, :name, :start, :end (positions) and :children.
Entries without a position are dropped, their children are kept."
	(mapcan
		(lambda (entry)
			(let* ((name (car entry))
					  (value (cdr entry))
					  (name-str (substring-no-properties name))
					  (kind (get-text-property 0 'imenu-kind name))
					  (region (get-text-property 0 'imenu-region name))
					  (submenu-p (and (consp value) (consp (car value))))
					  (pos (cond ((let ((v value)) (cond ((markerp v) (marker-position v))
													   ((integerp v) v))))
							   ((consp value) (let ((v (car value)))
												  (cond ((markerp v) (marker-position v))
													  ((integerp v) v))))))
					  (children (and submenu-p (joes-ai-outline--collect value)))
					  (start (or (and (consp region)
									 (let ((v (car region)))
										 (cond ((markerp v) (marker-position v))
											 ((integerp v) v))))
								 pos)))
				(if start
					(list (list :kind kind
							  :name name-str
							  :start start
							  :end (and (consp region)
									   (let ((v (cdr region)))
										   (cond ((markerp v) (marker-position v))
											   ((integerp v) v))))
							  :children children))
					children)))
		entries))

(defun joes-ai-outline--finalize (nodes parent-end)
	"Sort NODES by start and fill missing end positions, recursing into children.
A missing end is taken from the next sibling, or PARENT-END for the last one."
	(let ((sorted (sort nodes (lambda (a b)
								  (< (plist-get a :start) (plist-get b :start))))))
		(cl-loop for (node . more) on sorted
			collect (let* ((end (or (plist-get node :end)
									(if more
										(1- (plist-get (car more) :start))
										(or parent-end (point-max)))))
							  (children (joes-ai-outline--finalize
											(plist-get node :children) end)))
						(list :kind (plist-get node :kind)
							:name (plist-get node :name)
							:start (plist-get node :start)
							:end end
							:children children)))))

(gptel-make-tool
	:name "file_outline"
	:description "Return the symbol outline of a file (classes, functions, methods, etc...) as JSON, Each entry has kind (or null), name, start_line, end_line and children. Returns \"no symbols\" when it couldn't fine entries."
	:category "programming"
	:confirm nil
	:function (lambda (file)
				  (condition-case err
					  (progn
						  (unless (file-name-absolute-p file)
							  (user-error "File must be an absolute path: %s" file))
						  (let* ((path (expand-file-name file))
									(created (progn
												 (joes-ai--sync-visiting-buffers path)
												 (not (find-buffer-visiting path))))
									(buffer (find-file-noselect path)))
							  (unwind-protect
								  (with-current-buffer buffer
									  (save-excursion
										  (let* ((index (let ((imenu-auto-rescan t)
																 (imenu-max-item-length nil))
															(imenu--make-index-alist t)))
													(nodes (joes-ai-outline--finalize
															   (joes-ai-outline--collect index) nil)))
											  (if (null nodes)
												  "no symbols"
												  (cl-labels
													  ((to-json (nodes)
														   (apply #'vector
															   (mapcar
																   (lambda (node)
																	   `((kind . ,(plist-get node :kind))
																			(name . ,(plist-get node :name))
																			(start_line . ,(line-number-at-pos
																							   (max (point-min) (min (plist-get node :start) (point-max)))
																							   t))
																			(end_line . ,(line-number-at-pos
																							 (max (point-min) (min (plist-get node :end) (point-max)))
																							 t))
																			(children . ,(to-json (plist-get node :children)))))
																   nodes))))
													  (json-encode (to-json nodes)))))))
								  (when (and created (buffer-live-p buffer))
									  (kill-buffer buffer)))))
					  (error (format "Error: %s" (error-message-string err)))))
	:args (list '(:name "file"
					 :type string
					 :description "Absolute path of the file to outline.")))

(gptel-make-tool
	:name "load_skill"
	:description "Load a skill by ID and return its Markdown instructions and base directory."
	:category "filesystem-read"
	:function (lambda (id)
				  (defvar joes-ai--skill-index)
				  (if-let* ((index (cdr joes-ai--skill-index))
							   (skill (gethash id index)))
					  (format "# Skill: %s\nBase directory: %s\n\n%s"
						  id (file-name-directory (plist-get skill :file))
						  (plist-get skill :body))
					  (format "Error: Unknown skill ID %S." id)))
	:args (list '(:name "id" :type string :description "Exact skill ID from the system message.")))

;; Filesystem tools return AGENTS.md guidance separately from their output.

(defvar-local joes-ai--loaded-agents-files nil
	"Nested AGENTS.md files already included in filesystem tool results.")

(defun joes-ai--agents-files-for-path (directory)
	"Return unread nested AGENTS.md paths applicable to DIRECTORY."
	(when (bound-and-true-p joes-ai-project)
		(let* ((root (file-name-as-directory
						 (file-truename (project-root joes-ai-project))))
				  (directory (file-name-as-directory (file-truename directory)))
				  files)
			(when (and (not (equal directory root))
					  (file-in-directory-p directory root))
				(while (not (equal directory root))
					(let ((file (expand-file-name "AGENTS.md" directory)))
						(when (and (file-regular-p file)
								  (file-readable-p file)
								  (file-in-directory-p file root)
								  (not (member file joes-ai--loaded-agents-files)))
							(push file files)))
					(setq directory (file-name-directory (directory-file-name directory))))
				(nreverse files)))))

(defun joes-ai--append-agents-md (result directory path)
	"Return RESULT in a <result> tag for PATH, then AGENTS.md for DIRECTORY."
	(let ((files (joes-ai--agents-files-for-path directory))
			 blocks loaded)
		(dolist (file files)
			(condition-case nil
				(let ((contents (with-temp-buffer
									(insert-file-contents file)
									(buffer-string))))
					(push (concat "<agents-md path=\"" file "\">\n"
							  contents
							  "\n</agents-md>")
						blocks)
					(push file loaded))
				(file-error nil)))
		(when loaded
			(setq joes-ai--loaded-agents-files
				(delete-dups (append loaded joes-ai--loaded-agents-files))))
		(mapconcat #'identity
			(cons (concat "<result path=\"" path "\">\n" result "\n</result>")
				(nreverse blocks))
			"\n\n")))

(provide 'joes-ai-tools)
;;; joes-ai-tools.el ends here.
