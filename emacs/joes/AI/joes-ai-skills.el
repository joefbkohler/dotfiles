;;; joes-ai-skills.el --- Discover and describe AI skills  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Joe Köhler

;; Author: Joe Köhler <joe.fb.kohler@gmail.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; Discover project and global Markdown skills and advertise their metadata.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)

(defvar joes-ai-project)

(defcustom joes-ai-skill-directories
	'(".claude/skills" ".agents/skills" ".opencode/skills")
	"Relative directory paths containing skill Markdown files.
Match these paths at any depth in the project.  Global skills are read
from `.agents/skills' under `user-emacs-directory'."
	:type '(repeat string)
	:group 'joe)

(defvar-local joes-ai--skill-index nil
	"Pair of project and skill index last advertised in this buffer.")

(defun joes-ai--skill-id (file)
	"Derive a skill ID from FILE's path."
	(let ((basename (file-name-nondirectory file)))
		(if (equal basename "SKILL.md")
			(file-name-nondirectory (directory-file-name (file-name-directory file)))
			(file-name-base basename))))

(defconst joes-ai--skill-file-regexp "\\(?:[^/]+\\.md\\|[^/]+/SKILL\\.md\\)\\'"
	"Match a flat Markdown skill or an immediate subdirectory's SKILL.md.")

(defun joes-ai--project-skill-files (project)
	"Return (ID . FILE) pairs for configured skill paths in PROJECT.
Entries are sorted by `joes-ai-skill-directories' rank, so a later directory
in that list wins when two files share an ID."
	(let ((root (file-name-as-directory (expand-file-name (project-root project))))
			  (case-fold-search nil)
			  ranked)
		(dolist (file (project-files project))
			(when (string-suffix-p ".md" file)
				(let* ((absolute (expand-file-name file root))
						  (relative (and (string-prefix-p root absolute)
										 (concat "/" (substring absolute (length root)))))
						  (rank (and relative
									(cl-position-if
										(lambda (directory)
											(string-match-p
												(concat "/" (regexp-quote (file-name-as-directory directory))
													joes-ai--skill-file-regexp)
												relative))
										joes-ai-skill-directories))))
					(when (and rank (file-in-directory-p absolute root))
						(push (list rank absolute) ranked)))))
		(mapcar (lambda (entry)
					(cons (joes-ai--skill-id (cadr entry)) (cadr entry)))
			(sort ranked (lambda (a b)
							 (if (= (car a) (car b))
								 (string< (cadr a) (cadr b))
								 (< (car a) (car b))))))))

(defun joes-ai--global-skill-files ()
	"Return (ID . FILE) pairs for Markdown skills under global skills root."
	(let* ((root (expand-file-name ".agents/skills" user-emacs-directory))
			   (pattern (concat "\\`" joes-ai--skill-file-regexp))
			   (case-fold-search nil)
			   files)
		(dolist (file (ignore-error file-missing (directory-files-recursively root "\\.md\\'")))
			(when (string-match-p pattern (file-relative-name file root))
				(push (cons (joes-ai--skill-id file) file) files)))
		(nreverse files)))

(defun joes-ai--skill-scalar (value)
	"Parse plain or quoted scalar VALUE."
	(cond
		((and (string-prefix-p "\"" value) (string-suffix-p "\"" value))
		 (condition-case nil (json-parse-string value) (json-error value)))
		((and (length> value 1) (string-prefix-p "'" value) (string-suffix-p "'" value))
		 (string-replace "''" "'" (substring value 1 -1)))
		(t (string-trim (replace-regexp-in-string "[ \t]+#.*\\'" "" value)))))

(defun joes-ai--skill-block-scalar (end)
	"Return the indented lines after point, up to END, joined with spaces."
	(let (lines)
		(forward-line 1)
		(while (and (< (point) end) (looking-at "[ \t]+\\(.*\\)$"))
			(push (string-trim (match-string 1)) lines)
			(forward-line 1))
		(mapconcat #'identity (nreverse lines) " ")))

(defun joes-ai--skill-metadata (file id)
	"Return metadata and Markdown body for FILE, or nil without YAML frontmatter.
Use ID as the display name when the frontmatter has no `name' field."
	(with-temp-buffer
		(insert-file-contents file)
		(goto-char (point-min))
		(when (looking-at-p "---[ \t]*$")
			(forward-line 1)
			(let* ((fm-end (and (re-search-forward "^---[ \t]*$" nil t)
							   (line-beginning-position)))
				   (body-start (and fm-end (progn (forward-line 1) (point))))
				   name description)
				(when fm-end
					(goto-char (point-min))
					(forward-line 1)
					(while (re-search-forward "^\\(name\\|description\\):[ \t]*\\(.*\\)$" fm-end t)
						(let* ((key (match-string 1))
							   (raw (string-trim (match-string 2)))
							   (value (if (string-match-p "\\`[>|][+-]?\\'" raw)
										  (joes-ai--skill-block-scalar fm-end)
										(joes-ai--skill-scalar raw))))
							(if (equal key "name")
								(setq name value)
							  (setq description value))))
					(list :file (file-truename file)
						  :name (if (string-empty-p (or name "")) id name)
						  :description (or description "")
						  :body (buffer-substring-no-properties body-start (point-max))))))))

(defun joes-ai--discover-skills ()
	"Return a hash table of project and global skills, keyed by skill ID.
Files without YAML frontmatter are ignored."
	(let ((index (make-hash-table :test #'equal))
			  (project (or joes-ai-project (project-current))))
		;; Project skills override global skills with the same ID.
		(dolist (entry (append (joes-ai--global-skill-files)
						 (when project (joes-ai--project-skill-files project))))
			(when-let* ((metadata (joes-ai--skill-metadata (cdr entry) (car entry))))
				(puthash (car entry) metadata index)))
		index))

(defun joes-ai--skills-info ()
	"Return a system-message block listing skill metadata, or nil if empty."
	(let ((index (joes-ai--discover-skills)))
		(setq joes-ai--skill-index (cons (or joes-ai-project (project-current)) index))
		(when (> (hash-table-count index) 0)
			(concat "\n\n## Skills\nCall `load_skill` with an exact ID to read its instructions.\n"
				(mapconcat
					(lambda (id)
						(let ((skill (gethash id index)))
							(format "\n### %s\n- Name: %s\n- Description: %s\n"
								id
								(plist-get skill :name)
								(plist-get skill :description))))
					(sort (hash-table-keys index) #'string<) "")))))

(provide 'joes-ai-skills)
;;; joes-ai-skills.el ends here
