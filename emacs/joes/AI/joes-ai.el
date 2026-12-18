;;; joes-ai.el --- AI assistant configuration		 -*- lexical-binding: t; -*-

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
;;; TODO: Test prefill with local model.  If too bad, remove volatile information
;; from system, like last buffer, and make it a tool.
;;; Code:

(require 'joes-keybindings)

(defgroup joe nil
	"My little modifications."
	:group 'convenience)

(defcustom joes-ai-completion-host "localhost:11434"
	"Completion models host address with port."
	:type 'string)

(defcustom joes-ai-completion-model "qwen2.5-coder"
	"Completion model.	Ideally a light and quick model.
Must have openai compatible FIM support."
	:type 'string)

;; --- GPTEL configuration ---

(require 'gptel)
(require 'mcp-hub)
(require 'gptel-integrations)
(require 'gptel-openai)
(require 'gptel-request)
(require 'gptel-context)
(require 'joes-ai-tools)
(require 'joes-ai-edit-tool)
(require 'joes-ai-directives)
(require 'joes-ai-headerline)

(setq gptel-default-mode #'org-mode)
(setq gptel-expert-commands t)

(defvar joes-ai-localhost-backend nil
	"The default gptel backend for the local OpenAI-compatible server.")

(setq joes-ai-localhost-backend
	(gptel-make-openai "localhost"
		:stream t
		:protocol "http"
		:host "localhost:11434"
		:endpoint "/v1/chat/completions"
		:key nil
		:request-params '(:reasoning_effort "none" :max_tokens 32000 :drop_params t)
		:models '((qwen3.5
					  :capabilities (media tool-use json url)
					  :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "application/pdf"))
					 (qwen3.5-no-reasoning
						 :capabilities (media tool-use json url)
						 :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "application/pdf")
						 :request-params (:model "global.anthropic.claude-haiku-5-5"
											 :reasoning_effort "none"
											 :max_tokens 32000
											 :drop_params t))
					 qwen2.5-coder)))

(setq gptel-backend joes-ai-localhost-backend)
(setq-default gptel-model 'qwen3.5)

;; --- Minuet configuration ---

(require 'minuet)

(setq minuet-provider 'openai-fim-compatible)
(setq minuet-n-completions 1)
(setq minuet-context-window 16500)
(setq minuet-request-timeout 3)
(setq minuet-auto-suggestion-debounce-delay 0.2)
(setq minuet-auto-suggestion-throttle-delay 0.5)
(setq minuet-after-cursor-filter-length 1)

(plist-put minuet-openai-fim-compatible-options :api-key "TERM")
(plist-put minuet-openai-fim-compatible-options :name "qwen")
(minuet-set-optional-options minuet-openai-fim-compatible-options :max_tokens 100)
(minuet-set-optional-options minuet-openai-fim-compatible-options :temperature 0.2)
(minuet-set-optional-options minuet-openai-fim-compatible-options :stop ["\n"])

(plist-put minuet-openai-fim-compatible-options
	:end-point (concat "http://" joes-ai-completion-host "/v1/completions"))
(plist-put minuet-openai-fim-compatible-options :model joes-ai-completion-model)

;; Minuet auto suggestion configuration
(defun joes-ai-minuet-check-if-insert-command-p ()
	"Check if the current command is an insert command."
	(not (eq last-command 'self-insert-command)))

(defun joes-ai-minuet-check-auto-suggestion ()
	"Check if auto-suggestion should be enabled.
Disable if too many characters in buffer."
	(when (and minuet-auto-suggestion-mode
			  (> (buffer-size) minuet-context-window))
		(minuet-auto-suggestion-mode -1)))

(add-to-list 'minuet-auto-suggestion-block-predicates #'joes-ai-minuet-check-if-insert-command-p)
(add-hook 'minuet-auto-suggestion-mode-hook #'joes-ai-minuet-check-auto-suggestion)

;; --- Helper Functions ---

(defun joes-ai-preload-local-models ()
	"Initialize chat and completion models.	 Depends on llm servers being up."
	(interactive)
	(let* ((backend joes-ai-localhost-backend)
			  (protocol (gptel-backend-protocol backend))
			  (endpoint (gptel-backend-endpoint backend))
			  (host (concat protocol "://%s" endpoint))
			  (body "{\"reset\": true,\"messages\":[{\"role\":\"user\",\"content\":\"\"}],\"model\": \"%s\"}"))
		(dolist (model (gptel-backend-models backend))
			(let ((name (symbol-name (if (consp model) (car model) model))))
				(plz 'post
					(format host (gptel-backend-host backend))
					:body (format body name)
					:then (lambda (_) (message "%s:%s" "Loaded Chat Model" name)))))
		(plz 'post
			(format host joes-ai-completion-host)
			:body (format body joes-ai-completion-model)
			:then (lambda (_) (message "%s" "Loaded Completion Model")))))

(defun joes-ai-magit-gen-commit-message (&optional summary)
	"Commit message generator for Magit with SUMMARY."
	(interactive)
	(defvar git-commit-mode)
	(declare-function magit-get-mode-buffer "magit")
	(let* ((diff-buffer (magit-get-mode-buffer 'magit-diff-mode))
			  (diff-buffer-string (with-current-buffer diff-buffer
									  (buffer-substring-no-properties (point-min) (point-max))))
			  (summary (or summary (read-string "Summary: "))))
		(if (and diff-buffer git-commit-mode)
			(gptel-with-preset 'commit-message
				(let ((prompt (concat "Write a commit message for the diff:\n```" diff-buffer-string "\n```"
								  (when summary (format "\nCommit Summary: %s" summary)))))
					(gptel-request prompt :transforms gptel-prompt-transform-functions :stream t)))
			(error "No diff buffer or not in git-commit-mode"))))

(defun joes-ai-add-project-dir-to-context ()
	"Add files with specific ext in dir to `gptel-context'."
	(interactive)
	(when-let* ((project (project-current))
				   (dir (read-directory-name "Choose directory to add: "))
				   (ext (read-string "File extension: "
							(file-name-extension (buffer-file-name)))))
		(declare-function project-files "project")
		(dolist (file (project-files project (list dir)))
			(when (string= (file-name-extension file) ext)
				(gptel-add-file file)))))

(declare-function gptel-preset "gptel-transient" (preset &optional setter))
(defvar joes-ai-project)

(defcustom joes-ai-gptel-preset-alist
	'((emacs-lisp-mode . emacs)
		 (prog-mode . programming))
	"Alist mapping major modes to gptel presets, used by `joes-ai-gptel'.
Entries are checked in order with `derived-mode-p', so list more specific
modes first."
	:type '(alist :key-type symbol :value-type symbol)
	:group 'joe)

(defun joes-ai--read-backend-model ()
	"Read a gptel backend/model pair, defaulting to the current pair.
Return a list of the selected backend and model."
	(let* ((default (concat (gptel-backend-name gptel-backend) ":"
						(gptel--model-name gptel-model)))
			  (choices (mapcan (lambda (backend-entry)
								   (let* ((backend (cdr backend-entry))
											 (backend-name (gptel-backend-name backend)))
									   (mapcar (lambda (model)
												   (list (concat backend-name ":" (gptel--model-name model))
													   backend model))
										   (gptel-backend-models backend))))
						   gptel--known-backends))
			  (completion-extra-properties
				  (list :group-function
					  (lambda (candidate transform)
						  (if transform
							  candidate
							  (gptel-backend-name (cadr (assoc candidate choices))))))))
		;; Keep the current pair available even if it is not registered.
		(unless (seq-some (lambda (entry)
							  (and (eq (cadr entry) gptel-backend)
								  (equal (car entry) default)))
					choices)
			(push (list default gptel-backend gptel-model) choices))
		(cdr (assoc (completing-read "Backend/model: " choices nil t nil nil default)
				 choices))))

(defun joes-ai-gptel-preset-buffer-local (preset)
	"Apply gptel PRESET to the current buffer only."
	(interactive
		(list (intern (completing-read "Load preset: " gptel--known-presets nil t))))
	(gptel-preset preset
		(lambda (sym val)
			(set (make-local-variable sym) val))))

(defun joes-ai-gptel-model-buffer-local ()
	"Select a gptel backend and model for the current buffer only."
	(interactive)
	(pcase-let ((`(,backend ,model) (joes-ai--read-backend-model)))
		(setq-local gptel-backend backend
			gptel-model model)))

(defun joes-ai-gptel (&optional arg)
	"Open a gptel AI buffer.
When the current buffer belongs to a project with .gptel files in its tree,
prompt for one of them to open in a gptel AI buffer.  Input that does not
match a .gptel file creates a new gptel chat buffer with that input as name.
The default name is \"<backend>: <project>\", or \"<backend>\" without a project.
Without .gptel files, a new gptel chat buffer is created with the default name.
For a new chat, prompt for a buffer-local backend and model, defaulting to
`gptel-backend' and `gptel-model' in the calling buffer.
The chat buffer's project is the current buffer's project.

With prefix ARG \\[universal-argument], use no project.
With prefix ARG \\[universal-argument] \\[universal-argument], select the project root
with `completing-read' among `project-known-project-roots'."
	(interactive "P")
	(let* ((project (cond
						((equal arg '(16)) nil)
						((equal arg '(4))
							(project-current nil
								(completing-read "Project root: "
									(project-known-project-roots) nil t)))
						(t (project-current nil))))
			  (default-name (format "%s%s"
								(gptel-backend-name gptel-backend)
								(if project (format ": %s" (project-name project)) "")))
			  (files (and project
						 (directory-files-recursively (project-root project) "\\.gptel\\'")))
			  (root (and project (project-root project)))
			  (candidates (mapcar (lambda (file)
									  (cons (file-relative-name file root) file))
							  files))
			  (choice (and files
						  (completing-read "Open gptel file or new buffer name: "
							  (mapcar #'car candidates) nil nil nil nil default-name)))
			  (file (and choice (cdr (assoc choice candidates))))
			  (preset (or (and (buffer-file-name)
							  (cdr (seq-find (lambda (entry) (derived-mode-p (car entry)))
									   joes-ai-gptel-preset-alist)))
						  'chat))
			  (name (if (and choice (not (string-empty-p choice)))
						choice
						default-name))
			  (backend-model (unless file (joes-ai--read-backend-model)))
			  (buffer (if file
						  (find-file-noselect file)
						  (gptel (generate-new-buffer-name name)))))
		(with-current-buffer buffer
			(unless file
				(gptel-preset preset (lambda (sym val) (set (make-local-variable sym) val)))
				(setq-local gptel-backend (car backend-model)
					gptel-model (cadr backend-model)))
			(setq joes-ai-project project))
		(pop-to-buffer buffer)
		buffer))

;;;###autoload
(defun joes-ai-gptel-file-mode ()
	"Major mode for `.gptel' files: `org-mode' with `gptel-mode' enabled."
	(org-mode)
	(gptel-mode 1))

;; --- End of configuration ---

(provide 'joes-ai)

;;; joes-ai.el ends here
