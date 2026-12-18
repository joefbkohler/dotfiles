;;; joes-ai-directives.el --- AI assistant directives	 -*- lexical-binding: t; -*-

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

(require 'gptel)
(require 'project)
(require 'joes-ai-skills)

(defvar-local joes-ai-project nil
	"Project used by the AI directives.	 Set with `joes-ai-set-project'.")

(defun joes-ai--system-append (system)
	"Return a :system spec that appends SYSTEM to the inherited system message."
	(list :function
		(lambda (parent)
			(lambda ()
				(concat (if (functionp parent) (funcall parent) parent) system)))))

(defun joes-ai--project-info ()
	"Return project root, branch and AGENTS.md blocks, or \"\" outside a project."
	(declare-function magit-get-current-branch "magit-branch")
	(if-let* ((project joes-ai-project)
				 (root (expand-file-name (project-root project))))
		(progn
			(require 'magit-branch)
			(concat
				(format "\n\n## Project Context\nRoot: %s\nBranch: %s"
					root
					(let ((default-directory root))
						(or (magit-get-current-branch) "detached")))
				(let ((file (expand-file-name "AGENTS.md" root)))
					(if (file-readable-p file)
						(with-temp-buffer
							(insert-file-contents file)
							(concat "\n\n<agents-md path=\"" file "\">\n"
								(buffer-string)
								"\n</agents-md>"))
						""))))
		""))

(defun joes-ai--os-info ()
	"Return operating system block."
	(format "\n\n## Operating System\nName: %s\nType: %s\nConfiguration: %s"
		(pcase system-type
			('darwin "macOS")
			('gnu/linux "Linux")
			('windows-nt "Windows")
			('cygwin "Windows (Cygwin)")
			('android "Android")
			('berkeley-unix "BSD")
			(_ (symbol-name system-type)))
		system-type
		system-configuration))

(setopt gptel-directives
	`((default . "## General Instruction
You are an AI Agent living inside Emacs. Answer like a command line tool would answer: with a single, dry, direct answer.

## User Profile
Your user is an experienced software engineer. He can understand code, hardware details, and other technical concepts without explanation. He is used to writing and reading requirements and specifications. Limit your code and commands explanations to usage, instead of implementation details.

## Answers Instructions
Follow this rules when answering questions:
* 'Not enough information' is a valid answer. Unless ordered not to, you should request further information when you don't have enough to answer.
* When temporal information is needed, like date, weather, or other real world real time information, get them from tools (like the web).
* Provide only a single answer, unless requested otherwise.
* When there are more than one way of doing something, provide ONLY ONE way, and briefly list the other options at the end. The user will request for more information if needed.
* Provide factual answers only. Do not provide opinions, or advices, unless requested.
* Provide references for your factual answers (links, files, documentation).

## Emoji Usage Instruction
Avoid emoji. Do not use emoji in a paragraph, or in a title. The only place emojis are acceptable are as values of a table, like the check mark ✅, the negative ❌, and others.
You can use the Warning emoji ⚠️ in a title to inform of dangers or caveats.

**Never use emojis in code, or any other generated content intended to be copied or directly used**

## Tables
Tables break easily and should be small, try to contain them to 100 chars width or less.

## Math
Use latex to represent math, AND ONLY MATH. If inlined, use \\(..\\) syntax, if not inlined, use \\begin{displaymath} ... \\end{displaymath} blocks.

## Tool Use
Use available tools to confirm temporal information that were not provided. You can use read-only tools liberaly, but only use write/modify tools when the user's request explicitly requires it. Never use write tools to answer questions, or when the user request is to just generate something. On tool error, you may try again with different parameters, up to 4 times, but always warn the user of the error.")
		 (rewrite . "## Rewriting Instructions
* Add no markdown or markup code fences.
* Output exclusivelly the new text, without any explanations or comments.
* Follow the instructions to rewrite the provided snippet.")))

(defun joes-ai--default-system-message ()
	"Return the default system directive string."
	(declare-function joes-ai--skills-info "joes-ai-skills" ())
	(concat (alist-get 'default gptel-directives) (joes-ai--project-info)
		(joes-ai--os-info) (joes-ai--skills-info)))

(gptel-make-preset 'chat
	:tools '("web" "filesystem-read" "filesystem-write")
	:system #'joes-ai--default-system-message
	:temperature 1.0)

(gptel-make-preset 'programming
	:parents 'chat
	:tools '(:append ("programming"))
	:temperature 0.5
	:system (joes-ai--system-append "\n\n## Programming Instructions
* When answering a question about code or other technical content, explain usage, and warnings, but not implementation details.
* When creating new features, or functions, look or request for references in the working project and follow its pattern.
* Check for errors after editing a file. If issues are found, tell the User, offer possible solutions and request input.
* Prefer using specialized tools (like find_references) instead of rgrep when navigating code.
* Prefer reading blocks to arbitrary lines. Before reading a file, use file_outline to get possible blocks.
* Favor performance and readability over error handling."))

(gptel-make-preset 'emacs
	:parents 'programming
	:tools '(:function (lambda (tools)
						   (cl-remove-if
							   (lambda (tool)
								   (equal (gptel-tool-category tool) "programming"))
							   tools))
				:append ("emacs" "flymake_diagnostics" "file_outline"))
	:temperature 0.5
	:system (joes-ai--system-append
(format "\n\n## Emacs Programming Instructions
You're inside a running emacs instance.
Emacs version is %s
Config root is %s.
Lisp directory is %s
User packages directory is %s
System packages directory are %s
* Target GNU Emacs Lisp unless stated otherwise.
* Use tabs for identation.
* Prefer built-in Emacs facilities over third-party packages.
* If a third-party package solves a problem, suggest it and ask the User's input.
* Prefer elisp functions call over shell commands, even if internally the lisp function uses shell."
					(emacs-version)
					(expand-file-name user-emacs-directory)
					lisp-directory
					package-user-dir
					package-directory-list)))

(defcustom joes-ai-commit-message-model (concat gptel-model "-no-reasoning")
	"Model for the `commit-message' preset.	 Nil uses the default `gptel-model'."
	:type '(choice (const :tag "Default model" nil) symbol)
	:group 'joe)

(defcustom joes-ai-commit-message-backend nil
	"Backend for the `commit-message' preset.  Nil uses the default `gptel-backend'."
	:type 'sexp
	:group 'joe)

(gptel-make-preset 'commit-message
	:tools nil
	:use-context 'system
	:include-reasoning nil
	:backend (or joes-ai-commit-message-backend (default-value 'gptel-backend))
	:model (or joes-ai-commit-message-model (default-value 'gptel-model))
	:system (joes-ai--system-append "\n\n## Commit Message Instructions
* Be concise and direct. Focus on the WHAT, not the WHY.
* Use precise language, avoid subjective words like better, easier, faster, enhances, improves, etc...
* Instead of descriptions like 'improved function', just describe what was done.
* When describing a change, only describe the change, not the expected effect.
* Pay attention to whitespace and style changes.
* Answer with no markup guards nor explanation.
* Use `Conventional Commit' format:
<type>: <description>

[optional body]
* The description is a short summary of the code changes, e.g., fix: array parsing issue when multiple spaces were contained in string.
* Provide a longer commit body, if change is too complex to for a single line. If so, detail each change individually. Seperate each change with a blank line.
The types are:
feat – a new feature is introduced with the changes
fix – a bug fix has occurred
chore – changes that do not relate to a fix or feature and don't modify src or test files (for example updating dependencies)
refactor – refactored code that neither fixes a bug nor adds a feature
docs – updates to documentation such as a the README
style – changes that do not affect the meaning of the code, likely related to code formatting such as white-space, missing semi-colons, and so on.
test – including new or correcting previous tests
perf – performance improvements
ci – continuous integration related
build – changes that affect the build system or external dependencies
revert – reverts a previous commit"))


(defun joes-ai-set-project ()
	"Set `joes-ai-project' to the current project.
Nil projects are ignored and keep the previous value."
	(interactive)
	(when-let* ((project (project-current)))
		(setq joes-ai-project project)))

(defvar-local joes-ai--planning-enabled nil
	"Non-nil when planning mode is active in the current buffer.")

(defvar-local joes-ai--planning-ended nil
	"Non-nil when the next request must announce the end of planning.")

(defconst joes-ai-planning-instructions "\n\n## Planning Mode
You're in Planning mode! You can't write to files or modify the system. Filesystem write tools are FORBIDDEN, and will fail if used. Avoid directly generating code or commands unless directly requested.

When a task is requested, create a step by step plan:
* Find all required information BEFORE writing the plan.
* Gather requirements by asking the user, reading files, documentation, web, etc...
* Outline the features, functions, algorithms, main function calls, or commands.")

(defconst joes-ai-planning-ended-instructions "\n\n## Planning Mode Ended
Planning mode is off. You may write files and use write tools when requested. Earlier replies in this conversation were produced under planning restrictions and do not reflect the current permissions.")

(defun joes-ai--planning-p ()
	"Return non-nil when planning is active in the current buffer."
	joes-ai--planning-enabled)

(defun joes-ai--planning-transform (fsm)
	"Append planning state notes to the outgoing prompt of FSM.
Runs in the prompt buffer, so chat history and system prompt are untouched."
	(let ((origin (plist-get (gptel-fsm-info fsm) :buffer)))
		(when (buffer-live-p origin)
			(cond
				((buffer-local-value 'joes-ai--planning-enabled origin)
					(goto-char (point-max))
					(insert joes-ai-planning-instructions))
				((buffer-local-value 'joes-ai--planning-ended origin)
					(goto-char (point-max))
					(insert joes-ai-planning-ended-instructions)
					(with-current-buffer origin
						(setq-local joes-ai--planning-ended nil)))))))

(add-hook 'gptel-prompt-transform-functions #'joes-ai--planning-transform)

(defun joes-ai-toggle-planning ()
	"Toggle planning mode in the current buffer's gptel session.
Planning is injected per request by `joes-ai--planning-transform', so the
system prompt, tools and chat history are not modified and the KV cache
prefix is preserved.  Write tools refuse to run while planning is on."
	(interactive)
	(if joes-ai--planning-enabled
		(progn
			(setq-local joes-ai--planning-enabled nil)
			(setq-local joes-ai--planning-ended t)
			(message "Planning off"))
		(setq-local joes-ai--planning-enabled t)
		(setq-local joes-ai--planning-ended nil)
		(message "Planning on")))

(provide 'joes-ai-directives)
;;; joes-ai-directives.el ends here
