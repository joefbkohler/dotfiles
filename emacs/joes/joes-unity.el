;;; joes-unity.el --- dape configuration for Unity debugging	 -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Joe Köhler

;; Author: Joe Köhler <joe.fb.kohler@gmail.com>
;; Keywords: debug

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

(require 'dape)
(require 'json)

(defvar joes-unity-project-paths nil
	"List of known Unity project root directories.")

(defun joes-unity-project-path ()
	"Return the Unity project root that contains the current file.
Search `joes-unity-project-paths' for a root containing the current
file.  If none matches, prompt for a project root, add it to
`joes-unity-project-paths', and return it."
	(let ((file (or buffer-file-name default-directory)))
		(or (seq-find (lambda (root) (file-in-directory-p file root))
				joes-unity-project-paths)
			(let ((root (file-name-as-directory
							(expand-file-name
								(read-directory-name
									"Unity project root: "
									(file-name-directory file) nil t)))))
				(add-to-list 'joes-unity-project-paths root)
				root))))

(defun joes-unity-endpoint ()
	"Return the VSTU debugger endpoint of the Unity Editor for the project.
The port is 56000 plus the Editor process ID modulo 1000, as read from
Library/EditorInstance.json under the Unity project root."
	(let* ((root (joes-unity-project-path))
			  (json (expand-file-name "Library/EditorInstance.json" root)))
		(unless (file-exists-p json)
			(user-error "Unity Editor instance file not found: %s" json))
		(let ((pid (alist-get 'process_id (json-read-file json))))
			(unless (integerp pid)
				(user-error "No process_id in %s" json))
			(format "127.0.0.1:%d" (+ 56000 (mod pid 1000))))))

(add-to-list 'dape-configs
	`(unity-attach
		 modes (csharp-mode csharp-ts-mode)
		 command "dotnet"
		 command-args
		 ,(lambda ()
				(list (or (car (directory-files-recursively
									 (expand-file-name "~/.vscode/extensions/")
									 "UnityDebugAdapter\\.dll"))
							(user-error "UnityDebugAdapter.dll not found under ~/.vscode/extensions"))))
		 :type "vstuc"
		 :request "attach"
		 :projectPath ,(lambda () (joes-unity-project-path))
		 :endPoint ,(lambda () (joes-unity-endpoint))))

(provide 'joes-unity)
;;; joes-unity.el ends here
