;;; oberon-pocls.el --- Connect oberon-mode to the pocls language server  -*- lexical-binding: t -*-

;; Copyright (C) 2026 T. Kurt Bond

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

;; Uses eglot (built into Emacs 29 and later) to connect `oberon-mode'
;; buffers to pocls, the language server for the Peaseblossom Oberon
;; Compiler (poc).  pocls gives poc's errors as you type (through
;; flymake), hover (through eldoc), go to definition (M-.) and an
;; outline of the module.
;;
;; Load it after oberon-mode:
;;
;;   (with-eval-after-load "oberon"
;;     (load "/path/to/oberon-pocls.el"))
;;
;; pocls's own settings (importPath, arguments, strict, ...) go in a
;; `.pocls.json' at the project's root, or in
;; `eglot-workspace-configuration' under :pocls.  See pocls's README,
;; at <https://github.com/tkurtbond/pocls>.
;;
;; By default the M-x imenu index stays the one from oberon-defun.el
;; (or oberon-mode's own), and eglot leaves imenu alone; set
;; `oberon-pocls-use-server-imenu' to use pocls's outline instead.
;;
;; When a module's source is not found (a library in poc's
;; installation has none), M-. opens the read-only M.Def that pocls
;; writes from poc -show-module; eglot is not started in it.
;;
;; Two servers speak the same protocol and give the same answers:
;; pocls, in Python, and poclso, the same server written in Oberon-2
;; (pocls's PLAN.md, D4).  `oberon-pocls-server' chooses which one is
;; started, and M-x oberon-pocls-choose-server switches the current
;; project's to the other.
;;
;; A server that exits without being asked to (poclso stops on a
;; trap) is started again by eglot, as `eglot-autoreconnect' says: by
;; default when it had run for 3 seconds or more, so one that dies at
;; once is not started over and over.
;;
;; M-x eglot-rename renames a name within its module, and pocls
;; refuses an exported one.  C-c C-r
;; (`oberon-pocls-rename-across-project') renames a name, exported or
;; not, in every module of the project that names it: it lists the
;; modules and how many places in each, and asks first.

;;; Code:

(require 'eglot)

(defgroup oberon-pocls nil
  "Connect `oberon-mode' to the pocls language server."
  :group 'languages
  :prefix "oberon-pocls-")

(defcustom oberon-pocls-server 'pocls
  "Which language server to start: pocls (Python) or poclso (Oberon-2).
Either is found on `exec-path' by its name.  `oberon-pocls-command',
when set, is started instead."
  :type '(choice (const :tag "pocls, in Python" pocls)
                 (const :tag "poclso, in Oberon-2" poclso)))

(defcustom oberon-pocls-command nil
  "Command that starts the server, as a program name followed by its arguments.
If nil, the server `oberon-pocls-server' names is started."
  :type '(choice (const :tag "The server `oberon-pocls-server' names" nil)
                 (repeat string)))

(defcustom oberon-pocls-start-automatically t
  "If non-nil, start eglot in every `oberon-mode' buffer.
If nil, start it by hand with \\[eglot]."
  :type 'boolean)

(defcustom oberon-pocls-use-server-imenu nil
  "If non-nil, M-x imenu uses pocls's outline of the module.
If nil, eglot leaves imenu alone, so it keeps the index that
oberon-defun.el (or `oberon-mode') sets up."
  :type 'boolean)

(defun oberon-pocls--contact (&optional _interactive)
  "Return the command for eglot to start the server with."
  (or oberon-pocls-command
      (list (symbol-name oberon-pocls-server))))

(add-to-list 'eglot-server-programs
             '(oberon-mode . oberon-pocls--contact))

(defconst oberon-pocls--interface-mark "(* pocls: "
  "How a module's interface that pocls wrote from poc -show-module begins.
M-. opens one when a module's source is not found; pocls never checks
it, so no server is started for it.")

(defun oberon-pocls--interface-p ()
  "Return non-nil if the current buffer is an interface pocls wrote."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (looking-at-p (regexp-quote oberon-pocls--interface-mark)))))

(defun oberon-pocls--setup ()
  "Set up the current `oberon-mode' buffer for pocls."
  (unless oberon-pocls-use-server-imenu
    (setq-local eglot-stay-out-of (cons 'imenu eglot-stay-out-of)))
  (when (and oberon-pocls-start-automatically
             (not (oberon-pocls--interface-p)))
    ;; oberon-mode runs its hook with `run-hooks', not `run-mode-hooks',
    ;; so `after-change-major-mode-hook' never runs, and with it eglot's
    ;; own step that joins a new buffer to its project's server; then
    ;; `eglot-ensure' would start another server for every file opened.
    ;; Take that step here: with no server yet it does nothing.
    (eglot--maybe-activate-editing-mode)
    (eglot-ensure)))

(add-hook 'oberon-mode-hook #'oberon-pocls--setup)

(defun oberon-pocls-choose-server (server)
  "Use SERVER, pocls or poclso, from now on, and for the current project.
Sets `oberon-pocls-server' (for this session; customize it to keep
it), and when the current buffer's project has a server, shuts it
down and starts SERVER for it.  Does nothing more while
`oberon-pocls-command' is set, which is started in its place."
  (interactive
   (list (intern (completing-read
                  (format "Server (now %s): " oberon-pocls-server)
                  '("pocls" "poclso") nil t nil nil
                  (if (eq oberon-pocls-server 'pocls) "poclso" "pocls")))))
  (setq oberon-pocls-server server)
  (if oberon-pocls-command
      (message "oberon-pocls-command is set: %s is started, not %s"
               (car oberon-pocls-command) server)
    (let ((current (eglot-current-server)))
      (when current
        (eglot-shutdown current)
        (apply #'eglot (eglot--guess-contact))))))

(defconst oberon-pocls--rename-command "pocls.renameAcrossProject"
  "pocls's command that renames a name across the project.")

(defun oberon-pocls--execute (server arguments)
  "Ask SERVER to run pocls's rename command with ARGUMENTS, a plist.
Return its answer."
  (let ((arguments (vector arguments)))
    (if (fboundp 'eglot-execute)        ; Emacs 30
        (eglot-execute server (list :command oberon-pocls--rename-command
                                    :arguments arguments))
      (eglot-execute-command server oberon-pocls--rename-command arguments))))

(defvar eglot-confirm-server-initiated-edits) ; Emacs 29's name

(defun oberon-pocls-rename-across-project (newname)
  "Rename the name at point to NEWNAME in every module of the project.
Unlike `eglot-rename', which pocls keeps within one module, this
renames an exported name too, and a type-bound procedure with those
of other modules that override it or that it overrides.  It lists
the modules that would change, and how many places in each, and asks
before changing them.  Code outside the project, such as another
program that imports the module, is not seen."
  (interactive
   (let ((name (thing-at-point 'symbol t)))
     (list (read-from-minibuffer
            (format "Rename `%s' across the project to: " (or name "unknown name"))
            nil nil nil nil name))))
  (let* ((server (eglot--current-server-or-lose))
         (where (eglot--TextDocumentPositionParams))
         (preview (oberon-pocls--execute
                   server (append where (list :newName newname :preview t))))
         (name (plist-get preview :name))
         (places (plist-get preview :places)))
    (if (zerop places)
        (message "Nothing to rename")
      (when (yes-or-no-p
             (format "Rename %s to %s in %d place%s:\n%s\
Code outside the project is not seen.  Rename? "
                     name newname places (if (= places 1) "" "s")
                     (mapconcat (lambda (m)
                                  (format "  %s (%d)\n"
                                          (file-relative-name (plist-get m :path))
                                          (plist-get m :count)))
                                (plist-get preview :modules) "")))
        ;; Asked above: pocls's workspace/applyEdit is applied as it is.
        (let ((eglot-confirm-server-edits nil)
              (eglot-confirm-server-initiated-edits nil))
          (oberon-pocls--execute
           server (append where (list :newName newname :expect places))))))))

(define-key oberon-mode-map (kbd "C-c C-r") #'oberon-pocls-rename-across-project)

(provide 'oberon-pocls)

;;; oberon-pocls.el ends here
