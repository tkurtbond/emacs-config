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

;;; Code:

(require 'eglot)

(defgroup oberon-pocls nil
  "Connect `oberon-mode' to the pocls language server."
  :group 'languages
  :prefix "oberon-pocls-")

(defcustom oberon-pocls-command '("pocls")
  "Command that starts pocls, as a program name followed by its arguments."
  :type '(repeat string))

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
  "Return the command for eglot to start pocls with."
  oberon-pocls-command)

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

(provide 'oberon-pocls)

;;; oberon-pocls.el ends here
