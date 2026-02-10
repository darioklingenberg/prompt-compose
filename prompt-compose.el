;;; prompt-compose.el --- Compose prompts in a buffer for terminal AI tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Dario Klingenberg
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (markdown-mode "2.6"))
;; Keywords: tools, convenience, ai
;; URL: https://github.com/darioklingenberg/prompt-compose

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; Compose prompts for terminal-based AI tools (Claude Code, Goose, etc.)
;; in a proper Emacs buffer with full editing support, then send them back
;; to the terminal.
;;
;; Instead of typing directly in the terminal, open a compose buffer with
;; markdown highlighting and your usual keybindings.  When done, press
;; C-c C-c to send or C-c C-k to cancel.
;;
;; The package uses a pluggable backend system.  Built-in backends are
;; provided for claude-code-ide and goose.el, and new backends can be
;; registered via `prompt-compose-register-backend'.
;;
;; Usage:
;;   M-x prompt-compose          — auto-detect backend and open compose buffer
;;   M-x prompt-compose-send     — send compose buffer contents
;;   M-x prompt-compose-cancel   — cancel and close compose buffer

;;; Code:

(require 'cl-lib)

;; External declarations
(declare-function claude-code-ide--get-buffer-name "claude-code-ide" (&optional directory))
(declare-function claude-code-ide-send-prompt "claude-code-ide" (&optional prompt))
(declare-function claude-code-ide--terminal-send-string "claude-code-ide" (string))
(declare-function vterm-send-key "vterm" (key &optional shift meta ctrl accept))
(declare-function vterm-send-string "vterm" (string))
(declare-function vterm-send-return "vterm" ())
(declare-function evil-local-set-key "evil-core" (state key def))

(defvar goose--last-label)
(defvar goose-default-buffer-name)
(defvar eat-terminal)

;;; Customization

(defgroup prompt-compose nil
  "Compose prompts in a buffer for terminal AI tools."
  :group 'tools
  :prefix "prompt-compose-")

(defcustom prompt-compose-window-height 10
  "Height of the compose buffer window."
  :type 'integer
  :group 'prompt-compose)

(defcustom prompt-compose-display-function
  #'prompt-compose--default-display
  "Function to display the compose buffer.
Called with one argument, the buffer to display."
  :type 'function
  :group 'prompt-compose)

(defcustom prompt-compose-major-mode-function
  #'prompt-compose--default-major-mode
  "Function to set the major mode of the compose buffer.
Called with no arguments in the compose buffer."
  :type 'function
  :group 'prompt-compose)

(defcustom prompt-compose-header-line
  "Prompt compose | C-c C-c: send | C-c C-k: cancel"
  "Header line format for the compose buffer.
Set to nil to disable."
  :type '(choice string (const nil))
  :group 'prompt-compose)

;;; Backend struct and registry

(cl-defstruct prompt-compose-backend
  "Backend for a terminal AI tool.
NAME is a string identifier (e.g. \"claude-code\").
FIND-BUFFER is a function of no args returning a live buffer or nil.
SEND is a function of one arg (text) that sends the prompt.
GRAB-INPUT is a function of no args returning existing input text, or nil to skip.
CLEAR-INPUT is a function of no args that clears terminal input, or nil to skip.
COMPOSE-BUFFER-NAME is the name for the compose buffer."
  name
  find-buffer
  send
  grab-input
  clear-input
  compose-buffer-name)

(defvar prompt-compose-backends nil
  "Alist of registered backends.  Keys are name strings, values are
`prompt-compose-backend' structs.")

(defvar-local prompt-compose--current-backend nil
  "The backend associated with the current compose buffer.")

;;; Backend registration and detection

(defun prompt-compose-register-backend (backend)
  "Register BACKEND, a `prompt-compose-backend' struct.
Replaces any existing backend with the same name."
  (let ((name (prompt-compose-backend-name backend)))
    (setf (alist-get name prompt-compose-backends nil nil #'string=) backend)))

(defun prompt-compose--detect-backend ()
  "Try each registered backend's find-buffer and return the first that succeeds.
Returns the backend struct, or nil."
  (cl-loop for (_name . backend) in prompt-compose-backends
           when (condition-case nil
                    (let ((buf (funcall (prompt-compose-backend-find-buffer backend))))
                      (and buf (buffer-live-p buf)))
                  (error nil))
           return backend))

(defun prompt-compose--get-backend (name)
  "Return the backend struct for NAME, or signal an error."
  (or (alist-get name prompt-compose-backends nil nil #'string=)
      (user-error "No prompt-compose backend named %S" name)))

;;; Claude Code backend

(defun prompt-compose--claude-code-find-buffer ()
  "Find the Claude Code terminal buffer."
  (cond
   ((and (buffer-live-p (current-buffer))
         (string-prefix-p "*claude-code[" (buffer-name)))
    (current-buffer))
   ((fboundp 'claude-code-ide--get-buffer-name)
    (ignore-errors
      (get-buffer (claude-code-ide--get-buffer-name))))))

(defun prompt-compose--claude-code-send (text)
  "Send TEXT to the Claude Code terminal."
  (claude-code-ide-send-prompt text))

(defun prompt-compose--border-line-p (line)
  "Return non-nil if LINE is a Claude Code border/separator."
  (let ((cleaned (replace-regexp-in-string "[\0 \t\r ]" "" line)))
    (and (> (length cleaned) 2)
         (cl-every (lambda (ch) (<= #x2500 ch #x259F)) cleaned))))

(defun prompt-compose--status-line-p (line)
  "Return non-nil if LINE looks like a Claude Code status bar."
  (let ((trimmed (string-trim line)))
    (or (string-match-p "⏵" trimmed)
        (string-match-p "Context left" trimmed)
        (string-match-p "auto-compact" trimmed)
        (string-match-p "accept edits" trimmed)
        (string-match-p "shift+tab" trimmed))))

(defun prompt-compose--prompt-line-p (line)
  "Return non-nil if LINE looks like a Claude Code prompt line."
  (string-match-p "❯" line))

(defun prompt-compose--terminal-buffer-string ()
  "Return the visible screen text from the current terminal buffer.
For vterm buffers, temporarily enters copy mode to access screen content.
For eat and other terminals, reads the buffer directly."
  (if (and (derived-mode-p 'vterm-mode)
           (not (bound-and-true-p vterm-copy-mode)))
      (progn
        (vterm-copy-mode 1)
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (vterm-copy-mode -1)
          text))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun prompt-compose--grab-input-from-terminal (buf prompt-regexp prompt-strip-regexp &optional stop-line-p)
  "Grab existing input text from terminal BUF.
PROMPT-REGEXP identifies lines containing the prompt marker.
PROMPT-STRIP-REGEXP removes the prompt prefix from the first captured line.
STOP-LINE-P is an optional predicate for lines that end the input area."
  (when (and buf (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((raw (prompt-compose--terminal-buffer-string))
             (cleaned (replace-regexp-in-string "\0" "" raw))
             (all-lines (split-string cleaned "\n"))
             (prompt-idx nil))
        ;; Find the LAST prompt line
        (dotimes (i (length all-lines))
          (when (string-match-p prompt-regexp (nth i all-lines))
            (setq prompt-idx i)))
        (when prompt-idx
          (let ((input-lines '()))
            (cl-loop for i from prompt-idx below (length all-lines)
                     for line = (nth i all-lines)
                     if (and stop-line-p (funcall stop-line-p line))
                     return nil
                     else do (push line input-lines))
            (setq input-lines (nreverse input-lines))
            (when input-lines
              (setcar input-lines
                      (replace-regexp-in-string prompt-strip-regexp ""
                                                (car input-lines)))
              (setq input-lines (mapcar #'string-trim-right input-lines))
              (while (and input-lines
                          (string-empty-p (string-trim (car (last input-lines)))))
                (setq input-lines (butlast input-lines)))
              (let ((result (string-trim (string-join input-lines "\n"))))
                (unless (string-empty-p result)
                  result)))))))))

(defun prompt-compose--claude-code-grab-input ()
  "Grab the current input text from the Claude Code terminal buffer.
Parses the terminal layout to extract text between the prompt marker
and the border/status lines."
  (let* ((claude-buf (prompt-compose--claude-code-find-buffer))
         (text (prompt-compose--grab-input-from-terminal
                claude-buf
                "❯"
                ".*❯ ?"
                (lambda (line)
                  (or (prompt-compose--border-line-p line)
                      (prompt-compose--status-line-p line))))))
    (when text
      (with-current-buffer claude-buf
        (cond
         ((fboundp 'vterm-send-key)
          (vterm-send-key "c" nil nil t))
         ((and (boundp 'eat-terminal) eat-terminal
               (fboundp 'eat-term-send-string))
          (eat-term-send-string eat-terminal "\C-c")))
        (sit-for 0.2))
      text)))

(defun prompt-compose--claude-code-clear-input ()
  "Clear the current input in the Claude Code terminal (send Ctrl-C).
This is a no-op when grab-input already cleared; kept for manual use."
  (let ((buf (prompt-compose--claude-code-find-buffer)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (cond
         ((fboundp 'vterm-send-key)
          (vterm-send-key "c" nil nil t))
         ((and (boundp 'eat-terminal) eat-terminal
               (fboundp 'eat-term-send-string))
          (eat-term-send-string eat-terminal "\C-c")))
        (sit-for 0.2)))))

(defun prompt-compose--make-claude-code-backend ()
  "Create and return the Claude Code backend."
  (make-prompt-compose-backend
   :name "claude-code"
   :find-buffer #'prompt-compose--claude-code-find-buffer
   :send #'prompt-compose--claude-code-send
   :grab-input #'prompt-compose--claude-code-grab-input
   :clear-input #'prompt-compose--claude-code-clear-input
   :compose-buffer-name "*claude-compose*"))

;;; Goose backend

(defun prompt-compose--goose-find-buffer ()
  "Find the Goose terminal buffer."
  (when (and (boundp 'goose--last-label) goose--last-label
             (boundp 'goose-default-buffer-name))
    (get-buffer (format "%s<%s>" goose-default-buffer-name goose--last-label))))

(defun prompt-compose--goose-send (text)
  "Send TEXT to the Goose terminal."
  (let ((buf (prompt-compose--goose-find-buffer)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (vterm-send-string text)
        (vterm-send-key "j" nil nil :ctrl)))))

(defun prompt-compose--goose-grab-input ()
  "Grab the current input text from the Goose terminal buffer."
  (let* ((goose-buf (prompt-compose--goose-find-buffer))
         (text (prompt-compose--grab-input-from-terminal
                goose-buf
                "( O)>"
                ".*( O)> ?"
                nil)))
    (when text
      (with-current-buffer goose-buf
        (vterm-send-key "u" nil nil t) ;; Ctrl-U to clear input line
        (sit-for 0.2))
      text)))

(defun prompt-compose--make-goose-backend ()
  "Create and return the Goose backend."
  (make-prompt-compose-backend
   :name "goose"
   :find-buffer #'prompt-compose--goose-find-buffer
   :send #'prompt-compose--goose-send
   :grab-input #'prompt-compose--goose-grab-input
   :clear-input nil
   :compose-buffer-name "*goose-compose*"))

;;; Default backends setup

;;;###autoload
(defun prompt-compose-setup-default-backends ()
  "Register the built-in Claude Code and Goose backends."
  (prompt-compose-register-backend (prompt-compose--make-claude-code-backend))
  (prompt-compose-register-backend (prompt-compose--make-goose-backend)))

;;; Compose buffer mode and display

(defun prompt-compose--default-major-mode ()
  "Set the compose buffer major mode.
Uses `markdown-mode' if available, otherwise `text-mode'."
  (if (fboundp 'markdown-mode)
      (markdown-mode)
    (text-mode)))

(defun prompt-compose--default-display (buffer)
  "Display BUFFER at the bottom of the frame."
  (pop-to-buffer buffer
                 `((display-buffer-at-bottom)
                   (window-height . ,prompt-compose-window-height))))

(defvar prompt-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'prompt-compose-send)
    (define-key map (kbd "C-c C-k") #'prompt-compose-cancel)
    map)
  "Keymap for `prompt-compose-mode'.")

(define-minor-mode prompt-compose-mode
  "Minor mode for compose buffers.
Adds send/cancel keybindings on top of the major mode."
  :lighter " Compose"
  :keymap prompt-compose-mode-map
  (when prompt-compose-mode
    (when prompt-compose-header-line
      (setq-local header-line-format prompt-compose-header-line))
    (prompt-compose--setup-evil-bindings)))

(defun prompt-compose--setup-evil-bindings ()
  "Set up Evil keybindings in the compose buffer when Evil is loaded."
  (when (fboundp 'evil-local-set-key)
    (evil-local-set-key 'normal (kbd "q") #'prompt-compose-cancel)
    (evil-local-set-key 'normal (kbd "RET") #'prompt-compose-send)))

;;; Core functions

(defun prompt-compose--open (backend)
  "Open a compose buffer for BACKEND.
Grabs any existing input from the terminal if the backend supports it.
For backends where grab-input also clears the terminal (like Claude Code),
clear-input is not called again."
  (let* ((grab-fn (prompt-compose-backend-grab-input backend))
         (existing-input (when grab-fn (funcall grab-fn)))
         (buf-name (prompt-compose-backend-compose-buffer-name backend))
         (buf (get-buffer-create buf-name)))
    (with-current-buffer buf
      (erase-buffer)
      (funcall prompt-compose-major-mode-function)
      (prompt-compose-mode)
      (setq-local prompt-compose--current-backend backend)
      (when (and existing-input (not (string-empty-p existing-input)))
        (insert existing-input)
        (goto-char (point-max))))
    (funcall prompt-compose-display-function buf)))

;;;###autoload
(defun prompt-compose ()
  "Open a compose buffer, auto-detecting the backend.
Tries each registered backend until one finds its terminal buffer."
  (interactive)
  (let ((backend (prompt-compose--detect-backend)))
    (unless backend
      (user-error "No active AI terminal found.  Start Claude Code or Goose first"))
    (prompt-compose--open backend)))

;;;###autoload
(defun prompt-compose-claude-code ()
  "Open a compose buffer for Claude Code."
  (interactive)
  (prompt-compose--open (prompt-compose--get-backend "claude-code")))

;;;###autoload
(defun prompt-compose-goose ()
  "Open a compose buffer for Goose."
  (interactive)
  (prompt-compose--open (prompt-compose--get-backend "goose")))

;;;###autoload
(defun prompt-compose-send ()
  "Send the compose buffer contents to the backend and close."
  (interactive)
  (unless prompt-compose--current-backend
    (user-error "Not in a prompt-compose buffer"))
  (let ((text (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
    (when (string-empty-p text)
      (user-error "Empty prompt, nothing to send"))
    (let ((compose-buf (current-buffer))
          (send-fn (prompt-compose-backend-send prompt-compose--current-backend)))
      (funcall send-fn text)
      (quit-window t (get-buffer-window compose-buf)))))

;;;###autoload
(defun prompt-compose-cancel ()
  "Cancel and close the compose buffer."
  (interactive)
  (quit-window t))

(provide 'prompt-compose)
;;; prompt-compose.el ends here
