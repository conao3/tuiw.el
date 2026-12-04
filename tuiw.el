;;; tuiw.el --- Integration for tuiw  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/tuiw.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Use `M-x tuiw-list' to view and control sessions created by the tuiw
;; command-line tool.  Use `M-x tuiw-create' to start a session.


;;; Code:

(require 'ansi-color)
(require 'json)
(require 'subr-x)
(require 'tabulated-list)


;;; Customization

(defgroup tuiw nil
  "Integration for tuiw."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/tuiw.el"))

(defcustom tuiw-executable "tuiw"
  "Path to tuiw executable."
  :type 'string
  :group 'tuiw)

(defcustom tuiw-terminal-backend 'vterm
  "Terminal backend for attaching to tuiw sessions."
  :type '(choice (const :tag "vterm" vterm))
  :group 'tuiw)

(defcustom tuiw-view-ansi-color t
  "If non-nil, apply ANSI color codes in `tuiw-view' buffer."
  :type 'boolean
  :group 'tuiw)

(defcustom tuiw-send-separator ";; --- >8 ---"
  "Separator line for `tuiw-send-with-temp-buffer'.
Only text below this line will be sent to the session."
  :type 'string
  :group 'tuiw)



;;; Core Functions

(defun tuiw--call (&rest args)
  "Call tuiw with ARGS and return output as string.
Signal an error when tuiw exits with a non-zero status."
  (tuiw--check-output (apply #'tuiw--call-process tuiw-executable args)
                      "Tuiw" args))

(defun tuiw--call-process (program &rest args)
  "Call PROGRAM with ARGS and return its status and output as a cons."
  (with-temp-buffer
    (cons (apply #'call-process program nil t nil args) (buffer-string))))

(defun tuiw--check-output (result name args)
  "Return the output in RESULT, or report failure of NAME with ARGS."
  (unless (eq (car result) 0)
    (error "%s %s failed (%s): %s"
           name (string-join args " ") (car result) (string-trim (cdr result))))
  (cdr result))

(defun tuiw--call-json (&rest args)
  "Call tuiw with ARGS and return its JSON output as an alist.
Keys are the PascalCase output keys of tuiw as strings."
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'string))
    (json-read-from-string (apply #'tuiw--call args))))

(defun tuiw--create (command &optional cwd)
  "Create a new tuiw session running COMMAND.
Optional CWD specifies the working directory.
Return session ID."
  (cdr (assoc "SessionId"
              (apply #'tuiw--call-json
                     "session" "create-session" "--command" command
                     (when cwd (list "--cwd" cwd))))))

(defun tuiw--send (session-id keys &optional no-newline)
  "Send KEYS to SESSION-ID.
If NO-NEWLINE is non-nil, do not append newline."
  (let ((newline-flag (if no-newline "--no-newline" "--newline")))
    (if (string-prefix-p "-" keys)
        (tuiw--call "session" "send-keys" "--session-id" session-id
                    (concat "--keys=" keys) newline-flag)
      (tuiw--call "session" "send-keys" "--session-id" session-id
                  "--keys" keys newline-flag))))

(defun tuiw--send-text (session-id text)
  "Send TEXT literally to SESSION-ID, followed by Enter."
  (let* ((args (list "session" "send-keys" "--session-id" session-id "--text" text))
         (result (apply #'tuiw--call-process tuiw-executable args)))
    (if (and (eq (car result) 252)
             (string-match-p "^error: unexpected argument '--text' found$" (cdr result)))
        (tuiw--send-text-with-tmux session-id text)
      (tuiw--check-output result "Tuiw" args))))

(defun tuiw--send-text-with-tmux (session-id text)
  "Send TEXT and Enter to SESSION-ID for older tuiw releases."
  (let* ((target (concat "=tuiw-" session-id ":"))
         ;; tmux treats a trailing semicolon as a command separator.
         (input (if (string-suffix-p ";" text)
                    (concat (substring text 0 -1) "\\;")
                  text))
         (literal (list "send-keys" "-t" target "-l" "--" input))
         (enter (list "send-keys" "-t" target "Enter")))
    (tuiw--check-output (apply #'tuiw--call-process "tmux" literal) "tmux" literal)
    (tuiw--check-output (apply #'tuiw--call-process "tmux" enter) "tmux" enter)))

(defun tuiw--list ()
  "List all tuiw sessions.
Return list of (session-id command cwd)."
  (mapcar (lambda (session)
            (list (cdr (assoc "SessionId" session))
                  (cdr (assoc "Command" session))
                  (cdr (assoc "Cwd" session))))
          (cdr (assoc "Sessions" (tuiw--call-json "session" "list-sessions")))))

(defun tuiw--list-session-ids ()
  "List all tuiw session IDs."
  (mapcar #'car (tuiw--list)))

(defun tuiw--read-session (prompt)
  "Read a session ID with PROMPT using completion with annotations."
  (let* ((sessions (tuiw--list))
         (annotate (lambda (id)
                     (when-let* ((entry (assoc id sessions)))
                       (format "  %s [%s]" (nth 1 entry) (nth 2 entry)))))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata (annotation-function . ,annotate))
                    (complete-with-action action (mapcar #'car sessions) string pred)))))
    (completing-read prompt table nil t)))

(defun tuiw--view (session-id &optional no-color)
  "View output of SESSION-ID.
If NO-COLOR is non-nil, strip ANSI color codes."
  (cdr (assoc "Screen"
              (tuiw--call-json "session" "get-screen" "--session-id" session-id
                               (if no-color "--no-color" "--color")))))

(defun tuiw--close (session-id)
  "Close SESSION-ID."
  (tuiw--call "session" "delete-session" "--session-id" session-id))

(defun tuiw--screen (session-id)
  "Return a displayable snapshot of SESSION-ID's screen."
  (let ((screen (tuiw--view session-id (not tuiw-view-ansi-color)))
        (ansi-color-context nil))
    (if tuiw-view-ansi-color (ansi-color-apply screen) screen)))



;;; Interactive Commands

(defvar-local tuiw-view--session-id nil)

;;;###autoload
(defun tuiw-create (command &optional cwd)
  "Run COMMAND in a new tuiw session interactively.
With prefix argument, prompt for working directory CWD."
  (interactive
   (list (read-string "Command: ")
         (when current-prefix-arg
           (read-directory-name "Directory: "))))
  (let ((session-id (tuiw--create command cwd)))
    (message "Created tuiw session: %s" session-id)
    session-id))

;;;###autoload
(defun tuiw-view (session-id)
  "Show output of SESSION-ID in a buffer.
Use \\[revert-buffer] in that buffer to fetch a fresh screen."
  (interactive (list (tuiw--read-session "Session: ")))
  (let ((screen (tuiw--screen session-id))
        (buf (get-buffer-create (format "*tuiw:%s*" session-id))))
    (with-current-buffer buf
      (unless (derived-mode-p 'tuiw-view-mode)
        (tuiw-view-mode))
      (setq tuiw-view--session-id session-id)
      (tuiw-view--replace-screen screen))
    (display-buffer buf)))

(define-derived-mode tuiw-view-mode special-mode "Tuiw-View"
  "Major mode for viewing a tuiw session screen.
Use \\[revert-buffer] to fetch the current screen."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'tuiw-view--revert))

(defun tuiw-view--replace-screen (screen)
  "Replace the current buffer's contents with SCREEN."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert screen)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun tuiw-view--revert (_ignore-auto _noconfirm)
  "Fetch the screen for the current buffer's session."
  (let ((screen (tuiw--screen tuiw-view--session-id))
        (line (line-number-at-pos))
        (column (current-column)))
    (tuiw-view--replace-screen screen)
    (forward-line (1- line))
    (move-to-column column)))

;;;###autoload
(defun tuiw-send (session-id keys)
  "Send KEYS to SESSION-ID interactively."
  (interactive
   (list (tuiw--read-session "Session: ")
         (read-string "Keys: ")))
  (tuiw--send session-id keys)
  (message "Sent keys to %s" session-id))

;;;###autoload
(defun tuiw-close (session-id)
  "Close SESSION-ID interactively."
  (interactive (list (tuiw--read-session "Session: ")))
  (tuiw--close session-id)
  (message "Closed session: %s" session-id))


;;; Send Buffer Mode

(defvar-local tuiw-send-with-temp-buffer--session-id nil)
(defvar-local tuiw-send-with-temp-buffer--input-start nil)

(defvar tuiw-send-with-temp-buffer-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'tuiw-send-with-temp-buffer-commit)
    (define-key map (kbd "C-c C-k") #'tuiw-send-with-temp-buffer-cancel)
    map))

(define-derived-mode tuiw-send-with-temp-buffer-mode text-mode "Tuiw-Send"
  "Mode for composing text to send to tuiw session.
\\<tuiw-send-with-temp-buffer-mode-map>
\\[tuiw-send-with-temp-buffer-commit] to send, \\[tuiw-send-with-temp-buffer-cancel] to cancel."
  (setq-local header-line-format
              (substitute-command-keys
               "Compose text to send. \\[tuiw-send-with-temp-buffer-commit] to send, \\[tuiw-send-with-temp-buffer-cancel] to cancel"))
  (setq-local truncate-lines t))

(defun tuiw-send-with-temp-buffer-commit ()
  "Send buffer contents to the tuiw session."
  (interactive)
  (let ((content (save-restriction
                   (widen)
                   (buffer-substring-no-properties
                    (or tuiw-send-with-temp-buffer--input-start (point-min))
                    (point-max))))
        (session-id tuiw-send-with-temp-buffer--session-id))
    (tuiw--send-text session-id content)
    (message "Sent to %s" session-id)
    (quit-window t)))

(defun tuiw-send-with-temp-buffer-cancel ()
  "Cancel sending and close the buffer."
  (interactive)
  (quit-window t))

;;;###autoload
(defun tuiw-send-with-temp-buffer (session-id)
  "Open a buffer to compose text to send to SESSION-ID.
Resume an existing draft for the same session."
  (interactive (list (tuiw--read-session "Session: ")))
  (let* ((name (format "*tuiw--send:%s*" session-id))
         (buf (get-buffer name)))
    (unless buf
      (let ((screen (tuiw--screen session-id)))
        (setq buf (get-buffer-create name))
        (with-current-buffer buf
          (tuiw-send-with-temp-buffer-mode)
          (insert screen "\n" tuiw-send-separator "\n")
          (setq tuiw-send-with-temp-buffer--session-id session-id
                tuiw-send-with-temp-buffer--input-start (point))
          (add-text-properties (point-min) (point)
                               '(read-only t front-sticky (read-only)
                                 rear-nonsticky (read-only)))
          (setq buffer-undo-list nil)
          (set-buffer-modified-p nil))))
    (pop-to-buffer buf)))


;;; List Session Mode

(defvar tuiw-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'tuiw-list-show)
    (define-key map (kbd "s") #'tuiw-list-send)
    (define-key map (kbd "i") #'tuiw-list-send-with-temp-buffer)
    (define-key map (kbd "d") #'tuiw-list-close)
    (define-key map (kbd "g") #'tuiw-list-refresh)
    (define-key map (kbd "a") #'tuiw-list-attach)
    map))

(define-derived-mode tuiw-list-mode tabulated-list-mode "Tuiw-List"
  "Major mode for listing tuiw sessions."
  (setq tabulated-list-format [("ID" 10 t)
                               ("Command" 40 t)
                               ("Directory" 40 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun tuiw-list-refresh ()
  "Refresh tuiw session list."
  (interactive)
  (setq tabulated-list-entries
        (mapcar (lambda (entry)
                  (list (car entry)
                        (vector (nth 0 entry)
                                (or (nth 1 entry) "")
                                (or (nth 2 entry) ""))))
                (tuiw--list)))
  (tabulated-list-print t))

(defun tuiw-list--get-id ()
  "Get session ID at point."
  (tabulated-list-get-id))

(defun tuiw-list-show ()
  "Show output of session at point."
  (interactive)
  (when-let* ((id (tuiw-list--get-id)))
    (tuiw-view id)))

(defun tuiw-list-send (keys)
  "Send KEYS to session at point."
  (interactive "sKeys: ")
  (when-let* ((id (tuiw-list--get-id)))
    (tuiw--send id keys)
    (message "Sent keys to %s" id)))

(defun tuiw-list-send-with-temp-buffer ()
  "Open a buffer to compose text to send to session at point."
  (interactive)
  (when-let* ((id (tuiw-list--get-id)))
    (tuiw-send-with-temp-buffer id)))

(defun tuiw-list-close ()
  "Close session at point."
  (interactive)
  (when-let* ((id (tuiw-list--get-id)))
    (tuiw--close id)
    (tuiw-list-refresh)))

(defun tuiw-list-attach ()
  "Attach to session at point using vterm."
  (interactive)
  (when-let* ((id (tuiw-list--get-id)))
    (tuiw-attach id)))

;;;###autoload
(defun tuiw-list ()
  "Display tuiw sessions in a tabulated list."
  (interactive)
  (let ((buf (get-buffer-create "*tuiw-sessions*")))
    (with-current-buffer buf
      (tuiw-list-mode)
      (tuiw-list-refresh))
    (pop-to-buffer buf)))



;;; Terminal Integration

(declare-function vterm "vterm")
(declare-function vterm-send-string "vterm")
(declare-function vterm-send-return "vterm")

(defun tuiw-attach--vterm (session-id)
  "Attach to tuiw SESSION-ID using vterm."
  (unless (require 'vterm nil t)
    (user-error "Install vterm to attach to tuiw sessions"))
  (vterm (format "*tuiw-vterm:%s*" session-id))
  (vterm-send-string
   (format "exec tmux attach -t %s"
           (shell-quote-argument (concat "=tuiw-" session-id))))
  (vterm-send-return))

;;;###autoload
(defun tuiw-attach (session-id)
  "Attach to tuiw SESSION-ID using terminal backend."
  (interactive (list (tuiw--read-session "Session: ")))
  (pcase tuiw-terminal-backend
    ('vterm (tuiw-attach--vterm session-id))
    (_ (error "Unknown terminal backend: %s" tuiw-terminal-backend))))

(provide 'tuiw)

;;; tuiw.el ends here
