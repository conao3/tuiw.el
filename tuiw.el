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

(defcustom tuiw-view-auto-refresh-interval 2
  "Seconds between automatic updates in a visible session screen."
  :type 'number
  :group 'tuiw)

(defcustom tuiw-send-separator ";; --- >8 ---"
  "Separator line for `tuiw-send-with-temp-buffer'.
Only text below this line will be sent to the session."
  :type 'string
  :group 'tuiw)



;;; Core Functions

(define-error 'tuiw-error "Tuiw error")
(define-error 'tuiw-json-error "Invalid tuiw JSON response" 'tuiw-error)

(defun tuiw--local-directory ()
  "Return `default-directory' if local and accessible, or the home directory.
Remote directories are recognized without connecting to their host."
  (if (and (not (file-remote-p default-directory))
           (file-accessible-directory-p default-directory))
      default-directory
    (expand-file-name "~/")))

(defun tuiw--call-process (program &rest args)
  "Call PROGRAM with ARGS and return (STATUS STDOUT STDERR)."
  (let ((default-directory (tuiw--local-directory))
        (stderr-file (make-temp-file "tuiw-stderr-"))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (with-temp-buffer
          (let* ((status (apply #'call-process program nil
                                (list (current-buffer) stderr-file) nil args))
                 (stdout (buffer-string))
                 (stderr (with-temp-buffer
                           (insert-file-contents stderr-file)
                           (buffer-string))))
            (list status stdout stderr)))
      (delete-file stderr-file))))

(defun tuiw--check-output (result operation)
  "Return stdout from RESULT, or report failure of OPERATION."
  (unless (eq (car result) 0)
    (let ((stderr (string-trim (nth 2 result)))
          (stdout (string-trim (nth 1 result))))
      (signal 'tuiw-error
              (list (format "%s failed (%s): %s"
                            operation (car result)
                            (cond
                             ((not (string-empty-p stderr)) stderr)
                             ((not (string-empty-p stdout)) stdout)
                             (t "no diagnostic output")))))))
  (nth 1 result))

(defun tuiw--operation (args)
  "Name the CLI operation in ARGS without including input values."
  (format "Tuiw %s %s" (car args) (cadr args)))

(defun tuiw--call (&rest args)
  "Call tuiw with ARGS, returning stdout or signaling `tuiw-error'."
  (tuiw--check-output (apply #'tuiw--call-process tuiw-executable args)
                      (tuiw--operation args)))

(defun tuiw--call-json (&rest args)
  "Call tuiw with ARGS and return one JSON object with string keys.
Decode arrays as vectors so they can be distinguished from objects."
  (let ((output (apply #'tuiw--call args))
        (json-object-type 'alist)
        (json-array-type 'vector)
        (json-key-type 'string)
        (json-null :null)
        (json-false :false))
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (condition-case nil
          (progn
            (skip-chars-forward " \t\r\n")
            (unless (eq (char-after) ?{)
              (error "Expected a JSON object"))
            (let ((value (json-read)))
              (skip-chars-forward " \t\r\n")
              (unless (eobp)
                (error "Unexpected text after JSON object"))
              value))
        (error
         (signal 'tuiw-json-error
                 (list (format "%s did not return a single JSON object"
                               (tuiw--operation args)))))))))

(defun tuiw--json-field (object key predicate &optional nullable)
  "Read KEY from JSON OBJECT and validate it using PREDICATE.
If NULLABLE, return nil for an absent or null value."
  (unless (listp object)
    (signal 'tuiw-json-error (list "Expected a session object")))
  (let ((value (cdr (assoc key object))))
    (cond
     ((and nullable (memq value '(nil :null))) nil)
     ((funcall predicate value) value)
     (t (signal 'tuiw-json-error (list (format "Invalid or missing %s field" key)))))))

(defun tuiw--nonempty-string-p (value)
  "Return non-nil if VALUE is a nonempty string."
  (and (stringp value) (not (string-empty-p value))))

(defun tuiw--create (command &optional cwd)
  "Create a new tuiw session running COMMAND.
Optional CWD specifies the working directory, which must be local.
Return the session ID."
  (if cwd
      (when (file-remote-p (if (file-name-absolute-p cwd) cwd default-directory))
        (user-error "Tuiw sessions require a local directory: %s" cwd))
    (unless (or (file-remote-p default-directory)
                (file-accessible-directory-p default-directory))
      (user-error "Directory is not accessible: %s" default-directory)))
  (tuiw--json-field
   (apply #'tuiw--call-json "session" "create-session"
          (append (tuiw--value-args "--command" command)
                  (when cwd (tuiw--value-args "--cwd" (expand-file-name cwd)))))
   "SessionId" #'tuiw--nonempty-string-p))

(defun tuiw--value-args (option value)
  "Return CLI arguments passing VALUE to OPTION.
Use the equals form when VALUE might otherwise be read as an option."
  (if (string-prefix-p "-" value)
      (list (concat option "=" value))
    (list option value)))

(defun tuiw--send (session-id keys &optional no-newline)
  "Send KEYS to SESSION-ID.
If NO-NEWLINE is non-nil, do not append newline."
  (apply #'tuiw--call "session" "send-keys" "--session-id" session-id
         (append (tuiw--value-args "--keys" keys)
                 (list (if no-newline "--no-newline" "--newline")))))

(defun tuiw--unknown-text-option-p (result option)
  "Return non-nil if RESULT reports the legacy CLI rejecting OPTION."
  (let ((stderr (nth 2 result))
        (case-fold-search nil))
    (and (eq (car result) 252)
         (string-match-p
          (concat "^error: unexpected argument '"
                  (regexp-opt
                   (if (string-match-p "[\r\n]" option)
                       '("--text")
                     (list "--text" option)))
                  "' found\r?$")
          (if (string-empty-p (string-trim stderr)) (nth 1 result) stderr)))))

(defun tuiw--send-text (session-id text)
  "Send TEXT literally to SESSION-ID, followed by Enter."
  (let* ((text-args (tuiw--value-args "--text" text))
         (args (append (list "session" "send-keys" "--session-id" session-id)
                       text-args))
         (result (apply #'tuiw--call-process tuiw-executable args)))
    (if (tuiw--unknown-text-option-p result (car text-args))
        (tuiw--send-text-with-tmux session-id text)
      (tuiw--check-output result (tuiw--operation args)))))

(defun tuiw--send-text-with-tmux (session-id text)
  "Send TEXT and Enter to SESSION-ID for older tuiw releases."
  (let* ((target (concat "=tuiw-" session-id ":"))
         ;; tmux treats a trailing semicolon as a command separator.
         (input (if (string-suffix-p ";" text)
                    (concat (substring text 0 -1) "\\;")
                  text)))
    (unless (string-empty-p input)
      (tuiw--check-output
       (tuiw--call-process "tmux" "send-keys" "-t" target "-l" "--" input)
       "tmux send-keys"))
    (tuiw--check-output
     (tuiw--call-process "tmux" "send-keys" "-t" target "Enter")
     "tmux send-keys (Enter)")))

(defun tuiw--list ()
  "Return tuiw sessions as a list of (SESSION-ID COMMAND CWD)."
  (mapcar (lambda (session)
            (list (tuiw--json-field session "SessionId" #'tuiw--nonempty-string-p)
                  (tuiw--json-field session "Command" #'stringp t)
                  (tuiw--json-field session "Cwd" #'stringp t)))
          (tuiw--json-field (tuiw--call-json "session" "list-sessions")
                            "Sessions" #'vectorp)))

(defun tuiw--read-session (prompt)
  "Read a session ID with PROMPT using completion with annotations."
  (let* ((sessions (tuiw--list))
         (ids (mapcar #'car sessions))
         (annotate (lambda (id)
                     (when-let* ((entry (assoc id sessions)))
                       (format "  %s [%s]" (or (nth 1 entry) "") (or (nth 2 entry) "")))))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      (list 'metadata (cons 'annotation-function annotate))
                    (complete-with-action action ids string pred)))))
    (unless ids
      (user-error "No tuiw sessions are available"))
    (let ((id (completing-read prompt table nil t)))
      (unless (member id ids)
        (user-error "No tuiw session selected"))
      id)))

(defun tuiw--view (session-id &optional no-color)
  "View output of SESSION-ID.
If NO-COLOR is non-nil, request a screen without ANSI color codes."
  (tuiw--json-field
   (tuiw--call-json "session" "get-screen" "--session-id" session-id
                    (if no-color "--no-color" "--color"))
   "Screen" #'stringp))

(defun tuiw--close (session-id)
  "Close SESSION-ID and stop automatic refresh for its view."
  (tuiw--call "session" "delete-session" "--session-id" session-id)
  (when-let* ((buffer (tuiw--find-buffer 'tuiw-view-mode
                                        'tuiw-view--session-id session-id)))
    (with-current-buffer buffer
      (tuiw-view--stop-auto-refresh))))

(defun tuiw--find-buffer (mode &optional id-variable session-id)
  "Find a buffer in MODE with ID-VARIABLE set to SESSION-ID.
If ID-VARIABLE is nil, only match MODE."
  (catch 'found
    (dolist (buffer (buffer-list))
      (when (and (eq (buffer-local-value 'major-mode buffer) mode)
                 (or (not id-variable)
                     (equal (buffer-local-value id-variable buffer) session-id)))
        (throw 'found buffer)))))

(defun tuiw--copy-session-id (session-id)
  "Copy SESSION-ID to the kill ring."
  (unless session-id
    (user-error "No tuiw session here"))
  (kill-new session-id)
  (message "Copied tuiw session ID: %s" session-id))

(defun tuiw--screen (session-id)
  "Return a displayable snapshot of SESSION-ID's screen."
  (let ((screen (tuiw--view session-id (not tuiw-view-ansi-color)))
        (ansi-color-context nil))
    (if tuiw-view-ansi-color (ansi-color-apply screen) screen)))



;;; Interactive Commands

(defvar-local tuiw-view--session-id nil)
(defvar-local tuiw-view--refresh-timer nil)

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
  (let* ((screen (tuiw--screen session-id))
         (existing (tuiw--find-buffer 'tuiw-view-mode
                                      'tuiw-view--session-id session-id))
         (buffer (or existing (generate-new-buffer (format "*tuiw:%s*" session-id)))))
    (with-current-buffer buffer
      (unless existing
        (tuiw-view-mode)
        (setq tuiw-view--session-id session-id))
      (tuiw-view--replace-screen screen))
    (display-buffer buffer)))

(defvar tuiw-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "a") #'tuiw-view-toggle-auto-refresh)
    (define-key map (kbd "w") #'tuiw-view-copy-session-id)
    map))

(define-derived-mode tuiw-view-mode special-mode "Tuiw-View"
  "Major mode for viewing a tuiw session screen.
Use \\[revert-buffer] to fetch the current screen."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'tuiw-view--revert)
  (add-hook 'kill-buffer-hook #'tuiw-view--stop-auto-refresh nil t)
  (add-hook 'change-major-mode-hook #'tuiw-view--stop-auto-refresh nil t))

(defun tuiw-view--position (position)
  "Return POSITION in the current buffer as (LINE . COLUMN)."
  (save-excursion
    (goto-char position)
    (cons (line-number-at-pos) (current-column))))

(defun tuiw-view--goto-position (position)
  "Move point to POSITION, a (LINE . COLUMN) pair, and return point."
  (goto-char (point-min))
  (forward-line (1- (car position)))
  (move-to-column (cdr position))
  (point))

(defun tuiw-view--replace-screen (screen)
  "Replace the current buffer's contents with SCREEN.
Preserve point, and the start and point of every window showing the buffer."
  (save-restriction
    (widen)
    (unless (equal-including-properties (buffer-string) screen)
      (let ((inhibit-read-only t)
            (position (tuiw-view--position (point)))
            (windows (mapcar (lambda (window)
                               (list window
                                     (tuiw-view--position (window-start window))
                                     (tuiw-view--position (window-point window))))
                             (get-buffer-window-list nil 'no-minibuffer t))))
        (erase-buffer)
        (insert screen)
        (pcase-dolist (`(,window ,start ,window-point) windows)
          (set-window-start window (tuiw-view--goto-position start) t)
          (set-window-point window (tuiw-view--goto-position window-point)))
        (tuiw-view--goto-position position)
        (set-buffer-modified-p nil)))))

(defun tuiw-view--revert (_ignore-auto _noconfirm)
  "Fetch the screen for the current buffer's session."
  (unless tuiw-view--session-id
    (user-error "No tuiw session associated with this buffer"))
  (tuiw-view--replace-screen (tuiw--screen tuiw-view--session-id)))

(defun tuiw-view--stop-auto-refresh ()
  "Cancel automatic refresh in the current buffer."
  (when tuiw-view--refresh-timer
    (cancel-timer tuiw-view--refresh-timer)
    (setq tuiw-view--refresh-timer nil)))

(defun tuiw-view--auto-refresh (buffer)
  "Refresh BUFFER if visible, stopping automatic refresh on error or quit.
Timers inhibit quitting, so allow it while waiting for the tuiw process."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (when tuiw-view--refresh-timer
        (condition-case err
            (let ((screen (with-local-quit
                            (tuiw--screen tuiw-view--session-id))))
              (if screen
                  (tuiw-view--replace-screen screen)
                (tuiw-view--stop-auto-refresh)
                (message "Tuiw automatic refresh stopped: quit")))
          (error
           (tuiw-view--stop-auto-refresh)
           (message "Tuiw automatic refresh stopped: %s" (error-message-string err))))))))

(defun tuiw-view-toggle-auto-refresh ()
  "Toggle automatic refresh for the current screen buffer."
  (interactive)
  (unless tuiw-view--session-id
    (user-error "No tuiw session associated with this buffer"))
  (if tuiw-view--refresh-timer
      (progn
        (tuiw-view--stop-auto-refresh)
        (message "Tuiw automatic refresh off"))
    (unless (and (numberp tuiw-view-auto-refresh-interval)
                 (> tuiw-view-auto-refresh-interval 0))
      (user-error "Tuiw refresh interval must be positive"))
    (setq tuiw-view--refresh-timer
          (run-with-timer tuiw-view-auto-refresh-interval
                          tuiw-view-auto-refresh-interval
                          #'tuiw-view--auto-refresh (current-buffer)))
    (message "Tuiw automatic refresh on")))

(defun tuiw-view-copy-session-id ()
  "Copy the current view's session ID to the kill ring."
  (interactive)
  (tuiw--copy-session-id tuiw-view--session-id))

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

(defun tuiw-send-with-temp-buffer--finish ()
  "Close the current draft buffer."
  (let ((window (get-buffer-window (current-buffer))))
    (if window
        (quit-window t window)
      (kill-buffer (current-buffer)))))

(defun tuiw-send-with-temp-buffer-commit ()
  "Send the draft to its tuiw session, keeping it on failure."
  (interactive)
  (unless (and tuiw-send-with-temp-buffer--session-id
               tuiw-send-with-temp-buffer--input-start)
    (user-error "No tuiw draft to send"))
  (let ((content (save-restriction
                   (widen)
                   (buffer-substring-no-properties
                    tuiw-send-with-temp-buffer--input-start (point-max))))
        (session-id tuiw-send-with-temp-buffer--session-id))
    (tuiw--send-text session-id content)
    (message "Sent to %s" session-id)
    (tuiw-send-with-temp-buffer--finish)))

(defun tuiw-send-with-temp-buffer-cancel ()
  "Cancel sending and close the draft."
  (interactive)
  (unless (derived-mode-p 'tuiw-send-with-temp-buffer-mode)
    (user-error "No tuiw draft to cancel"))
  (tuiw-send-with-temp-buffer--finish))

;;;###autoload
(defun tuiw-send-with-temp-buffer (session-id)
  "Open a buffer to compose text to send to SESSION-ID.
Resume an existing draft for the same session."
  (interactive (list (tuiw--read-session "Session: ")))
  (let ((buffer
         (tuiw--find-buffer 'tuiw-send-with-temp-buffer-mode
                            'tuiw-send-with-temp-buffer--session-id session-id)))
    (unless buffer
      (let ((screen (tuiw--screen session-id)))
        (setq buffer (generate-new-buffer (format "*tuiw--send:%s*" session-id)))
        (with-current-buffer buffer
          (tuiw-send-with-temp-buffer-mode)
          (insert screen "\n" tuiw-send-separator "\n")
          (setq tuiw-send-with-temp-buffer--session-id session-id
                tuiw-send-with-temp-buffer--input-start (point-marker))
          (add-text-properties (point-min) (point)
                               '(read-only t front-sticky (read-only)
                                 rear-nonsticky (read-only)))
          (setq buffer-undo-list nil)
          (set-buffer-modified-p nil))))
    (pop-to-buffer buffer)))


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
    (define-key map (kbd "w") #'tuiw-list-copy-session-id)
    map))

(define-derived-mode tuiw-list-mode tabulated-list-mode "Tuiw-List"
  "Major mode for listing tuiw sessions."
  (setq tabulated-list-format [("ID" 10 t)
                               ("Command" 40 t)
                               ("Directory" 40 t)])
  (setq tabulated-list-padding 2)
  (setq-local revert-buffer-function #'tuiw-list--revert)
  (tabulated-list-init-header))

(defun tuiw-list--cell (value)
  "Return VALUE as text for one list cell, escaping control characters."
  (replace-regexp-in-string
   "[\0-\37\177]"
   (lambda (char) (text-char-description (aref char 0)))
   (or value "") t t))

(defun tuiw-list--position (position)
  "Return POSITION in the current list as (SESSION-ID . COLUMN)."
  (save-excursion
    (goto-char position)
    (cons (tabulated-list-get-id) (current-column))))

(defun tuiw-list--find-position (position)
  "Return the buffer position for POSITION, a (SESSION-ID . COLUMN) pair.
Return the beginning of the buffer if the session is no longer listed."
  (save-excursion
    (goto-char (point-min))
    (while (not (or (eobp) (equal (tabulated-list-get-id) (car position))))
      (forward-line 1))
    (if (eobp)
        (point-min)
      (move-to-column (cdr position))
      (point))))

(defun tuiw-list--set-entries (entries)
  "Display session ENTRIES, preserving the selected session if possible.
Preserve it at point and in every window showing the buffer."
  (let ((windows (mapcar (lambda (window)
                           (cons window
                                 (tuiw-list--position (window-point window))))
                         (get-buffer-window-list nil 'no-minibuffer t))))
    (setq tabulated-list-entries
          (mapcar (lambda (entry)
                    (list (car entry)
                          (vector (nth 0 entry)
                                  (tuiw-list--cell (nth 1 entry))
                                  (tuiw-list--cell (nth 2 entry)))))
                  entries))
    (tabulated-list-print t)
    (pcase-dolist (`(,window . ,position) windows)
      (set-window-point window (tuiw-list--find-position position)))))

(defun tuiw-list-refresh ()
  "Refresh the tuiw session list."
  (interactive)
  (unless (derived-mode-p 'tuiw-list-mode)
    (user-error "Not in a tuiw session list"))
  (tuiw-list--set-entries (tuiw--list)))

(defun tuiw-list--revert (_ignore-auto _noconfirm)
  "Fetch the sessions shown in the current list buffer."
  (tuiw-list-refresh))

(defun tuiw-list--get-id ()
  "Return the session ID at point, or signal a `user-error' if there is none."
  (or (tabulated-list-get-id)
      (user-error "No tuiw session here")))

(defun tuiw-list-copy-session-id ()
  "Copy the ID of the session at point to the kill ring."
  (interactive)
  (tuiw--copy-session-id (tuiw-list--get-id)))

(defun tuiw-list-show ()
  "Show output of session at point."
  (interactive)
  (tuiw-view (tuiw-list--get-id)))

(defun tuiw-list-send (keys)
  "Send KEYS to session at point."
  (interactive
   (progn
     (tuiw-list--get-id)
     (list (read-string "Keys: "))))
  (let ((id (tuiw-list--get-id)))
    (tuiw--send id keys)
    (message "Sent keys to %s" id)))

(defun tuiw-list-send-with-temp-buffer ()
  "Open a buffer to compose text to send to session at point."
  (interactive)
  (tuiw-send-with-temp-buffer (tuiw-list--get-id)))

(defun tuiw-list-close ()
  "Close session at point."
  (interactive)
  (tuiw--close (tuiw-list--get-id))
  (tuiw-list-refresh))

(defun tuiw-list-attach ()
  "Attach to session at point using vterm."
  (interactive)
  (tuiw-attach (tuiw-list--get-id)))

;;;###autoload
(defun tuiw-list ()
  "Display tuiw sessions in a tabulated list."
  (interactive)
  (let* ((entries (tuiw--list))
         (existing (tuiw--find-buffer 'tuiw-list-mode))
         (buffer (or existing (generate-new-buffer "*tuiw-sessions*"))))
    (with-current-buffer buffer
      (unless existing (tuiw-list-mode))
      (tuiw-list--set-entries entries))
    (pop-to-buffer buffer)))



;;; Terminal Integration

(declare-function vterm "vterm")
(declare-function vterm-send-string "vterm")
(declare-function vterm-send-return "vterm")

(defun tuiw-attach--vterm (session-id)
  "Attach to tuiw SESSION-ID using vterm."
  (unless (require 'vterm nil t)
    (user-error "Install vterm to attach to tuiw sessions"))
  (let ((default-directory (tuiw--local-directory)))
    (vterm (format "*tuiw-vterm:%s*" session-id)))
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
