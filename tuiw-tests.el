;;; tuiw-tests.el --- Test definitions for tuiw  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `tuiw'.


;;; Code:

(require 'cl-lib)
(require 'cort)
(require 'tuiw)

(defun tuiw-tests--run (output status fn &optional diagnostic)
  "Call FN with a fake tuiw that writes OUTPUT and exits with STATUS.
If supplied, write DIAGNOSTIC to stderr.  Return (RESULT . ARGS)."
  (let* ((directory (make-temp-file "tuiw-tests-" t))
         (log (expand-file-name "args" directory))
         (out (expand-file-name "stdout" directory))
         (err (expand-file-name "stderr" directory))
         (script (expand-file-name "fake-tuiw" directory))
         (coding-system-for-read 'utf-8-unix)
         (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region output nil out nil 'silent)
          (write-region (or diagnostic "") nil err nil 'silent)
          (write-region
           (format "#!/bin/sh\nprintf '%%s\\0' \"$@\" > %s\ncat %s\ncat %s >&2\nexit %d\n"
                   (shell-quote-argument log)
                   (shell-quote-argument out)
                   (shell-quote-argument err)
                   status)
           nil script nil 'silent)
          (set-file-modes script #o700)
          (let* ((tuiw-executable script)
                 (result (condition-case failure (funcall fn)
                           (error (list :error (cadr failure))))))
            (cons result
                  (with-temp-buffer
                    (insert-file-contents log)
                    (butlast (split-string (buffer-string) "\0"))))))
      (delete-directory directory t))))

(cort-deftest tuiw/create
  '((:equal
     (tuiw-tests--run "{\"SessionId\": \"2a638ef5\"}\n" 0
                      (lambda () (tuiw--create "vim" "/tmp")))
     '("2a638ef5" "session" "create-session" "--command" "vim" "--cwd" "/tmp"))))

(cort-deftest tuiw/list
  '((:equal
     (tuiw-tests--run "{\"Sessions\": [{\"Command\": \"bash\", \"Cwd\": \"/tmp\", \"SessionId\": \"2a638ef5\"}]}\n" 0
                      (lambda () (tuiw--list)))
     '((("2a638ef5" "bash" "/tmp")) "session" "list-sessions"))
    (:equal
     (car (tuiw-tests--run "{\"Sessions\": []}\n" 0 (lambda () (tuiw--list))))
     nil)))

(cort-deftest tuiw/send
  '((:equal
     (cdr (tuiw-tests--run "" 0 (lambda () (tuiw--send "2a638ef5" "echo hi" t))))
     '("session" "send-keys" "--session-id" "2a638ef5" "--keys" "echo hi" "--no-newline"))
    (:equal
     (cdr (tuiw-tests--run "" 0 (lambda () (tuiw--send "2a638ef5" "--example" t))))
     '("session" "send-keys" "--session-id" "2a638ef5" "--keys=--example" "--no-newline"))
    (:equal
     (cdr (tuiw-tests--run "" 0 (lambda () (tuiw--send-text "2a638ef5" "Down"))))
     '("session" "send-keys" "--session-id" "2a638ef5" "--text" "Down"))))

(defun tuiw-tests--send-text-fallback (response &optional text tmux-status)
  "Return calls made when sending TEXT after legacy CLI RESPONSE.
Mock tmux and optionally return TMUX-STATUS from its first call."
  (let ((tuiw-executable "fake-tuiw")
        calls)
    (cl-letf (((symbol-function 'tuiw--call-process)
               (lambda (program &rest args)
                 (push (cons program args) calls)
                 (if (equal program tuiw-executable) response
                   (list (or tmux-status 0) "" "tmux diagnostic")))))
      (condition-case err
          (tuiw--send-text "2a638ef5" (or text "--日本語;"))
        (error (push (car err) calls))))
    (nreverse calls)))

(cort-deftest tuiw/send-text-fallback
  '((:equal
     (tuiw-tests--send-text-fallback
      '(252 "" "[debug] argv: [...]\nerror: unexpected argument '--text=--日本語;' found\r\n"))
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text=--日本語;")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "-l" "--" "--日本語\\;")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "Enter")))
    (:equal
     (tuiw-tests--send-text-fallback
      '(252 "error: unexpected argument '--text' found\n" "") "")
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text" "")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "Enter")))
    (:equal
     (tuiw-tests--send-text-fallback
      '(254 "" "error: unexpected argument '--text' found\n"))
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text=--日本語;")
       tuiw-error))
    (:equal
     (tuiw-tests--send-text-fallback
      '(252 "error: unexpected argument '--text' found\n" "Unrelated stderr"))
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text=--日本語;")
       tuiw-error))
    (:equal
     (tuiw-tests--send-text-fallback
      '(252 "" "error: unexpected argument '--text' found\n") "draft" 1)
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text" "draft")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "-l" "--" "draft")
       tuiw-error))))

(cort-deftest tuiw/forward-arguments
  '((:equal
     (cdr (tuiw-tests--run "" 0
                            (lambda () (tuiw--send-text "test" "--日本語\n a \";\""))))
     '("session" "send-keys" "--session-id" "test" "--text=--日本語\n a \";\""))
    (:equal
     (cdr (tuiw-tests--run "{\"SessionId\":\"test\"}" 0
                           (lambda () (tuiw-create "-leading" "/tmp/a path"))))
     '("session" "create-session" "--command=-leading" "--cwd" "/tmp/a path"))
    (:equal
     (car (tuiw-tests--run "" 1 (lambda () (tuiw--send-text "test" "private input"))
                           "write failed\n"))
     '(:error "Tuiw session send-keys failed (1): write failed"))))

(cort-deftest tuiw/json-decoding
  '((:equal
     (car (tuiw-tests--run "{\"Screen\":\"日本語\\n\"}\r\n" 0
                           (lambda () (tuiw--view "test")) "debug info\n"))
     "日本語\n")
    (:equal
     (mapcar (lambda (response)
               (car (tuiw-tests--run response 0 (lambda () (tuiw--view "test")))))
             '("" "null" "[]" "{\"Screen\":" "{\"Screen\":\"\"} trailing"))
     (make-list 5 '(:error "Tuiw session get-screen did not return a single JSON object")))
    (:equal
     (car (tuiw-tests--run "{\"Screen\":null}" 0 (lambda () (tuiw--view "test"))))
     '(:error "Invalid or missing Screen field"))
    (:equal
     (car (tuiw-tests--run "{\"Sessions\":{}}" 0 #'tuiw--list))
     '(:error "Invalid or missing Sessions field"))
    (:equal
     (car (tuiw-tests--run "{\"Sessions\":[{\"SessionId\":\"demo\",\"Cwd\":null}]}" 0
                           #'tuiw--list))
     '(("demo" nil nil)))))

(cort-deftest tuiw/view
  '((:equal
     (tuiw-tests--run "{\"Screen\": \"$ ls\\n\", \"SessionId\": \"2a638ef5\"}\n" 0
                      (lambda () (tuiw--view "2a638ef5" t)))
     '("$ ls\n" "session" "get-screen" "--session-id" "2a638ef5" "--no-color"))))

(cort-deftest tuiw/close-error
  '((:equal
     (tuiw-tests--run "session not found: 2a638ef5\n" 254
                      (lambda () (tuiw--close "2a638ef5")))
     '((:error "Tuiw session delete-session failed (254): session not found: 2a638ef5")
      "session" "delete-session" "--session-id" "2a638ef5"))))

(defun tuiw-tests--refresh-screen ()
  "Return observed buffer states when refreshing a session screen."
  (let ((screen "\e[32m日本語\n1234567890\n")
        unavailable)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--view)
                     (lambda (_id _no-color)
                       (if unavailable (error "Session not found") screen))))
            (with-current-buffer (window-buffer (tuiw-view "refresh-test"))
              (let ((initial (list truncate-lines buffer-read-only
                                   (buffer-string)
                                   (not (null (get-text-property
                                               (point-min) 'font-lock-face))))))
                (forward-line 1)
                (forward-char 2)
                (setq screen "漢字\n0987654321\n")
                (call-interactively (key-binding (kbd "g")))
                (let ((refreshed (list (buffer-string)
                                       (line-number-at-pos)
                                       (current-column)
                                       (get-text-property (point-min) 'font-lock-face))))
                  (setq unavailable t)
                  (condition-case err
                      (tuiw-view "refresh-test")
                    (error (list initial refreshed
                                 (error-message-string err)
                                 (buffer-string))))))))
        (when-let* ((buffer (get-buffer "*tuiw:refresh-test*")))
          (kill-buffer buffer))))))

(cort-deftest tuiw/refresh-screen
  '((:equal
     (tuiw-tests--refresh-screen)
     '((t t "日本語\n1234567890\n" t)
       ("漢字\n0987654321\n" 2 2 nil)
       "Session not found"
       "漢字\n0987654321\n"))))

(defun tuiw-tests--compose ()
  "Return observed draft and sent text after resuming composition."
  (let ((tuiw-send-separator "----")
        (fetches 0)
        sent)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--view)
                     (lambda (_id _no-color)
                       (cl-incf fetches)
                       "画面\n----\nThis belongs to the screen.\n"))
                    ((symbol-function 'tuiw--send-text)
                     (lambda (id keys)
                       (setq sent (list id keys)))))
            (tuiw-send-with-temp-buffer "compose-test")
            (let* ((draft (current-buffer))
                   (protected-newline
                    (condition-case nil (progn (delete-char -1) nil)
                      (text-read-only t))))
              (insert "日本語\n----\nnext line")
              (tuiw-send-with-temp-buffer "compose-test")
              (let ((resumed (eq (current-buffer) draft)))
                (call-interactively (key-binding (kbd "C-c C-c")))
                (list protected-newline resumed fetches sent (buffer-live-p draft)))))
        (when-let* ((buffer (get-buffer "*tuiw--send:compose-test*")))
          (kill-buffer buffer))))))

(cort-deftest tuiw/compose
  '((:equal
     (tuiw-tests--compose)
     '(t t 1 ("compose-test" "日本語\n----\nnext line") nil))))


(defun tuiw-tests--interactive-view ()
  "Check the list and screen commands against the fake tuiw executable."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        list-buffer view-buffer)
    (save-window-excursion
      (unwind-protect
          (list
           (car (tuiw-tests--run
                 "{\"Sessions\":[{\"SessionId\":\"cli-test\",\"Command\":\"watch\"}]}" 0
                 (lambda ()
                   (setq list-buffer (tuiw-list))
                   (goto-char (point-min))
                   (call-interactively (key-binding (kbd "w")))
                   (car kill-ring))))
           (car (tuiw-tests--run
                 "{\"Screen\":\"frame one\\nframe two\"}" 0
                 (lambda ()
                   (call-interactively (key-binding (kbd "RET")))
                   (setq view-buffer (tuiw--find-buffer 'tuiw-view-mode
                                                       'tuiw-view--session-id "cli-test"))
                   (with-current-buffer view-buffer
                     (call-interactively (key-binding (kbd "w")))
                     (list (car kill-ring) (buffer-string)))))))
        (when (buffer-live-p list-buffer)
          (kill-buffer list-buffer))
        (when (buffer-live-p view-buffer)
          (kill-buffer view-buffer))))))

(cort-deftest tuiw/interactive-view
  '((:equal (tuiw-tests--interactive-view)
            '("cli-test" ("cli-test" "frame one\nframe two")))))

(defun tuiw-tests--auto-refresh ()
  "Check automatic refresh scheduling, errors, and cleanup without a live timer."
  (let ((tuiw-view-auto-refresh-interval 3)
        (screen "first")
        (visible t)
        (expected-buffer (generate-new-buffer "*tuiw:auto-test*"))
        (toggled 0)
        (canceled 0)
        callback callback-buffer view)
    (unwind-protect
        (cl-letf (((symbol-function 'tuiw--screen)
                   (lambda (_id)
                     (or screen (error "Synthetic refresh failure"))))
                  ((symbol-function 'run-with-timer)
                   (lambda (delay interval fn buffer)
                     (setq toggled (+ toggled delay interval)
                           callback fn
                           callback-buffer buffer)
                     'fake-timer))
                  ((symbol-function 'cancel-timer)
                   (lambda (_timer) (cl-incf canceled)))
                  ((symbol-function 'get-buffer-window)
                   (lambda (_buffer &optional _all-frames) visible))
                  ((symbol-function 'display-buffer) #'identity)
                  ((symbol-function 'tuiw--call)
                   (lambda (&rest _args) "")))
          (setq view (tuiw-view "auto-test"))
          (with-current-buffer view
            (let ((different (not (eq (current-buffer) expected-buffer))))
              (call-interactively (key-binding (kbd "a")))
              (setq screen "second" visible nil)
              (funcall callback callback-buffer)
              (let ((hidden (buffer-string)))
                (setq visible t)
                (funcall callback callback-buffer)
                (setq screen nil)
                (funcall callback callback-buffer)
                (let ((on-error (list (buffer-string) tuiw-view--refresh-timer canceled)))
                  (tuiw-view-toggle-auto-refresh)
                  (tuiw--close "auto-test")
                  (let ((on-close (list tuiw-view--refresh-timer canceled)))
                    (tuiw-view-toggle-auto-refresh)
                    (fundamental-mode)
                    (list different hidden on-error on-close toggled canceled)))))))
      (when (buffer-live-p view) (kill-buffer view))
      (kill-buffer expected-buffer))))

(cort-deftest tuiw/auto-refresh
  '((:equal (tuiw-tests--auto-refresh)
            '(t "first" ("second" nil 1) (nil 2) 18 3))))

(defun tuiw-tests--auto-refresh-quit ()
  "Return the state left after quitting an automatic refresh."
  (let (inhibited buffer)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--screen) (lambda (_id) "screen")))
            (setq buffer (window-buffer (tuiw-view "quit-test")))
            (with-current-buffer buffer
              (tuiw-view-toggle-auto-refresh)
              (cl-letf (((symbol-function 'tuiw--screen)
                         (lambda (_id)
                           (setq inhibited inhibit-quit)
                           (signal 'quit nil))))
                ;; Timers run with quitting inhibited.
                (let ((inhibit-quit t))
                  (tuiw-view--auto-refresh buffer)
                  (setq quit-flag nil)))
              (list inhibited tuiw-view--refresh-timer (buffer-string))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(cort-deftest tuiw/auto-refresh-quit
  '((:equal (tuiw-tests--auto-refresh-quit) '(nil nil "screen"))))

(defun tuiw-tests--failed-draft ()
  "Check that draft identity survives renaming and a failed send."
  (let ((collision (generate-new-buffer "*tuiw--send:failed-test*"))
        draft)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--screen) (lambda (_id) "screen"))
                    ((symbol-function 'tuiw--send-text)
                     (lambda (_id _text) (error "Synthetic send failure"))))
            (setq draft (tuiw-send-with-temp-buffer "failed-test"))
            (with-current-buffer draft
              (rename-buffer "*tuiw-renamed draft*" t)
              (insert "keep me")
              (condition-case nil (tuiw-send-with-temp-buffer-commit)
                (error nil))
              (let ((same-draft (eq draft (tuiw-send-with-temp-buffer "failed-test")))
                    (content (buffer-substring-no-properties
                              tuiw-send-with-temp-buffer--input-start (point-max))))
                (call-interactively (key-binding (kbd "C-c C-k")))
                (list same-draft content (buffer-live-p draft)
                      (buffer-live-p collision)))))
        (when (buffer-live-p draft) (kill-buffer draft))
        (kill-buffer collision)))))

(cort-deftest tuiw/failed-draft
  '((:equal (tuiw-tests--failed-draft) '(t "keep me" nil t))))

;; Buffer ownership

(defun tuiw-tests--foreign-buffer (command)
  "Return the error and contents left after COMMAND runs in an unrelated buffer."
  (let ((buffer (generate-new-buffer "tuiw-foreign"))
        (calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tuiw--list)
                   (lambda () (cl-incf calls) nil)))
          (let ((result (with-current-buffer buffer
                          (insert "unrelated text")
                          (condition-case err (progn (funcall command) nil)
                            (user-error (error-message-string err))))))
            (list result calls
                  (and (buffer-live-p buffer)
                       (with-current-buffer buffer (buffer-string))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(cort-deftest tuiw/foreign-buffer
  '((:equal (tuiw-tests--foreign-buffer #'tuiw-list-refresh)
            '("Not in a tuiw session list" 0 "unrelated text"))
    (:equal (tuiw-tests--foreign-buffer #'tuiw-send-with-temp-buffer-cancel)
            '("No tuiw draft to cancel" 0 "unrelated text"))))

(defun tuiw-tests--list-revert ()
  "Return the session IDs listed before and after `revert-buffer'."
  (let ((sessions '(("one" "" "")))
        buffer)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--list) (lambda () sessions)))
            (tuiw-list)
            (setq buffer (tuiw--find-buffer 'tuiw-list-mode))
            (with-current-buffer buffer
              (let ((before (mapcar #'car tabulated-list-entries)))
                (setq sessions '(("two" "" "")))
                (revert-buffer)
                (goto-char (point-min))
                (list before (tabulated-list-get-id)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(cort-deftest tuiw/list-revert
  '((:equal (tuiw-tests--list-revert) '(("one") "two"))))

(defun tuiw-tests--list-window (refresh)
  "Return positions and the session closed by d after REFRESH.
Call REFRESH while another window than the list is selected."
  (let ((sessions '(("a" "" "") ("b" "" "") ("c" "" "")))
        (other (generate-new-buffer "tuiw-other"))
        buffer closed)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--list) (lambda () sessions))
                    ((symbol-function 'tuiw--close)
                     (lambda (id) (setq closed id))))
            (delete-other-windows)
            (switch-to-buffer other)
            (tuiw-list)
            (setq buffer (current-buffer))
            (goto-char (point-min))
            (forward-line 2)
            (move-to-column 1)
            (let ((window (selected-window)))
              (select-window (get-buffer-window other))
              (push '("new" "" "") sessions)
              (funcall refresh buffer)
              (select-window window)
              (let ((position (list (tabulated-list-get-id) (current-column))))
                (call-interactively (key-binding (kbd "d")))
                (append position (list closed)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (kill-buffer other)))))

(cort-deftest tuiw/list-window
  '((:equal (tuiw-tests--list-window (lambda (_buffer) (tuiw-list)))
            '("c" 1 "c"))
    (:equal (tuiw-tests--list-window
             (lambda (buffer) (with-current-buffer buffer (revert-buffer))))
            '("c" 1 "c"))))

(defun tuiw-tests--list-control-characters ()
  "Return the listed lines and data for a command with control characters."
  (let (buffer)
    (save-window-excursion
      (unwind-protect
          (car (tuiw-tests--run
                "{\"Sessions\":[{\"SessionId\":\"a\",\"Command\":\"one\\ntwo\",\"Cwd\":\"/x\\ty\"}]}" 0
                (lambda ()
                  (tuiw-list)
                  (setq buffer (current-buffer))
                  (list (split-string (buffer-string) "\n" t)
                        (tuiw--list)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(cort-deftest tuiw/list-control-characters
  '((:equal
     (let ((result (tuiw-tests--list-control-characters)))
       (list (mapcar #'split-string (car result)) (cadr result)))
     '((("a" "one^Jtwo" "/x^Iy")) (("a" "one\ntwo" "/x\ty"))))))

(cort-deftest tuiw/list-without-session
  '((:equal
     (with-temp-buffer
       (tuiw-list-mode)
       (mapcar (lambda (command)
                 (condition-case err (progn (funcall command) nil)
                   (user-error (error-message-string err))))
               (list #'tuiw-list-show
                     (lambda () (tuiw-list-send "keys"))
                     #'tuiw-list-send-with-temp-buffer
                     #'tuiw-list-close
                     #'tuiw-list-attach
                     #'tuiw-list-copy-session-id)))
     (make-list 6 "No tuiw session here"))))

;; Working directories

(cort-deftest tuiw/create-directory
  '((:equal
     (last (tuiw-tests--run "{\"SessionId\":\"test\"}" 0
                            (lambda () (tuiw--create "vim" "~/"))))
     (list (expand-file-name "~/")))
    (:equal
     (last (tuiw-tests--run "{\"SessionId\":\"test\"}" 0
                            (lambda ()
                              (let ((default-directory "/usr/"))
                                (tuiw--create "vim" "lib")))))
     '("/usr/lib"))
    (:equal
     (condition-case err (tuiw--create "vim" "/ssh:host.invalid:~/")
       (user-error (error-message-string err)))
     "Tuiw sessions require a local directory: /ssh:host.invalid:~/")))

(defun tuiw-tests--deleted-directory (fn)
  "Call FN with a deleted `default-directory'."
  (let ((default-directory
          (file-name-as-directory (make-temp-file "tuiw-deleted-" t))))
    (delete-directory default-directory)
    (funcall fn)))

(cort-deftest tuiw/deleted-directory
  '((:equal
     (car (tuiw-tests--run "{\"Screen\":\"text\"}" 0
                           (lambda ()
                             (tuiw-tests--deleted-directory
                              (lambda () (tuiw--view "test"))))))
     "text")
    (:equal
     (condition-case err
         (tuiw-tests--deleted-directory (lambda () (tuiw--create "vim")))
       (user-error (car (split-string (error-message-string err) ":"))))
     "Directory is not accessible")))

(defun tuiw-tests--attach-directory (directory)
  "Return the directory where vterm starts when attaching from DIRECTORY."
  (let ((default-directory directory)
        started)
    (cl-letf (((symbol-value 'features) (cons 'vterm features))
              ((symbol-function 'vterm)
               (lambda (_name) (setq started default-directory)))
              ((symbol-function 'vterm-send-string) #'ignore)
              ((symbol-function 'vterm-send-return) #'ignore))
      (tuiw-attach "test"))
    started))

(cort-deftest tuiw/attach-directory
  '((:equal (tuiw-tests--attach-directory "/usr/") "/usr/")
    (:equal (tuiw-tests--attach-directory "/ssh:host.invalid:/tmp/")
            (expand-file-name "~/"))))

;; Window positions

(defun tuiw-tests--refresh-window ()
  "Return the start and point of an unselected window after a refresh."
  (let ((screen "a0\nb0\nc0\nd0\ne0\n")
        buffer)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'tuiw--view) (lambda (&rest _args) screen)))
            (let ((window (tuiw-view "window-test")))
              (setq buffer (window-buffer window))
              (set-window-start window 4)
              (set-window-point window 11)
              (setq screen "A00\nB00\nC00\nD00\nE00\n")
              (with-current-buffer buffer
                (revert-buffer)
                (list (eq window (selected-window))
                      (window-start window)
                      (line-number-at-pos (window-point window))
                      (save-excursion (goto-char (window-point window))
                                      (current-column))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(cort-deftest tuiw/refresh-window
  '((:equal (tuiw-tests--refresh-window) '(nil 5 4 1))))

;; (provide 'tuiw-tests)

;;; tuiw-tests.el ends here
