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

(defun tuiw-tests--run (output status fn)
  "Call FN with a fake tuiw that prints OUTPUT and exits with STATUS.
Return (RESULT . ARGS) where ARGS are the arguments tuiw received."
  (let* ((log (make-temp-file "tuiw-tests-args"))
         (out (make-temp-file "tuiw-tests-output" nil nil output))
         (script (make-temp-file "tuiw-tests-bin" nil nil
                                 (format "#!/bin/sh\nprintf '%%s\\n' \"$@\" > %s\ncat %s\nexit %d\n"
                                         log out status))))
    (unwind-protect
        (progn
          (set-file-modes script #o700)
          (let* ((tuiw-executable script)
                 (result (condition-case err (funcall fn) (error (list :error (cadr err))))))
            (cons result
                  (with-temp-buffer
                    (insert-file-contents log)
                    (split-string (buffer-string) "\n" t)))))
      (delete-file log)
      (delete-file out)
      (delete-file script))))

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

(defun tuiw-tests--send-text-fallback (status)
  "Return calls made when attempting literal send with error STATUS."
  (let ((tuiw-executable "fake-tuiw")
        calls)
    (cl-letf (((symbol-function 'tuiw--call-process)
               (lambda (program &rest args)
                 (push (cons program args) calls)
                 (if (equal program tuiw-executable)
                     (cons status "[debug] argv: [...]\nerror: unexpected argument '--text' found\n")
                   (cons 0 "")))))
      (condition-case err
          (tuiw--send-text "2a638ef5" "--日本語;")
        (error (push (car err) calls))))
    (nreverse calls)))

(cort-deftest tuiw/send-text-fallback
  '((:equal
     (tuiw-tests--send-text-fallback 252)
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text" "--日本語;")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "-l" "--" "--日本語\\;")
       ("tmux" "send-keys" "-t" "=tuiw-2a638ef5:" "Enter")))
    (:equal
     (tuiw-tests--send-text-fallback 254)
     '(("fake-tuiw" "session" "send-keys" "--session-id" "2a638ef5" "--text" "--日本語;")
       error))))

(cort-deftest tuiw/view
  '((:equal
     (tuiw-tests--run "{\"Screen\": \"$ ls\\n\", \"SessionId\": \"2a638ef5\"}\n" 0
                      (lambda () (tuiw--view "2a638ef5" t)))
     '("$ ls\n" "session" "get-screen" "--session-id" "2a638ef5" "--no-color"))))

(cort-deftest tuiw/close-error
  '((:equal
     (tuiw-tests--run "session not found: 2a638ef5\n" 254
                      (lambda () (tuiw--close "2a638ef5")))
     '((:error "Tuiw session delete-session --session-id 2a638ef5 failed (254): session not found: 2a638ef5")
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

;; (provide 'tuiw-tests)

;;; tuiw-tests.el ends here
