;;; elcord-test.el --- Tests for elcord -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for elcord mode resolution, idle handling, and presence formatting.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elcord)

(defun elcord-test--icon-file (mode)
  "Return the resolved icon filename for major MODE."
  (let ((major-mode mode)
        (mode-name (symbol-name mode)))
    (file-name-nondirectory (elcord--mode-icon))))

(defun elcord-test--mode-text (mode)
  "Return the resolved mode text for major MODE."
  (let ((major-mode mode)
        (mode-name (symbol-name mode)))
    (elcord--mode-text)))

(ert-deftest elcord-test-builtin-ts-mode-icons-and-text ()
  "Built-in `*-ts-mode' modes should share icons and text with classic modes."
  (dolist (spec '((c-ts-mode c-ts-mode "c-mode_icon.png" "C  ")
                  (c++-ts-mode c-ts-mode "cpp-mode_icon.png" "C++")
                  (python-ts-mode python "python-mode_icon.png" nil)
                  (js-ts-mode js "javascript-mode_icon.png" nil)
                  (typescript-ts-mode typescript-ts-mode "typescript-mode_icon.png" "Typescript")
                  (tsx-ts-mode typescript-ts-mode "react-mode_icon.png" "TSX")
                  (go-ts-mode go-ts-mode "go-mode_icon.png" nil)
                  (rust-ts-mode rust-ts-mode "rust-mode_icon.png" nil)
                  (java-ts-mode java-ts-mode "java-mode_icon.png" "Java")
                  (ruby-ts-mode ruby-ts-mode "ruby-mode_icon.png" nil)
                  (csharp-ts-mode csharp-mode "csharp-mode_icon.png" "C#")
                  (bash-ts-mode sh-script "comint-mode_icon.png" "Shell")
                  (dockerfile-ts-mode dockerfile-ts-mode "dockerfile-mode_icon.png" nil)
                  (elixir-ts-mode elixir-ts-mode "elixir-mode_icon.png" "Elixir")
                  (lua-ts-mode lua-ts-mode "lua-mode_icon.png" nil)
                  (php-ts-mode php-ts-mode "php-mode_icon.png" "PHP")
                  (markdown-ts-mode markdown-ts-mode "markdown-mode_icon.png" "Markdown")
                  (mhtml-ts-mode mhtml-ts-mode nil "HTML")))
    (cl-destructuring-bind (mode feat expected-icon expected-text) spec
      (ignore-errors (require feat))
      (when (fboundp mode)
        (when expected-icon
          (should (equal (elcord-test--icon-file mode) expected-icon)))
        (when expected-text
          (should (equal (elcord-test--mode-text mode) expected-text)))))))

(ert-deftest elcord-test-third-party-ts-mode-fallback ()
  "Third-party `*-ts-mode' without extra parents should fall back to `*-mode'."
  (define-derived-mode nix-ts-mode prog-mode "Nix")
  (define-derived-mode ocaml-ts-mode prog-mode "OCaml")
  (define-derived-mode zig-ts-mode prog-mode "Zig")
  (should (equal (elcord-test--icon-file 'nix-ts-mode) "nix-mode_icon.png"))
  (should (equal (elcord-test--icon-file 'ocaml-ts-mode) "ocaml-mode_icon.png"))
  (should (equal (elcord-test--mode-text 'ocaml-ts-mode) "OCaml"))
  (should (equal (elcord-test--icon-file 'zig-ts-mode) "zig-mode_icon.png")))

(ert-deftest elcord-test-mode-precedence ()
  "Specific `*-ts-mode' overrides and classic modes should beat generic parents."
  (require 'go-ts-mode)
  (let ((elcord-mode-icon-alist (cons '(prog-mode . "emacs_dragon_icon")
                                      elcord-mode-icon-alist)))
    (should (equal (elcord-test--icon-file 'go-ts-mode) "go-mode_icon.png"))
    (should (equal (elcord-test--icon-file 'emacs-lisp-mode) "emacs_icon.png")))
  (let ((elcord-mode-icon-alist (cons '(go-ts-mode . "emacs_dragon_icon")
                                      elcord-mode-icon-alist)))
    (should (equal (elcord-test--icon-file 'go-ts-mode) "emacs_dragon_icon.png"))))

(ert-deftest elcord-test-quiet-by-default-and-silent-when-disconnected ()
  "Elcord should default to quiet and stay silent when Discord is not running."
  (should elcord-quiet)
  (let ((elcord--sock nil)
        (elcord--idle-status nil)
        (elcord-quiet nil)
        (pre-command-hook nil)
        (messages nil))
    (cl-letf (((symbol-function 'elcord--make-process) (lambda () nil))
              ((symbol-function 'message) (lambda (fmt &rest args)
                                            (push (apply #'format fmt args) messages))))
      (should-not (elcord--connect))
      (elcord--start-idle)
      (should-not elcord--idle-status)
      (should-not pre-command-hook)
      (should-not messages))))

(ert-deftest elcord-test-idle-handles-nil-timer-and-disable ()
  "Starting idle while connected should handle nil timer and clean up on disable."
  (let ((elcord--update-presence-timer nil)
        (elcord--idle-status nil)
        (elcord--sock 'mock-sock)
        (elcord-quiet nil)
        (elcord-idle-message "100% AFK")
        (pre-command-hook nil))
    (cl-letf (((symbol-function 'elcord--send-packet) (lambda (&rest _) nil))
              ((symbol-function 'delete-process) (lambda (&rest _) nil)))
      (elcord--start-idle)
      (should elcord--idle-status)
      (should (memq 'elcord--cancel-idle pre-command-hook))
      (elcord--disable)
      (should-not elcord--idle-status)
      (should-not (memq 'elcord--cancel-idle pre-command-hook)))))

(ert-deftest elcord-test-line-count-accuracy ()
  "Line count in presence state should not be off by one."
  (let ((elcord-display-buffer-details t)
        (elcord-display-line-numbers t)
        (elcord-display-elapsed nil))
    (with-temp-buffer
      (insert "one\ntwo\n")
      (goto-char (point-min))
      (let* ((details (elcord--details-and-state))
             (state (cdr (assoc "state" details))))
        (should (string-match-p "of 2\\'" state))))
    (with-temp-buffer
      (let* ((details (elcord--details-and-state))
             (state (cdr (assoc "state" details))))
        (should (string-match-p "of 1\\'" state))))))

(ert-deftest elcord-test-find-pipe-handles-missing-env ()
  "Pipe discovery should handle unset env vars and explicit overrides cleanly."
  (let ((elcord-discord-ipc-path "/custom/discord-ipc-0"))
    (should (equal (elcord--find-discord-ipc-pipe) "/custom/discord-ipc-0")))
  (let ((elcord-discord-ipc-path nil)
        (process-environment nil))
    (let ((pipe (elcord--find-discord-ipc-pipe)))
      (should (or (null pipe) (string-prefix-p "/tmp/discord-ipc-" pipe))))))

(provide 'elcord-test)
;;; elcord-test.el ends here
