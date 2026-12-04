;;; init-term-clipboard.el --- System clipboard integration for terminals  -*- lexical-binding: t; -*-
;;
;; Based on emacs-solo by Rahul Martim Juliato
;; https://github.com/LionyxML/emacs-solo
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Daemon-safe: the backend is chosen at call time (GUI frames use Emacs
;; selections, TTY frames use external helpers), and missing display env
;; vars from a systemd-started daemon are recovered from socket paths.

;;; Commentary:
;;
;; Copy/paste for terminal Emacs via pbcopy/pbpaste, clip.exe,
;; wl-copy/wl-paste, or xclip.

;;; Code:

(defun my/clipboard--wayland-display ()
  "Return the name of an available Wayland socket, or nil."
  (or (getenv "WAYLAND_DISPLAY")
      (let ((runtime-dir (getenv "XDG_RUNTIME_DIR")))
        (when runtime-dir
          (seq-find (lambda (name)
                      (string-match-p "\\`wayland-[0-9]+\\'" name))
                    (ignore-errors (directory-files runtime-dir)))))))

(defun my/clipboard--x-display ()
  "Return a local X display name if an X socket exists, or nil."
  (or (getenv "DISPLAY")
      (when-let* ((name (seq-find (lambda (name)
                                    (string-match-p "\\`X[0-9]+\\'" name))
                                  (ignore-errors (directory-files "/tmp/.X11-unix")))))
        (concat ":" (substring name 1)))))

(defun my/clipboard--environment ()
  "Return `process-environment' with graphical session variables filled in."
  (let ((env process-environment)
        (wayland (my/clipboard--wayland-display))
        (x11 (my/clipboard--x-display)))
    (when wayland
      (setq env (cons (concat "WAYLAND_DISPLAY=" wayland) env)))
    (when x11
      (setq env (cons (concat "DISPLAY=" x11) env)))
    env))

(defun my/clipboard-cut (text)
  "Put TEXT in the system clipboard for the selected frame.
Graphical frames use Emacs's own selection support, TTY frames use an
external clipboard helper."
  (if (display-graphic-p)
      (gui-select-text text)
    (let ((process-environment (my/clipboard--environment)))
      (cond
       ;; macOS: use pbcopy
       ((eq system-type 'darwin)
        (let ((process-connection-type nil))
          (let ((proc (start-process "pbcopy" "*Messages*" "pbcopy")))
            (process-send-string proc text)
            (process-send-eof proc))))

       ;; WSL (Windows Subsystem for Linux): use clip.exe
       ((and (eq system-type 'gnu/linux)
             (getenv "WSLENV"))
        (let ((process-connection-type nil))
          (let ((proc (start-process "clip.exe" "*Messages*" "clip.exe")))
            (process-send-string proc text)
            (process-send-eof proc))))

       ;; Linux with wl-copy (Wayland)
       ((and (eq system-type 'gnu/linux)
             (getenv "WAYLAND_DISPLAY")
             (executable-find "wl-copy"))
        (let ((process-connection-type nil))
          (let ((proc (start-process "wl-copy" "*Messages*" "wl-copy")))
            (process-send-string proc text)
            (process-send-eof proc))))

       ;; Linux with xclip (X11)
       ((and (eq system-type 'gnu/linux)
             (getenv "DISPLAY")
             (executable-find "xclip"))
        (let ((process-connection-type nil))
          (let ((proc (start-process "xclip" "*Messages*" "xclip" "-selection" "clipboard")))
            (process-send-string proc text)
            (process-send-eof proc))))))))

(defun my/clipboard-paste ()
  "Return the contents of the system clipboard for the selected frame.
Graphical frames use Emacs's own selection support, TTY frames use an
external clipboard helper."
  (if (display-graphic-p)
      (gui-selection-value)
    (let ((process-environment (my/clipboard--environment)))
      (cond
       ;; macOS: use pbpaste
       ((eq system-type 'darwin)
        (with-temp-buffer
          (call-process "/usr/bin/pbpaste" nil t nil)
          (buffer-string)))

       ;; WSL (Windows Subsystem for Linux): use powershell.exe
       ((and (eq system-type 'gnu/linux)
             (getenv "WSLENV"))
        (string-trim (shell-command-to-string "powershell.exe -command Get-Clipboard")))

       ;; Linux with wl-paste (Wayland)
       ((and (eq system-type 'gnu/linux)
             (getenv "WAYLAND_DISPLAY")
             (executable-find "wl-paste"))
        (shell-command-to-string "wl-paste -n"))

       ;; Linux with xclip (X11)
       ((and (eq system-type 'gnu/linux)
             (getenv "DISPLAY")
             (executable-find "xclip"))
        (shell-command-to-string "xclip -selection clipboard -o"))))))

(use-package emacs-solo-clipboard
  :ensure nil
  :no-require t
  :defer t
  :init
  (setq interprogram-cut-function #'my/clipboard-cut
        interprogram-paste-function #'my/clipboard-paste))

(provide 'init-term-clipboard)
;;; init-term-clipboard.el ends here
