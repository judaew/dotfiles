;;; init-term-clipboard.el --- System clipboard integration for terminals  -*- lexical-binding: t; -*-
;;
;; Based on emacs-solo clipboard integration by Rahul Martim Juliato
;; https://github.com/LionyxML/emacs-solo
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Modified for this config: daemon-safe clipboard dispatch.  In daemon mode
;; the init file is loaded without a graphical frame, so a load-time
;; `display-graphic-p' check would pin clipboard functions to the TTY branch.
;; Here the decision is made at call time: GUI frames use
;; `gui-select-text'/`gui-selection-value', TTY frames use external helpers.

;;; Commentary:
;;
;; Enables proper copy/paste in terminal Emacs by setting up
;; `interprogram-cut-function' and `interprogram-paste-function'
;; for macOS (pbcopy/pbpaste), WSL (clip.exe), Wayland (wl-copy),
;; and X11 (xclip).

;;; Code:

(defun my/clipboard-cut (text)
  "Put TEXT in the system clipboard for the selected frame.
Graphical frames use Emacs's own selection support, TTY frames use an
external clipboard helper."
  (if (display-graphic-p)
      (gui-select-text text)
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
          (process-send-eof proc)))))))

(defun my/clipboard-paste ()
  "Return the contents of the system clipboard for the selected frame.
Graphical frames use Emacs's own selection support, TTY frames use an
external clipboard helper."
  (if (display-graphic-p)
      (gui-selection-value)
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
           (executable-find "wl-copy"))
      (shell-command-to-string "wl-paste -n"))

     ;; Linux with xclip (X11)
     ((and (eq system-type 'gnu/linux)
           (getenv "DISPLAY")
           (executable-find "xclip"))
      (shell-command-to-string "xclip -selection clipboard -o")))))

(use-package emacs-solo-clipboard
  :ensure nil
  :no-require t
  :defer t
  :init
  (setq interprogram-cut-function #'my/clipboard-cut
        interprogram-paste-function #'my/clipboard-paste))

(provide 'init-term-clipboard)
;;; init-term-clipboard.el ends here
