;;; early-init.el --- Early Init Configuration -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; Disable GC during startup --- biggest speed win
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

;; Read up to 2 MB per process read; helps eglot, direnv, Elpaca, etc.
(setq read-process-output-max (* 2 1024 1024))

;; Schedule garbage collection sensible defaults for after booting
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024) ;; 16 mb
                  gc-cons-percentage 0.1)))

;; Disable package.el
(setq package-enable-at-startup nil)

;; Set a minimal frame size early
(add-to-list 'default-frame-alist '(width . 88))
(add-to-list 'default-frame-alist '(height . 33))

;; Fonts
(defvar my/font-family-fixed "Iosevka Curly")
(defvar my/font-family-variable "Iosevka Aile")
(defvar my/font-size (if (eq system-type 'darwin) 13 11))

(add-to-list 'default-frame-alist
             `(font . ,(format "%s-%d" my/font-family-fixed my/font-size)))

;; Fix background-color on startup before theme loads
(add-to-list 'default-frame-alist '(background-color . "#1c1e1f"))

;; Single VC back-end increase booting speed
(setq vc-handled-backends '(Git))

;; Turn off UI chrome **immediately**
(push '(tool-bar-lines . nil) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)

;; Create empty *scratch* in `fundamental-mode' without a startup message
(setq inhibit-startup-screen t
      initial-major-mode 'fundamental-mode
      initial-scratch-message nil)

;;; early-init.el ends here
