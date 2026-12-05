;;; init.el --- Init configuration -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(defvar elpaca-core-date '(20260824))

;;; Elpaca: An Elisp Package Manager

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Packages
(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setopt use-package-always-ensure t))

;;; General config

(defun my/font-available-p (family &optional frame)
  "Return non-nil if FAMILY is available on FRAME."
  (or (member family (font-family-list frame))
      (find-font (font-spec :family family) frame)))

(defun my/apply-fonts (&optional frame)
  "Apply fixed and variable pitch fonts to graphical FRAME."
  (when (display-graphic-p frame)
    (when (my/font-available-p my/font-family-fixed frame)
      (set-face-attribute 'fixed-pitch frame :family my/font-family-fixed))
    (when (my/font-available-p my/font-family-variable frame)
      (set-face-attribute 'variable-pitch frame :family my/font-family-variable))))

(add-hook 'emacs-startup-hook #'my/apply-fonts)
(add-hook 'after-make-frame-functions #'my/apply-fonts)

;; don't  compact font caches during GC
(setopt inhibit-compacting-font-caches t)

;; Disable creating lock files
(setopt create-lockfiles nil)

;; Backup & auto-save
(let ((backup-dir (concat user-emacs-directory "backup/"))
      (autosave-dir (concat user-emacs-directory "autosaves/")))
  (unless (file-directory-p backup-dir)
    (make-directory backup-dir t))
  (unless (file-directory-p autosave-dir)
    (make-directory autosave-dir t))

  (setopt backup-directory-alist `(("." . ,backup-dir))
          backup-by-copying t
          version-control t
          delete-old-versions t
          kept-old-versions 5)

  (setopt auto-save-file-name-transforms `((".*" ,autosave-dir t))))

;; Shortened yes-or-no-p to y-or-n-p
(setopt use-short-answers t)

;; Show line numbers only in code buffers
(dolist (hook '(prog-mode-hook
                conf-mode-hook
                yaml-ts-mode
                toml-ts-mode))
  (add-hook hook #'display-line-numbers-mode))

;; Add column to modeline
(setopt column-number-mode t)

;; Enable smart parens
(electric-pair-mode 1)

;; Don't use /anywhere/ tabs
(setq-default indent-tabs-mode nil)

;; Truncate long lines instead of wrapping
(setq-default truncate-lines t)

;; Tab-bar
(setopt tab-bar-show 1) ;; auto-hide
(global-set-key (kbd "C-<next>") 'tab-next)
(global-set-key (kbd "C-<prior>") 'tab-previous)
;; Use C-c <left> and C-c <right>
(tab-bar-history-mode 1) ;; replace winner-mode package

;; Security: only save file-local variables
(setopt enable-local-variables :safe)

;; GnuPG pinentry via the Emacs mini-buffer
(setopt epg-pinentry-mode 'loopback)
(setopt epa-pinentry-mode 'loopback)

;; Eldoc at point
(setopt eldoc-help-at-pt t)

;; Smart kill-region behavior; very useful for C-w without active region
(setopt kill-region-dwim 'emacs-word)

;; show match numbers in the search prompt
(setopt isearch-lazy-count t)

;; Useful for tabs (like in Golang)
(setopt x-stretch-cursor t)

;; KB/MB instead of raw byte counts
(setopt ibuffer-human-readable-size t)

(defconst is-linux
  (eq system-type 'gnu/linux))

(defconst is-darwin
  (eq system-type 'darwin))

(defconst is-nixos
  (and (eq system-type 'gnu/linux)
       (file-exists-p "/etc/NIXOS")))

;; Load modular configuration files
(add-to-list 'load-path (expand-file-name "config" user-emacs-directory))

(defgroup my/emacs nil
  "Personal Emacs customizations."
  :group 'convenience)

(require 'init-completion)
(require 'init-editing)
(require 'init-projects)
(require 'init-ide)
(require 'init-vc)
(require 'init-org)
(require 'init-ui)
(require 'init-ui-mode-line)
(require 'init-langs)
(require 'init-spell)
(require 'init-term)
(require 'init-term-clipboard)
(require 'init-ai)
(require 'init-dired)

;; Set custom-file location
(setopt custom-file (locate-user-emacs-file "custom.el"))
(when (file-exists-p custom-file)
  (load custom-file nil 'noerror))

;; Make Flymake see packages from current load-path
(setopt elisp-flymake-byte-compile-load-path load-path)

;; Ensure elisp flymake knows where to find libraries
(require 'cl-lib)
(dolist (path
         `(,(abbreviate-file-name
             (expand-file-name "early-init.el" user-emacs-directory))
           ,(abbreviate-file-name
             (file-name-as-directory
              (expand-file-name "config/" user-emacs-directory)))))
  (cl-pushnew path trusted-content :test #'string=))
(put 'elisp-flymake-byte-compile 'safe-local-variable #'booleanp)

;;; init.el ends here
