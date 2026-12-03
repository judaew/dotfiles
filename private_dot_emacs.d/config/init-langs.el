;;; init-langs.el --- Tools for programming languages -*- lexical-binding: t; -*-

;;; Commentary:

;; Packages:

;; === Formatting & Linters ===
;; - `apheleia'      ; run code formatter on buffer contents

;; === Tags ===
;; - `citre'         ; advanced Ctags front-end

;; === Rust ===
;; - `rust-mode'     ; major mode and configuration for Rust
;; - `rustic'        ; the steroids for rust-mode

;; === Python ===
;; - `pyvenv'        ; manage Python virtual environment

;; === Language modes ===
;; - `json-par'      ; minor mode for structural editing of JSON
;; - `markdown-ts-mode' ; enable built-in experimental markdown mode
;; - `protobuf-mode' ; major mode for Protocol Buffers
;; - `nginx-mode'    ; major mode for Nginx config
;; - `nix-ts-mode'   ; major mode for Nix
;; - `portfile-ts-mode' ; major mode for Portfile

;; === Systemd ===
;; Syntax highlighting for systemd files

;;; Code:

;; === Formatting ===
;; ------------------

(use-package apheleia
  :config
  (apheleia-global-mode +1)
  (setf (alist-get 'go-ts-mode apheleia-mode-alist)
        '(goimports)))

(use-package package-lint
  :defer t)

;; === Tags ===
;; ------------

(use-package citre
  :bind (("C-c c j" . citre-jump)
         ("C-c c J" . citre-jump-back)
         ("C-c c p" . citre-peek)
         ("C-c c u" . citre-update-database)
         ("C-c c U" . citre-update-tags-file))

  ;; Avoid using citre-config because it automatically enables `citre-mode'
  ;; in all buffers, adding tags to `completion-at-point' which I want to prevent.
  ;; `citre-peek' and `citre-jump' work perfectly fine without citre-mode.
  ;;
  :init
  (require 'citre)
  (require 'citre-config)
  :config
  (setopt citre-peek-fill-fringe nil)
  (setopt citre-peek-use-dashes-as-horizontal-border t)
  (setopt citre-enable-capf-integration nil))

;; === Rust ===
;; ------------

;; - C-c C-d     -- easy insetion of dbg!
(use-package rust-mode
  :init
  (setopt rust-mode-treesitter-derive t)
  :custom
  (rust-format-on-save t))

;; - C-c C-p     -- rustic-popup
;; - C-c C-c C-u -- rustic-compile
;; - C-c C-c C-i -- rustic-recompile
;; - C-c C-c C-o -- rustic-format-buffer
;; - C-c C-c C-, -- rustic-docstring-dwim
;; - C-c C-c C-b -- rustic-cargo-build
;; - C-c C-c C-k -- rustic-cargo-check
;; - C-c C-c C-r -- rustic-cargo-run
;; - C-c C-c C-f -- rustic-cargo-fmt
;; - C-c C-c C-t -- rustic-cargo-test
;; - C-c C-c C-c -- rustic-cargo-current-test
;; - C-c C-c C-l -- rustic-cargo-clippy
;; - C-c C-c C-n -- rustic-cargo-outdated
;; - C-c C-c n   -- rustic-cargo-new
;; - C-c C-c i   -- rustic-cargo-init
;; - C-c C-c b   -- rustic-cargo-bench
;; - C-c C-c d   -- rustic-cargo-doc
;; - C-c C-c c   -- rustic-cargo-clean
;; - C-c C-c k   -- rustic-cargo-clippy
;; - C-c C-c f   -- rustic-cargo-clippy-fix
;; - C-c C-c a   -- rustic-cargo-add
;; - C-c C-c r   -- rustic-cargo-rm
;; - C-c C-c u   -- rustic-cargo-upgrade
(use-package rustic
  :custom
  (rustic-lsp-client 'eglot))

;; === Python ===
;; --------------

(use-package pyvenv
  :defer t)

;; === Language modes ===
;; ----------------------

(use-package json-par
  :hook (json-ts-mode . json-par-mode))

(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
  :config
  (require 'markdown-ts-mode-x nil t))

;; Use emacsmirror version containing only the .el mode file (no protobuf src)
(use-package protobuf-mode
  :ensure (:host github :repo "emacsmirror/protobuf-mode" :branch "master"
                 :files ("protobuf-mode.el"))
  :defer t)

(use-package nginx-mode
  :defer t)

;; Nix grammar: https://github.com/nix-community/tree-sitter-nix
(use-package nix-ts-mode
  :mode "\\.nix\\'")

(use-package yaml-mode
  :commands (yaml-indent-line
             yaml-electric-backspace
             yaml-electric-bar-and-angle))

(use-package yaml-ts-mode
  :ensure nil ;; builtin
  :bind
  (:map yaml-ts-mode-map
        ("DEL" . yaml-electric-backspace)
        ("|" . yaml-electric-bar-and-angle)
        (">" . yaml-electric-bar-and-angle))
  :hook
  (yaml-ts-mode . (lambda ()
                    (setq-local indent-line-function #'yaml-indent-line
                                electric-indent-inhibit t))))

(use-package portfile-ts-mode
  :ensure (:host github :repo "judaew/portfile-ts-mode"
                 :files ("*.el" "portfile-language.json"))
  ;; For local development:
  ;; :load-path "~/wrk/github.com/judaew/portfile-ts-mode/"
  )

;; === Systemd ===
;; ---------------

;; Syntax highlighting for systemd files
(dolist (ext '("service" "timer" "target" "mount" "automount"
               "slice" "socket" "path" "netdev" "network" "link"))
  (add-to-list 'auto-mode-alist (cons (format "\\.%s\\'" ext) 'conf-unix-mode)))

(provide 'init-langs)
;;; init-langs.el ends here
