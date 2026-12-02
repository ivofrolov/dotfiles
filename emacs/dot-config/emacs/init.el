;; -*- lexical-binding: t; -*-

;;; Prologue

(setq custom-file (locate-user-emacs-file "custom.el"))

(setq use-package-enable-imenu-support t)
(use-package package
  :config
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  ;; (add-to-list 'package-archives '("melpa" . "https://www.mirrorservice.org/sites/melpa.org/packages/") t)
  :custom
  (package-pinned-packages
   '((editorconfig . "nongnu")
     (faceup . "gnu")
     (use-package . "gnu")
     (which-key . "gnu"))))

(exec-path-from-shell-initialize)

;;; Performance

(when (native-comp-available-p)
  (setq native-comp-async-report-warnings-errors 'silent)
  (setq package-native-compile t))

;; disable bidirectional text scanning
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

(setq redisplay-skip-fontification-on-input t)

(setq read-process-output-max (* 4 1024 1024)) ; 4MB

(use-package gcmh
  :ensure
  :delight gcmh-mode
  :custom
  (gcmh-mode t))

;;; Display

(use-package emacs
  :init
  (setq ns-use-proxy-icon nil
        ns-pop-up-frames nil)
  :custom
  (use-system-tooltips nil)
  (use-short-answers t)
  (ring-bell-function 'ignore))

(use-package emacs                      ; cursor
  :custom
  (cursor-type 'bar)
  (blink-cursor-mode nil))

(use-package emacs                      ; font
  :custom
  (font-lock-maximum-decoration 2)
  :config
  (set-face-attribute 'default nil :family "Iosevka" :height 150)
  (set-face-attribute 'fixed-pitch nil :family "Iosevka" :height 1.0)
  (set-face-attribute 'variable-pitch nil :family "Iosevka Aile" :height 1.0))

(use-package treesit
  :custom
  (treesit-enabled-modes t)
  (treesit-font-lock-level '((markdown-ts-mode . 3) (t . 2))))

(use-package delight
  :ensure)

(use-package diff
  :custom
  (diff-font-lock-syntax nil))

;; (use-package diff-hl
;;   :ensure
;;   :custom
;;   (diff-hl-draw-borders nil)
;;   :init
;;   (setq diff-hl-reference-revision "origin/HEAD")
;;   (global-diff-hl-mode)
;;   (diff-hl-flydiff-mode))

(use-package frame
  :bind (("s-§" . other-frame)
         ("s-N" . make-frame)
         ("s-W" . delete-frame)))

(use-package fringe
  :custom
  (fringe-mode '(4 . 4)) ; half-width
  :config
  (use-package my-fringe
    :config
    (define-my-fringe-bitmaps)
    (setq-default fringe-indicator-alist
                  '((truncation my-ellipsis-half-width my-ellipsis-half-width)
                    (continuation my-dash-half-width my-dash-half-width)
                    (overlay-arrow . my-right-triangle-half-width)
                    (up . up-arrow)
                    (down . down-arrow)
                    (top top-left-angle top-right-angle)
                    (bottom bottom-left-angle bottom-right-angle top-right-angle top-left-angle)
                    (top-bottom left-bracket right-bracket top-right-angle top-left-angle)
                    (empty-line . empty-line)
                    (unknown . my-question-mark-half-width)))
    (setq bookmark-fringe-mark 'my-square-half-width)))

(use-package emacs                      ; line numbers
  :custom
  ;; (display-line-numbers-type 'relative)
  (display-line-numbers-width 3)
  (display-line-numbers-widen t)
  :hook ((prog-mode conf-mode) . display-line-numbers-mode))

(use-package emacs                      ; line wrapping
  :custom
  (truncate-lines t)
  (truncate-partial-width-windows nil)
  ;; :config
  ;; (setq message-truncate-lines t)
  :preface
  ;; (defun my-truncate-lines-in-minibuffer ()
  ;;   (setq-local truncate-lines t))
  :hook (((text-mode help-mode) . visual-line-mode)
         ;; (minibuffer-setup . my-truncate-lines-in-minibuffer)
         ))

(use-package emacs                      ; mode line
  :custom
  (mode-line-format '("" mode-line-front-space
                      mode-line-mule-info
                      mode-line-client
                      mode-line-modified
                      mode-line-remote
                      mode-line-window-dedicated
                      mode-line-frame-identification
                      mode-line-buffer-identification
                      mode-line-format-right-align
                      mode-line-position
                      mode-line-modes))
  (mode-line-compact 'long)
  (column-number-mode t)
  (mode-line-position-column-format '(" C%C"))
  (mode-line-position-column-line-format '(" %l:%C"))
  (mode-line-percent-position nil))

(use-package modus-themes
  :ensure
  :demand
  :preface
  (defun my-modus-themes-custom-faces (&rest _)
    (modus-themes-with-colors
      (custom-set-faces
       `(combobulate-active-indicator-face ((,c :foreground ,fg-main)))
       `(combobulate-dimmed-indicator-face ((,c :inherit shadow)))
       `(combobulate-error-indicator-face ((,c :inherit error)))
       `(combobulate-query-highlight-fiery-flames-face ((,c :background ,bg-red-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-gleaming-gold-face ((,c :background ,bg-yellow-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-majestic-mercury-face ((,c :background ,bg-cyan-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-mysterious-mauve-face ((,c :background ,bg-magenta-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-radiant-rind-face ((,c :background ,bg-red-subtle :foreground ,fg-main)))
       `(combobulate-query-highlight-regal-ripples-face ((,c :background ,bg-blue-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-serene-shade-face ((,c :background ,bg-green-subtle :foreground ,fg-main)))
       `(combobulate-query-highlight-silver-shadows-face ((,c :background ,bg-active :foreground ,fg-main)))
       `(combobulate-query-highlight-vibrant-veggie-face ((,c :background ,bg-green-intense :foreground ,fg-main)))
       `(combobulate-query-highlight-underline-blue-face ((,c :underline ,underline-link)))
       `(combobulate-query-highlight-underline-red-face ((,c :underline ,underline-link-visited)))
       `(combobulate-query-query-anonymous-face ((,c :inherit modus-themes-bold :foreground ,fg-alt)))
       `(combobulate-query-query-builtin-face ((,c :inherit font-lock-builtin-face)))
       `(combobulate-query-query-constant-face ((,c :inherit font-lock-constant-face)))
       `(combobulate-query-query-doc-markup-face ((,c :inherit font-lock-doc-markup-face)))
       `(combobulate-query-query-keyword-face ((,c :inherit font-lock-keyword-face)))
       `(combobulate-query-query-predicate-builtin-face ((,c :inherit bold)))
       `(combobulate-query-query-string-face ((,c :inherit font-lock-string-face)))
       `(combobulate-refactor-choice-face ((,c :inherit modus-themes-slant :foreground ,info)))
       `(combobulate-refactor-cursor-face ((,c :foreground ,cursor)))
       `(combobulate-refactor-disabled-field-face ((,c :background ,bg-blue-subtle :foreground ,fg-main :extend nil)))
       `(combobulate-refactor-field-face ((,c :background ,bg-inactive :foreground ,fg-main :extend nil)))
       `(combobulate-refactor-highlight-face ((,c :inherit highlight)))
       `(combobulate-refactor-inactive-choice-face ((,c :inherit modus-themes-slant :foreground ,fg-dim)))
       `(combobulate-refactor-inactive-field-face ((,c :background ,bg-dim :foreground ,fg-dim :extend nil)))
       `(combobulate-refactor-label-face ((,c :background ,bg-search-replace :foreground ,fg-main)))
       `(combobulate-tree-branch-face ((,c :inherit shadow)))
       `(combobulate-tree-highlighted-node-face ((,c :inherit success)))
       `(combobulate-tree-normal-node-face ((,c :foreground ,fg-main)))
       `(combobulate-tree-pulse-node-face ((,c :background ,bg-blue-intense :extend t)))
       ))
    )
  (add-hook 'enable-theme-functions #'my-modus-themes-custom-faces)
  (custom-set-faces
   ;; don't extend the region to the edge of the window
   '(region ((t :extend nil))))
  :init
  (setq modus-themes-common-palette-overrides
        '((bg-region bg-ochre)
          (fg-region unspecified)
          (comment green-faint)
          (docstring green-faint)
          (cursor maroon)))
  :config
  (load-theme 'modus-operandi :no-confim)
  :bind ("<f5>" . modus-themes-toggle))

(use-package help
  :custom
  (help-window-keep-selected t))

(use-package tab-line
  :custom
  (tab-line-close-button-show nil)
  (tab-line-new-button-show nil))

(use-package window
  :config
  (keymap-unset other-window-repeat-map "o")
  :custom
  ;; (display-buffer-base-action
  ;;  '((display-buffer-reuse-window display-buffer-same-window)
  ;;    (reusable-frames . t)))
  (display-buffer-alist
   '(("\\`\\*\\(Warnings\\|Compile-Log\\)\\*\\'"
      (display-buffer-no-window)
      (allow-no-window . t))
     ("\\`\\*\\(Org \\(Select\\|Note\\)\\|Agenda Commands\\)\\*\\'"
      (display-buffer-in-side-window)
      (dedicated . t)
      (side . bottom)
      (slot . 0)
      (window-parameters . ((mode-line-format . none))))
     ))
  ;; (switch-to-buffer-obey-display-actions t)
  (switch-to-prev-buffer-skip-regexp
   '("\\*Quail Completions\\*"
     "\\*envrc\\*"
     "\\*EGLOT .+ events\\*"
     "\\*.+-format errors\\*"))
  (even-window-sizes nil)
  (fit-window-to-buffer-horizontally t)
  (split-width-threshold 140)
  (split-height-threshold 70)
  (window-resize-pixelwise t)
  (window-combination-resize t)
  (max-mini-window-height 0.2)
  :bind (("s-{" . previous-buffer)
         ("s-}" . next-buffer)
         ("s-w" . kill-current-buffer)
         ("s-n" . scratch-buffer)))

(use-package my-window
  :bind (("C-x 4 o" . my-move-buffer-other-window)))

(use-package minibuffer
  :custom
  (history-delete-duplicates t)
  (read-extended-command-predicate #'command-completion-default-include-p)
  (completions-detailed t)
  (minibuffer-electric-default-mode t)
  ;; (enable-recursive-minibuffers t)
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt))
  :hook
  (minibuffer-setup . cursor-intangible-mode))

;;; Editing

(use-package align
  :config
  (add-to-list 'align-rules-list
               '(text-numbers
                 (regexp . ".*? \\(-?[0-9.,]+[0-9., ]*\\).*")
                 (group . 1)
                 (justify . t)
                 (spacing . 0))))

(use-package abbrev
  :delight abbrev-mode
  :custom
  (abbrev-file-name (file-name-concat user-emacs-state-directory "abbrev_defs"))
  (abbrev-mode t)
  (abbrev-suggest t))

(use-package dabbrev
  :custom
  (dabbrev-ignored-buffer-regexps
   '("^[[:blank:]]+\\*.*"
     "^\\*.*\\*$")))

(use-package emacs                      ; clipboard
  :preface
  (defun my-delete-duplicates-from-kill-ring (string &rest _)
    (set 'kill-ring (delete string kill-ring)))
  (defun my-act-on-line-if-no-active-region (&rest _)
    (interactive
     (if mark-active (list (region-beginning) (region-end))
       (list (line-beginning-position)
             (line-beginning-position 2)))))
  :config
  (advice-add 'kill-new :before #'my-delete-duplicates-from-kill-ring)
  (advice-add 'kill-ring-save :before #'my-act-on-line-if-no-active-region)
  (advice-add 'kill-region :before #'my-act-on-line-if-no-active-region)
  (advice-add 'clipboard-kill-ring-save :before #'my-act-on-line-if-no-active-region)
  (advice-add 'clipboard-kill-region :before #'my-act-on-line-if-no-active-region)
  :custom
  (copy-region-blink-predicate 'ignore)
  (kill-do-not-save-duplicates t)
  (kill-whole-line t)
  (yank-excluded-properties t)
  (select-enable-clipboard nil)
  (select-enable-primary t)
  :bind (("s-c" . clipboard-kill-ring-save)
         ("s-x" . clipboard-kill-region)
         ("s-v" . clipboard-yank)
         ("C-S-k" . kill-whole-line)))

(use-package simple                     ; lines
  :custom
  (delete-selection-mode t)
  (line-move-visual nil)
  ;; (track-eol t)
  (duplicate-line-final-position -1))

(use-package my-simple                  ; text editing bindings
  :bind (("s-<return>" . add-line)
         ("s-k" . duplicate-lines)
         ("s-l" . mark-line)
         ("s-<" . shift-left)
         ("s->" . shift-right)
         ("M-P" . move-line-up)
         ("M-N" . move-line-down)
         ("M-o" . split-line-at-the-beginning)
         ("M-z" . zap-up-to-char)
         ("M-u" . upcase-dwim)
         ("M-U" . capitalize-dwim)
         ("M-l" . downcase-dwim)
         ("C-a" . back-to-indentation-or-beginning)
         ("s-<left>" . back-to-indentation-or-beginning)
         :map visual-line-mode-map
         ("C-a" . back-to-indentation-or-beginning)
         ("s-<left>" . back-to-indentation-or-beginning)))

(use-package emacs                      ; fill
  :custom
  (fill-column 88)
  (sentence-end-double-space nil)
  :config
  (unbind-key "C-x .")
  (unbind-key "C-x f")
  (unbind-key "C-x ;")
  (unbind-key "C-x C-n"))

(use-package emacs                      ; indent
  :custom
  (indent-tabs-mode nil)
  (tab-always-indent t)
  (standard-indent 4)
  (tab-width 4)
  ;; (tab-stop-list '(0 4))
  (comment-column 0)
  (electric-indent-actions '(yank)))

(use-package quail-russian-macintosh
  :custom
  (default-transient-input-method "compose")
  (default-input-method "russian-macintosh"))

(use-package isearch
  :custom
  (isearch-wrap-pause 'no)
  (isearch-lazy-count t)
  (isearch-repeat-on-direction-change t)
  (search-whitespace-regexp ".*?"))

(use-package ispell
  :defer
  :init
  ;; hunspell dictionary located at ~/Library/Spelling/ru_RU.{aff,dic}
  (setenv "DICTIONARY" "ru_RU"))

(use-package combobulate
  :vc (:url "https://github.com/mickeynp/combobulate" :rev :newest)
  :demand
  :custom
  (combobulate-flash-node nil)
  (combobulate-proffer-allow-numeric-selection nil)
  :hook
  (prog-mode . combobulate-mode)
  (yaml-ts-mode . combobulate-mode))

(use-package emacs                      ; mark ring
  :preface
  (defun my-delete-duplicates-from-mark-ring (&rest _)
    (set 'mark-ring (delete (mark-marker) mark-ring)))
  (advice-add 'push-mark :after #'my-delete-duplicates-from-mark-ring)
  (advice-add 'pop-mark :before #'my-delete-duplicates-from-mark-ring)
  :config
  (use-package my-simple
    :bind (("s-[" . pop-local-mark)
           ("M-s-[" . pop-global-mark)))
  :custom
  (mark-ring-max 6)
  (global-mark-ring-max 8)
  (exchange-point-and-mark-highlight-region nil))

(use-package mouse
  :custom
  (context-menu-mode t)
  (mouse-wheel-tilt-scroll t)
  (mouse-wheel-flip-direction t))

;; (use-package multiple-cursors
;;   :custom
;;   (mc/match-cursor-style nil)
;;   (mc/always-run-for-all t)
;;   :preface
;;   (defun my-multiple-cursors-mode-locals ()
;;     (setq-local cursor-type 'box))
;;   (defun my-multiple-cursors-mode-locals-reset ()
;;     (kill-local-variable 'cursor-type))
;;   :hook
;;   ((multiple-cursors-mode-enabled . my-multiple-cursors-mode-locals)
;;    (multiple-cursors-mode-disabled . my-multiple-cursors-mode-locals-reset))
;;   :bind
;;   (("C-;" . mc/mark-next-like-this)
;;    ("C-M-;" . mc/skip-to-next-like-this)
;;    ("s-<mouse-1>" . mc/add-cursor-on-click)
;;    :map mc/keymap
;;    ("<return>" . nil)))

(use-package elec-pair
  :custom
  (electric-pair-mode t)
  (electric-pair-skip-whitespace nil)
  (delete-pair-blink-delay 0)
  ;; (delete-pair-push-mark t)
  (show-paren-when-point-inside-paren t)
  (show-paren-not-in-comments-or-strings 'all)
  :bind
  (("C-S-d" . delete-pair)))

(use-package emacs                      ; scroll
  :custom
  (scroll-preserve-screen-position t)
  (scroll-error-top-bottom t))

;; (use-package substitute
;;   :ensure
;;   :bind (("M-# d" . substitute-target-in-defun)
;;          ("M-# b" . substitute-target-in-buffer)
;;          ("M-# s" . substitute-target-below-point)
;;          ("M-# r" . substitute-target-above-point)))

(use-package subword
  :delight
  :custom
  (global-subword-mode t))

(use-package transform-case
  :bind
  ("M-c" . transform-case))

(use-package transform-number
  :bind
  ("C-=" . increment-number))

(use-package emacs                      ; undo
  :custom
  (undo-no-redo t)
  :bind
  ("s-Z" . undo-redo))

;;; Files

(use-package emacs                      ; files maintenance
  :custom
  (create-lockfiles nil)
  (make-backup-files nil)
  (delete-by-moving-to-trash t))

(use-package autorevert
  :custom
  (global-auto-revert-mode t)
  (global-auto-revert-non-file-buffers t))

(use-package emacs                      ; autosave
  :custom
  (auto-save-list-file-prefix (file-name-concat user-emacs-cache-directory ".saves-")))

(use-package bookmark
  :custom
  (bookmark-default-file (file-name-concat user-emacs-state-directory "bookmarks"))
  (bookmark-save-flag nil))

(use-package files                      ; siblings
  :custom
  (find-sibling-rules '(("\\([^/]+\\)\\.c\\'" "\\1.h")
                        ("\\([^/]+\\)\\.h\\'" "\\1.c")
                        ("\\([^/]+\\)\\.cpp\\'" "\\1.hpp")
                        ("\\([^/]+\\)\\.hpp\\'" "\\1.cpp")
                        ("\\([^/]+\\)\\.cpp\\'" "\\1.h")
                        ("\\([^/]+\\)\\.h\\'" "\\1.cpp")
                        ("\\([^/]+\\)\\.cpp\\'" "\\1.inl")
                        ("\\([^/]+\\)\\.inl\\'" "\\1.cpp")
                        ("\\([^/]+\\)\\.go\\'" "\\1_test.go")
                        ("\\([^/]+\\)_test\\.go\\'" "\\1.go")))
  :bind
  ("M-g s" . find-sibling-file))

(use-package saveplace
  :preface
  (setq save-place-file (file-name-concat user-emacs-state-directory "places"))
  :custom
  (save-place-mode t))

;;; Languages

(use-package cc-mode
  :defer
  :config
  (use-package my-reformatter)
  :bind (:map c-mode-map
              ("C-c C-f" . astyle-format-buffer))
  :custom
  (c-basic-offset 4)
  (c-default-style '((java-mode . "java")
                     (awk-mode . "awk")
                     (csharp-mode . "csharp")
                     (other . "k&r"))))

(use-package c-ts-mode
  :defer
  :preface
  (defun my-c-ts-base-mode-locals ()
    (c-ts-mode-toggle-comment-style -1))
  :hook
  (c-ts-base-mode . my-c-ts-base-mode-locals)
  :config
  (use-package my-reformatter)
  :custom
  (c-ts-mode-indent-offset 4)
  (c-ts-mode-indent-style 'k&r)
  :bind (:map c-ts-base-mode-map
              ("C-c C-f" . astyle-format-buffer))
  :mode
  ("\\.ino\\'" . c++-ts-mode)
  ("\\.inl\\'" . c++-ts-mode))

(use-package d2-ts-mode
  :defer
  :mode
  ("\\.d2\\'" . d2-ts-mode))

(use-package graphql-ts-mode
  :defer
  :custom
  (graphql-ts-indent-offset 4)
  :mode
  ("\\.graphql\\'"  . graphql-ts-mode)
  ("\\.graphqls\\'"  . graphql-ts-mode)
  ("\\.gql\\'"  . graphql-ts-mode))

(use-package haskell
  :defer
  :config
  (setq haskell-check-error-fringe nil)
  (setq haskell-check-warning-fringe nil)
  (setq haskell-check-hole-fringe nil))

(use-package elm-mode
  :defer
  :config
  ;; makes `elm-documentation-lookup' work
  (defun elm-package-latest-version (package)
    "Get the latest version of PACKAGE."
    (let ((package (-find (lambda (p)
                            (let-alist p
                              (equal .name package)))
                          elm-package--contents)))
      (if (not package)
          (error "Package not found")
        (let-alist package
          (elt .versions 0))))))

(use-package emmet-mode
  :defer
  :hook ((sgml-mode . emmet-mode)
         (css-mode . emmet-mode))
  :bind (:map emmet-mode-keymap
         ("C-M-i" . emmet-expand-line))
  :config
  (unbind-key "C-j" emmet-mode-keymap))

(use-package go-ts-mode
  :defer
  :config
  (use-package my-reformatter)
  (use-package my-go)
  (add-to-list 'compilation-error-regexp-alist 'go-test)
  (add-to-list 'compilation-error-regexp-alist-alist
               '(go-test . ("^\\s-+\\(?:Error Trace:\\s-+\\)?\\(\\([^()\t\n]+\\):\\([0-9]+\\)\\):?" 2 3 nil nil 1)) t)
  :custom
  (go-ts-mode-indent-offset 4)
  :bind
  (:map go-ts-mode-map
        ("C-c C-f" . go-format-buffer)
        ("C-c t t" . go-ts-mode-test-function-at-point)
        ("C-c t f" . go-ts-mode-test-this-file)
        ("C-c t p" . go-ts-mode-test-this-package)
        ("C-c d t" . my-go-debug-test-function-at-point))
  :mode
  ("\\.go\\'" . go-ts-mode)
  ("/go\\.mod\\'" . go-mod-ts-mode))

(use-package mhtml-mode
  :mode
  ("\\.html\\'" . mhtml-mode))

(use-package json-ts-mode
  :custom
  (json-ts-mode-indent-offset 4))

(use-package lua-ts-mode
  :mode
  ("\\.lua\\'" . lua-ts-mode))

;; (use-package markdown-mode
;;   :custom
;;   (markdown-open-command "marked")
;;   (markdown-asymmetric-header t)
;;   :mode
;;   ("README\\.md\\'" . gfm-mode))

(use-package markdown-ts-mode
  :config
  (require 'markdown-ts-mode-x)
  :mode
  ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'"))

(use-package protobuf-mode
  :defer
  :preface
  (defun my-protobuf-mode-locals ()
    (defconst protobuf-style
      '((c-basic-offset . 2)
        (indent-tabs-mode . nil)))
    (c-add-style "protobuf" protobuf-style t))
  :hook
  (protobuf-mode . my-protobuf-mode-locals)
  :mode
  ("\\.proto\\'" . protobuf-mode))

(use-package python
  :defer
  :preface
  (defun my-python-base-mode-locals ()
    (setq-local tab-width 4
                comment-inline-offset 2))
  :hook
  (python-base-mode . my-python-base-mode-locals)
  :custom
  (python-fill-docstring-style 'pep-257-nn)
  (python-indent-def-block-scale 1)
  (python-check-command "ruff check --output-format concise --color never")
  (python-interpreter "python3")
  (python-shell-interpreter "python3")
  (python-flymake-command
   '("ruff" "check" "--output-format" "concise" "--color" "never" "-"))
  (python-flymake-command-output-pattern
   '("^\\(?:-\\):\\(?1:[0-9]+\\):\\(?:\\(?2:[0-9]+\\):?\\)? \\(?3:.*\\)$"
     1 2 nil 3))
  (python-flymake-msg-alist
   '(("\\(^redefinition\\|.*unused.*\\|used$\\)" . :warning)
     ("\\(un-sorted\\|un-formatted\\)" . :note)))
  (python-indent-guess-indent-offset-verbose nil)
  :config
  (use-package my-reformatter)
  (define-skeleton python-skeleton-ifmain
    "Insert top-level code environment check"
    nil
    "if __name__ == \"__main__\":\n"
    >)
  (define-abbrev python-base-mode-abbrev-table "ifmain"
    "" 'python-skeleton-ifmain)
  (unbind-key "C-c C-j" python-mode-map)    ; imenu
  (unbind-key "C-c C-j" python-ts-mode-map) ; imenu
  :bind (:map python-mode-map
              ("C-c C-h" . python-eldoc-at-point)
              ("C-c C-f" . ruff-format-buffer)
              :map python-ts-mode-map
              ("C-c C-h" . python-eldoc-at-point)
              ("C-c C-f" . ruff-format-buffer)))

;; (use-package python                  ; solves python shell communication issues on macos
;;   :defer
;;   :preface
;;   (defun my-python-delete-eval-expressions (output)
;;     (string-join
;;      (seq-remove
;;       (apply-partially 'string-prefix-p "__PYTHON_EL_")
;;       (string-lines output nil t))))
;;   (defun my-inferior-python-mode-locals ()
;;     (setq-local comint-process-echoes t)
;;     (add-to-list (make-local-variable 'comint-preoutput-filter-functions)
;;                  #'my-python-delete-eval-expressions))
;;   :hook
;;   (inferior-python-mode . my-inferior-python-mode-locals)
;;   :config
;;   (advice-add 'python-eldoc--get-doc-at-point
;;               :filter-return #'my-python-delete-eval-expressions)
;;   :custom
;;   (python-shell-completion-native-enable nil))

(use-package re-builder
  :custom
  (reb-re-syntax 'string))

(use-package rust-ts-mode
  :mode
  ("\\.rs\\'" . rust-ts-mode))

(use-package sql-presto
  :after sql)

(use-package sgml-mode
  :custom
  (sgml-basic-offset 4)
  :bind (:map sgml-mode-map
         ("C-M-n" . sgml-skip-tag-forward)
         ("C-M-p" . sgml-skip-tag-backward)))

(use-package swift-ts-mode
  :mode
  ("\\.swift\\'" . swift-ts-mode))

(use-package typescript-ts-mode
  :mode
  ("\\.ts\\'" . typescript-ts-mode)
  ("\\.tsx\\'" . tsx-ts-mode))

(use-package yaml-ts-mode
  :defer
  :init
  (defun my-yaml-ts-mode-locals ()
    (setq-local treesit-font-lock-level 1)
    (treesit-font-lock-recompute-features))
  :hook
  (yaml-ts-mode . my-yaml-ts-mode-locals)
  :mode
  ("\\.ya?ml\\'" . yaml-ts-mode))

(use-package zig-mode
  :defer
  :custom
  (zig-format-on-save nil))

;;; Tools

(use-package avy
  :config
  (use-package my-avy)
  :bind
  (("M-g w" . avy-goto-word-or-subword-1)
   ("C-;" . avy-goto-char-timer)
   :map isearch-mode-map
   ("C-;" . avy-isearch)))

(use-package calendar
  :defer
  :custom
  (calendar-week-start-day 1))

(use-package code-cells
  :defer
  :bind
  (:map code-cells-mode-map
        ("C-c C-c" . code-cells-eval)))

(use-package comint
  :defer
  :custom
  (comint-input-ignoredups t))

(use-package compile
  :defer
  :custom
  (compilation-max-output-line-length nil)
  (compilation-filter-hook '(ansi-color-compilation-filter))
  :init
  (defun my-recompile (&optional edit-command)
    (declare (interactive-only "use `compile' or `recompile' instead."))
    (interactive "P")
    (let ((current-prefix-arg nil))
      (if edit-command (call-interactively #'compile) (recompile))))
  (defun my-compilation-mode-remap-faces ()
    (face-remap-add-relative 'nobreak-space :underline nil))
  :bind
  (("C-c C-c" . my-recompile)
   ("C-c C-k" . kill-compilation))
  :hook
  (compilation-mode . my-compilation-mode-remap-faces)
  (compilation-mode . visual-line-mode)
  (compilation-mode . visual-wrap-prefix-mode))

(use-package corfu
  :ensure
  :custom
  (global-corfu-mode t)
  (corfu-cycle t)
  :preface
  (defun corfu-enable-in-minibuffer ()
    "Enable Corfu in the minibuffer if `completion-at-point' is bound."
    (when (where-is-internal #'completion-at-point (list (current-local-map)))
      (setq-local corfu-echo-delay nil
                  corfu-popupinfo-delay nil)
      (corfu-mode 1)))
  :hook
  (minibuffer-setup . corfu-enable-in-minibuffer)
  :bind
  (:map corfu-map
        ("SPC" . corfu-insert-separator)
        ("M-TAB" . corfu-complete)))

(use-package csv-mode
  :defer
  :mode
  ("\\.[Cc][Ss][Vv]\\'" . csv-mode)
  ("\\.tsv\\'" . tsv-mode))

(use-package dape
  :defer
  :custom
  (dape-buffer-window-arrangement 'gud)
  (dape-many-windows nil)
  (dape-info-hide-mode-line nil)
  (dape-inlay-hints nil)
  (dape-request-timeout 60))

(use-package denote
  :defer
  :custom
  (denote-directory "~/Documents/Notes")
  (denote-dired-directories (list denote-directory))
  (denote-known-keywords nil)
  (denote-history-completion-in-prompts nil)
  :config
  (add-hook 'dired-mode-hook #'denote-dired-mode-in-directories))

(use-package dired
  :custom
  (dired-listing-switches "-Ahl")
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-auto-revert-buffer t)
  (dired-free-space nil)
  (dired-hide-details-hide-symlink-targets nil)
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  :hook
  ((dired-mode . dired-hide-details-mode)
   (dired-mode . hl-line-mode)))

(use-package doc-view
  :defer
  :custom
  (doc-view-pdf->png-converter-function 'doc-view-pdf->png-converter-mupdf)
  (doc-view-mupdf-use-svg t))

(use-package ediff
  :custom
  (ediff-keep-variants nil)
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-window-setup-function 'ediff-setup-windows-plain))

(use-package eglot
  :defer
  :init
  (setq eglot-stay-out-of '(imenu))
  :config
  (cl-defmethod xref-backend-identifier-at-point
    :extra "fallback" :around ((_backend (eql eglot)))
    (let ((found (cl-call-next-method))
          (thing (thing-at-point 'symbol)))
      (if (and (equal found "LSP identifier at point") thing)
          (substring-no-properties thing)
        found)))
  (add-to-list 'eglot-server-programs
               `((c-mode c-ts-mode c++-mode c++-ts-mode objc-mode) . ("clangd" "--query-driver=**")))
  :custom
  (eglot-code-action-indications '(eldoc-hint))
  (eglot-ignored-server-capabilities '(:documentHighlightProvider
                                       :documentFormattingProvider
                                       :documentRangeFormattingProvider
                                       :documentOnTypeFormattingProvider
                                       :inlayHintProvider
                                       :semanticTokensProvider))
  (eglot-extend-to-xref t)
  (eglot-documentation-renderer #'markdown-ts-view-mode)
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-report-progress nil)
  :bind
  (:map eglot-mode-map
        ("C-c ." . eglot-find-implementation)
        ("C-c e" . eglot-code-actions)))

(use-package eldoc
  :custom
  (eldoc-minor-mode-string nil)
  (eldoc-echo-area-display-truncation-message nil)
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-echo-area-prefer-doc-buffer t))

(use-package eldoc-dox
  :custom
  (eldoc-box-clear-with-C-g t)
  :bind
  (("C-h ." . eldoc-box-help-at-point)))

(use-package embark
  :defer
  :bind
  (("C-." . embark-act)))

(use-package envrc
  :ensure
  :custom
  (envrc-none-lighter nil)
  (envrc-lighter nil)
  :hook
  (after-init . envrc-global-mode))     ; should be loaded late in startup sequence

(use-package flymake
  :custom
  (flymake-mode-line-lighter "")
  (flymake-suppress-zero-counters nil)
  (flymake-error-bitmap '(my-exclamation-mark-half-width compilation-error))
  (flymake-warning-bitmap '(my-exclamation-mark-half-width compilation-warning))
  (flymake-note-bitmap '(my-exclamation-mark-half-width compilation-info))
  :bind (:map flymake-mode-map
              ("C-c C-n" . flymake-goto-next-error)
              ("C-c C-p" . flymake-goto-prev-error)))

(use-package ghostel
  :defer
  :init
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (defun my-ghostel-mode-remap-faces ()
    (face-remap-add-relative 'nobreak-space :underline nil))
  :config
  (add-to-list 'project-kill-buffer-conditions '(derived-mode . ghostel-mode))
  :custom
  (ghostel-readonly-fake-cursor nil)
  (ghostel-readonly-fast-exit nil)
  (ghostel-status-mode-line-labels 'words)
  :bind (:map project-prefix-map
              ("s" . ghostel-project))
  :hook
  (ghostel-mode . my-ghostel-mode-remap-faces)
  (ghostel-mode . ghostel-ime-mode))

(use-package gud
  :defer
  :custom
  (gud-highlight-current-line t))

(use-package ibuffer
  :defer
  :custom
  (ibuffer-display-summary nil)
  :bind ("C-x C-b" . ibuffer))

(use-package ibuffer-vc
  :ensure
  :defer
  :custom
  (ibuffer-formats
   '((mark modified read-only vc-status-mini " "
           (name 32 32 :left :elide)
           " "
           (mode 16 16 :left :elide)
           " "
           vc-relative-file)))
  :hook
  (ibuffer . ibuffer-vc-set-filter-groups-by-vc-root))

(use-package imenu
  :custom
  (imenu-auto-rescan t)
  (imenu-flatten 'prefix))

(use-package magit
  :defer
  :init
  (setq magit-auto-revert-mode nil) ; global-auto-revert-mode is enabled
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t)
  :custom
  (magit-define-global-key-bindings nil)
  (magit-bind-magit-project-status nil)
  ;; (magit-auto-revert-mode nil)
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-section-visibility-indicators '((my-right-arrow-half-width . my-left-arrow-half-width) ("…" . t)))
  :bind (("C-c g" . magit-dispatch)
         ("C-c f" . magit-file-dispatch)
         :map project-prefix-map
         ("m" . magit-project-status)))

(use-package forge
  :defer
  :custom
  (forge-database-file
   (file-name-concat user-emacs-state-directory "forge-database.sqlite")))

(use-package man
  :custom
  (Man-notify-method 'thrifty))

(use-package marginalia
  :ensure
  :bind
  (:map minibuffer-local-map
        ("M-A" . marginalia-cycle))
  :custom
  (marginalia-mode t))

(use-package package
  :custom
  (package-install-upgrade-built-in t)
  :config
  (use-package my-package))

(use-package package-vc
  :custom
  (package-vc-register-as-project nil))

(use-package org
  :defer
  :custom
  ;; (org-special-ctrl-a/e t)
  (org-use-speed-commands t)
  (org-export-backends '(html md org))
  (org-modules nil)
  (org-cycle-separator-lines 0)
  (org-startup-folded 'fold)
  (org-cycle-hide-block-startup nil)
  (org-cycle-hide-drawer-startup t)
  (org-edit-src-content-indentation 0)
  (org-id-locations-file (file-name-concat user-emacs-state-directory "org-id-locations"))
  (org-babel-load-languages
   '((emacs-lisp . t)
     (gnuplot . t)
     (python . t)
     (shell . t)))
  (org-babel-python-command-nonsession "python3")
  ;; :bind
  ;; (:map org-mode-map
  ;;       ("C-M-n" . org-next-visible-heading)
  ;;       ("C-M-p" . org-previous-visible-heading))
  :config
  (add-to-list 'org-src-lang-modes '("json" . json-ts))
  ;; see https://karthinks.com/software/it-bears-repeating/
  (defvar org-link-repeat-map
    (let ((map (make-sparse-keymap)))
      (define-key map (kbd "C-n") 'org-next-link)
      (define-key map (kbd "C-p") 'org-previous-link)
      map))
  (dolist (cmd '(org-next-link org-previous-link))
    (put cmd 'repeat-map 'org-link-repeat-map)))

(use-package ob-d2
  :after org
  :config
  (add-to-list 'org-src-lang-modes '("d2" . d2-ts))
  (org-babel-do-load-languages
   'org-babel-load-languages
   (append org-babel-load-languages '((d2 . t)))))

(use-package orderless
  :ensure
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package outline
  :custom
  (outline-minor-mode-cycle t)
  (outline-minor-mode-prefix "\C-c\C-o"))

(use-package my-project
  :demand
  :init
  (defun my-project-recompile (&optional edit-command)
    (declare (interactive-only "use `project-compile' or `project-recompile' instead."))
    (interactive "P")
    (let ((current-prefix-arg nil))
      (if edit-command (call-interactively #'project-compile) (project-recompile))))
  :config
  (setq frame-title-format '("%b" (:eval (my-current-project-file-suffix))))
  :custom
  (project-list-file (file-name-concat user-emacs-state-directory "projects"))
  :bind (:map project-prefix-map
              ("S" . my-project-vc-create-branch-from-default)
              ("c" . my-project-recompile)))

(use-package recentf
  :custom
  (recentf-save-file (file-name-concat user-emacs-state-directory "recentf"))
  (recentf-mode t))

(use-package repeat
  :custom
  (repeat-mode t)
  ;; :bind (("C-." . repeat)
  ;;        ("C-z" . repeat-complex-command))
  )

(use-package savehist
  :custom
  (savehist-file (file-name-concat user-emacs-state-directory "history"))
  (savehist-mode t))

(use-package shell-maker
  :defer
  :custom
  (shell-maker-root-path user-emacs-state-directory))

(use-package tramp
  :preface
  (setq tramp-persistency-file-name (file-name-concat user-emacs-state-directory "tramp")))

(use-package transient
  :custom
  (transient-history-file
   (file-name-concat user-emacs-state-directory "transient/history.el"))
  (transient-levels-file
   (file-name-concat user-emacs-state-directory "transient/levels.el"))
  (transient-values-file
   (file-name-concat user-emacs-state-directory "transient/values.el")))

(use-package uniquify
  :custom
  (uniquify-buffer-name-style 'forward))

(use-package url
  :defer
  :custom
  (url-configuration-directory
   (file-name-concat user-emacs-state-directory "url")))

(use-package vc
  :custom
  (vc-display-status 'no-backend)
  (vc-follow-symlinks t)
  (vc-handled-backends '(Git))
  (vc-git-diff-switches '("--histogram")))

(use-package verb
  :defer
  :custom
  (verb-json-use-mode 'json-ts-mode)
  (verb-auto-kill-response-buffers t)
  :config
  (define-key org-mode-map (kbd "C-c C-r") verb-command-map)
  (org-babel-do-load-languages
   'org-babel-load-languages
   (append org-babel-load-languages '((verb . t)))))

(use-package vertico
  :ensure
  :custom
  (vertico-mode t)
  (vertico-cycle t))

(use-package which-key
  :delight which-key-mode
  :custom
  (which-key-mode t)
  (which-key-show-early-on-C-h t)
  (which-key-idle-delay 10000)
  (which-key-idle-secondary-delay 0.05))

(use-package xref
  :custom
  (xref-history-storage #'xref-window-local-history))

;;; Epilogue

(load custom-file :no-error-if-file-is-missing)

(server-start)
