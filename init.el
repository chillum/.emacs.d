;;; init.el -- Emacs configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;;  https://github.com/chillum/.emacs.d
;;; Code:

;; Set fonts and window geometry. Override with:
;;  M-x customize-face default
(set-face-font 'default
               (concat
                (if (eq system-type 'darwin)
                    "Menlo"
                  "DejaVu Sans Mono")
                "-" "12"))

;; M-x customize
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load-file custom-file)

;; base configuration
(if (eq system-type 'darwin)
    (setq trash-directory "~/.Trash"))

(bind-keys
 ("C-x C-b" . ibuffer)
 ("C-c q" . comment-line)
 ("C-c k" . kill-current-buffer)
 ("s-w" . kill-current-buffer)
 ("s-o" . find-file)
 ("<C-wheel-up>" . mwheel-scroll)
 ("<C-wheel-down>" . mwheel-scroll)
 :map emacs-lisp-mode-map
 ("C-c u" . customize-variable))

(defalias 'perl-mode 'cperl-mode)

(use-package dired-x
  :hook (dired-mode . dired-omit-mode))
(use-package flyspell
  :if (executable-find "aspell")
  :hook (text-mode . flyspell-mode))

(use-package text-mode
  :mode "NOTICE\\|LICENSE\\'")
(use-package conf-mode
  :mode "\\.\\(service\\|socket\\|target\\|timer\\|cnf\\)\\'")
(use-package shell-script-mode
  :mode "\\.zsh_history\\'")
(use-package ruby-mode
  :mode "\\.irb_history\\'")
(use-package xml-mode
  :mode "\\.plist\\'")
(use-package java-mode
  :mode ("\\.groovy\\'"
         "Jenkinsfile"))
(use-package json-ts-mode
  :mode "\\.js[hl]intrc\\'"
  :init (add-to-list 'major-mode-remap-alist
                     '(js-json-mode . json-ts-mode)))

;; clipboard normalization
(defun clean-clipboard (orig-fun)
  "Normalize CR endings, bullets, and smart quotes via ORIG-FUN."
  (let ((text (funcall orig-fun)))
    (if (stringp text)
        (let* ((s (replace-regexp-in-string "\r\n?" "\n" text))
               (s (replace-regexp-in-string "^[ \t]*[•·][ \t\u00a0]+" "* " s))
               (s (replace-regexp-in-string "[’‘]" "'" s))
               (s (replace-regexp-in-string "[“”]" "\"" s)))
          s)
      text)))

(advice-add 'gui-selection-value :around #'clean-clipboard)

;; ELPA packages
(package-initialize)
(unless package-alist (package-refresh-contents))
(package-install-selected-packages)

(use-package color-theme-sanityinc-solarized
  :if window-system
  :init (load-theme 'sanityinc-solarized-dark))

(use-package exec-path-from-shell
  :if (eq window-system 'ns)
  :init (exec-path-from-shell-initialize))
(use-package move-text
  :init (move-text-default-bindings))

(use-package company
  :config (setq company-lighter nil)
  :hook (prog-mode-hook . company-mode))
(use-package projectile
  :bind
  ("C-c o" . projectile-compile-project)
  ("C-c t" . projectile-test-project)
  ("C-c f" . projectile-find-references)
  :functions projectile-register-project-type
  :config
  (projectile-register-project-type
   'rake '("Rakefile") :compile "rake" :test "rake test")
  (projectile-register-project-type
   'make '("Makefile") :compile "make" :test "make test"))
(use-package dash-at-point
  :if (package-installed-p 'dash-at-point)
  :bind ("C-c d" . dash-at-point))
(use-package flycheck
  :bind ("C-c l" . flycheck-list-errors)
  :functions flycheck-checker-get
  ; don't fail on every @use from local dir in sass
  :config (with-eval-after-load 'flycheck
            (let ((cmd (flycheck-checker-get 'scss 'command)))
              (unless (assoc 'eval cmd)
                (setf (flycheck-checker-get 'scss 'command)
                      (append (butlast cmd)
                              '((eval (when buffer-file-name
                                        (concat "--load-path="
                                                (file-name-directory buffer-file-name)))))
                              (last cmd)))))))
(use-package magit
  :bind ("C-c m" . magit-status)
  :mode ("/\\.dockerignore\\'" . gitignore-mode))

(use-package apache-mode
  :config (setq apache-indent-level 2))
(use-package markdown-mode
  :mode "\\.text\\'")
(use-package js2-mode
  :mode "\\.js\\'")
(use-package nginx-mode
  :mode "/nginx/sites-\\(available\\|enabled\\)/")
(use-package yaml-mode
  :mode ("\\.ya?ml\\.\\(go\\)?tmpl\\'"
         "yarn\\.lock\\'"
         "/\\.kube/config\\'"
         "\\.ebextensions/.*\\.config\\'")
  :hook (yaml-mode . go-template-helper-mode))

(use-package whitespace-cleanup-mode
  :hook (prog-mode-hook . whitespace-cleanup-mode)
  :config (let ((entry (assq 'whitespace-cleanup-mode minor-mode-alist)))
            (when entry ; move to the end of modebar
              (setq minor-mode-alist
                    (append (delq entry minor-mode-alist) (list entry))))))

(provide 'init)
;;; init.el ends here
