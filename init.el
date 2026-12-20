;;; init.el -- Emacs configuration  -*- lexical-binding: t; -*-
;;; Commentary:
;;;  https://github.com/chillum/.emacs.d
;;; Code:

;; Set fonts and window geometry. Customize this with:
;;  M-x customize-face default
(set-face-font 'default
               (concat
                (if (eq system-type 'darwin)
                    "Menlo"
                  "DejaVu Sans Mono")
                "-"
                "12"))

(if (eq system-type 'darwin)
    (setq trash-directory "~/.Trash"))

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

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(auto-save-default nil)
 '(auto-save-list-file-prefix nil)
 '(blink-cursor-mode nil)
 '(c-default-style
   '((java-mode . "java") (awk-mode . "awk") (other . "stroustrup")))
 '(column-number-mode t)
 '(company-idle-delay 0.25)
 '(company-minimum-prefix-length 2)
 '(css-indent-offset 2)
 '(custom-safe-themes
   '("48d34b6afe72407ca494387c8bea495bb2deee96bd88516f302db1f11e1810a1" default))
 '(dash-at-point-mode-alist
   '((css-mode . "css,html") (less-css-mode . "css,html") (web-mode . "html,css,javascript")
     (html-mode . "html,css,javascript") (haml-mode . "html,css,javascript") (js2-mode . "javascript,nodejs")
     (apache-mode . "apache") (nginx-mode . "nginx") (puppet-mode . "puppet") (go-mode . "godoc,go")
     (python-mode . "python,tornado,django") (ruby-mode . "ruby,rubygems") (sh-mode . "bash,manpages")
     (sql-mode . "psql") (terraform-mode . "terraform")))
 '(default-frame-alist '((height . 54) (width . 160) (top . 160) (left . 475)))
 '(default-input-method "ukrainian-computer")
 '(delete-selection-mode t)
 '(dired-auto-revert-buffer 'dired-directory-changed-p)
 '(dired-free-space nil)
 '(dired-listing-switches "-alh")
 '(dired-omit-extensions '(".swp"))
 '(dired-omit-files
   "^\\.DS_Store$\\|^Thumbs\\.db$\\|^\\.CFUserTextEncoding$\\|^\\.localized$\\|^\\.git$\\|^\\.terraform$\\|^\\.ruby-lsp$\\|^\\.$")
 '(dired-recursive-copies 'always)
 '(dired-recursive-deletes 'always)
 '(eshell-hist-ignoredups t)
 '(fill-column 120)
 '(flycheck-completion-system 'ido)
 '(flyspell-mode-line-string " Spell")
 '(global-auto-revert-mode t)
 '(global-visual-line-mode t)
 '(icomplete-mode t)
 '(ido-everywhere t)
 '(ido-mode 'both nil (ido))
 '(ido-save-directory-list-file "~/.emacs.d/ido.last")
 '(indent-tabs-mode nil)
 '(inhibit-startup-screen t)
 '(initial-scratch-message nil)
 '(jedi:complete-on-dot t)
 '(js-indent-level 2)
 '(js2-basic-offset 2)
 '(js2-include-node-externs t)
 '(js2-skip-preprocessor-directives t)
 '(large-file-warning-threshold nil)
 '(magit-auto-revert-mode nil)
 '(magit-push-always-verify nil)
 '(magit-revert-buffers t t)
 '(make-backup-files nil)
 '(mouse-scroll-delay 0)
 '(package-archives
   '(("melpa" . "https://melpa.org/packages/") ("gnu" . "https://elpa.gnu.org/packages/")
     ("nongnu" . "https://elpa.nongnu.org/nongnu/")))
 '(package-selected-packages
   '(ansible apache-mode color-theme-sanityinc-solarized company csv-mode dash-at-point dockerfile-mode
             exec-path-from-shell flx-ido flycheck git-modes go-mode go-template-helper-mode go-template-mode haml-mode
             inf-ruby js2-mode json-mode magit markdown-mode move-text nginx-mode php-mode projectile puppet-mode rg
             terraform-mode whitespace-cleanup-mode yaml-mode))
 '(projectile-mode-line '(:eval (format " [%s]" (projectile-project-name))))
 '(require-final-newline 'ask)
 '(ring-bell-function 'ignore)
 '(sentence-end-double-space nil)
 '(server-mode t)
 '(show-paren-mode t)
 '(split-width-threshold 180)
 '(sql-product 'postgres)
 '(tab-width 4)
 '(tool-bar-mode nil)
 '(tramp-default-method "ssh")
 '(web-mode-code-indent-offset 2)
 '(web-mode-css-indent-offset 2)
 '(web-mode-enable-auto-closing nil)
 '(web-mode-enable-auto-quoting nil)
 '(web-mode-markup-indent-offset 2))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ansible::task-label-face ((t nil))))
;; Base configuration
(fset 'yes-or-no-p 'y-or-n-p)
(fset 'perl-mode 'cperl-mode)

(setq apache-indent-level 2
      dired-omit-mode t)

(add-hook 'dired-load-hook #'(lambda () (require 'dired-x)))

(if (executable-find "aspell")
    (add-hook 'text-mode-hook 'flyspell-mode))

(global-set-key "\C-x\C-b" 'ibuffer)

(global-set-key (kbd "s-w") 'kill-current-buffer)
(global-set-key (kbd "s-o") 'find-file)

(add-to-list 'auto-mode-alist '("\\.\\(?:service\\|socket\\|target\\|timer\\|cnf\\)\\'" . conf-mode))
(add-to-list 'auto-mode-alist '("\\.zsh_history\\'" . shell-script-mode))
(add-to-list 'auto-mode-alist '("\\.plist\\'" . xml-mode))
(add-to-list 'auto-mode-alist '("\\.groovy\\'" . java-mode))
(add-to-list 'auto-mode-alist '("Jenkinsfile" . java-mode))

;; ELPA packages
(when (fboundp 'package-initialize)
  (package-initialize)
  (unless package-alist
    (package-refresh-contents))
  (package-install-selected-packages)

  (if window-system (load-theme 'sanityinc-solarized-dark) t)
  (move-text-default-bindings)

  (if (eq window-system 'ns)
      (exec-path-from-shell-initialize))

  (projectile-mode t)
  (projectile-register-project-type 'rake '("Rakefile") :compile "rake" :test "rake test")
  (projectile-register-project-type 'make '("Makefile") :compile "make" :test "make test")
  (global-flycheck-mode t)

  (add-hook 'prog-mode-hook 'company-mode)
  (add-hook 'prog-mode-hook 'whitespace-cleanup-mode)
  (add-hook 'yaml-mode-hook 'go-template-helper-mode)

  (global-set-key "\C-cm" 'magit-status)
  (global-set-key "\C-cp" 'flycheck-list-errors)
  (global-set-key "\C-co" 'projectile-compile-project)
  (global-set-key "\C-cd" 'dash-at-point)

  (add-to-list 'auto-mode-alist '("\\.ya?ml\\.\\(go\\)?tmpl\\'" . yaml-mode))
  (add-to-list 'auto-mode-alist '("\\.text\\'" . markdown-mode))
  (add-to-list 'auto-mode-alist '("/.dockerignore\\'" . gitignore-mode))
  (add-to-list 'auto-mode-alist '("\\.js\\'" . js2-mode))
  (add-to-list 'auto-mode-alist '("\\.js[hl]intrc\\'" . json-mode))
  (add-to-list 'auto-mode-alist '("\\.kube/config\\'" . yaml-mode))
  (add-to-list 'auto-mode-alist '("\\.ebextensions/.*\\.config\\'" . yaml-mode))
  (add-to-list 'auto-mode-alist '("/nginx/sites-\\(?:available\\|enabled\\)/" . nginx-mode)))

(provide 'init)
;;; init.el ends here
