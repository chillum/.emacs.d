;;; custom.el -- Emacs configuration  -*- lexical-binding: t; -*-
;;; Commentary:
;;;  M-x customize variables and faces
;;; Code:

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
 '(company-lighter-base "Comp")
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
 '(eldoc-minor-mode-string nil)
 '(eshell-hist-ignoredups t)
 '(fill-column 120)
 '(flycheck-completion-system 'ido)
 '(flyspell-mode-line-string " Spell")
 '(global-auto-revert-mode t)
 '(global-flycheck-mode t)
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
             inf-ruby js2-mode magit markdown-mode move-text nginx-mode php-mode projectile puppet-mode terraform-mode
             whitespace-cleanup-mode yaml-mode))
 '(projectile-mode t nil (projectile))
 '(projectile-mode-line '(:eval (format " [%s]" (projectile-project-name))))
 '(projectile-mode-line-prefix " Proj")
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
 '(use-short-answers t)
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

(provide 'custom)
;;; custom.el ends here
