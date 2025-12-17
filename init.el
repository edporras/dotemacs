;; -*- emacs-lisp -*- -*- lexical-binding: t; -*-

;;; utf-8 all the time
(setq locale-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)
(prefer-coding-system 'utf-8)
(setq slime-net-coding-system 'utf-8-unix)

;;; local lisp packages for this configuration live here
(add-to-list 'load-path (concat user-emacs-directory "lisp"))

;;; Like /etc/rc.d, all startup filenames begin with a number and get
;;; loaded in numerical order.
(mapc #'load-file (directory-files (concat user-emacs-directory "modules") t "[0-9]*.el$"))

;;; PER-USER CUSTOMIZATIONS

;; Here's a hook to load "~/.emacs.d/lisp/<username>-local.el" if such
;; a file exists on the load path.  Place personal extensions to this
;; configuration in that file to avoid merge hassles later.
(let ((per-user-file (concat (user-login-name) "-local.el")))
  (when (locate-library per-user-file) (load per-user-file)))

(put 'narrow-to-region 'disabled nil)

;; I'll be sending files from the command line
(server-start)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(magit-process-apply-ansi-colors t nil nil "Customized with use-package magit")
 '(package-selected-packages
   '(ace-jump-mode ag aggressive-indent all-the-icons avy bundler cider
                   cider-eval-sexp-fu clean-aindent-mode coffee-mode
                   company-go company-inf-ruby csv-mode diminish
                   discover dockerfile-mode doom-modeline doom-themes
                   elisp-slime-nav elixir-mode enh-ruby-mode es-mode
                   exec-path-from-shell expand-region exunit eyebrowse
                   find-file-in-project flycheck-clj-kondo
                   flymake-coffee flymake-ruby fringe-helper geiser
                   general ggtags haml-mode haskell-mode heex-ts-mode
                   highlight ido-completing-read+ ido-grid-mode
                   inf-elixir jq-mode js2-refactor json-mode
                   load-env-vars magit markdown-mode motion-mode
                   nix-mode paredit paren-face pkg-info poly-ansible
                   powerline pretty-symbols processing-mode projectile
                   rainbow-mode rbenv restclient robe rspec-mode
                   rubocop selectrum skewer-mode slime-company
                   smartparens smartscan smex sr-speedbar tuareg typo
                   undo-fu undo-tree uuid vertico visual-regexp
                   web-mode)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
