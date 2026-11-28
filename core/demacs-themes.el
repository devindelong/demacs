;;; demacs-themes.el --- Theme configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains theme configurations.
;;
;;
;;; Packages:
;;
;; - doom-themes
;;
;;; Code:


(use-package doom-themes
  :config
  ;; Global settings (defaults)
  (setq doom-themes-enable-bold t    ; if nil, bold is universally disabled
        doom-themes-enable-italic t) ; if nil, italics is universally disabled

  ;; Treemacs icon theme, applied by `doom-themes-treemacs-config' below. Both choices use
  ;; nerd-icons: "doom-colors" is colorful, "doom-atom" is minimal.
  (setq doom-themes-treemacs-theme "doom-colors")

  (doom-themes-visual-bell-config)
  (doom-themes-treemacs-config)
  (doom-themes-org-config)

:hook
(emacs-startup . (lambda () (load-theme 'doom-sourcerer t))))

(provide 'demacs-themes)

;;; demacs-themes.el ends here.
