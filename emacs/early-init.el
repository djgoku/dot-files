;; Example Elpaca early-init.el -*- lexical-binding: t; -*-

(setq package-enable-at-startup nil)
(setq read-process-output-max (* 1024 1024))

(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'elpaca-after-init-hook
          (lambda () (setq gc-cons-threshold (* 32 1024 1024))))

(dolist (pair '((menu-bar-lines . 0)
                (tool-bar-lines . 0)
                (vertical-scroll-bars)))
  (push pair default-frame-alist))

;; On macOS, `ns-win.el' turns `menu-bar-mode' back on after this file loads.
(add-hook 'before-init-hook (lambda () (menu-bar-mode -1)))

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
