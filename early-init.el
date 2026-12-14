(setq package-enable-at-startup nil)

;; Match ef-night before the first GUI frame is drawn.
(when initial-window-system
  (setf
   (alist-get 'background-color initial-frame-alist) "#000e17"
   (alist-get 'foreground-color initial-frame-alist) "#afbcbf"
   (alist-get 'cursor-color initial-frame-alist) "#00ccff"))

;; See https://emacs-lsp.github.io/lsp-mode/page/performance/#use-plists-for-deserialization
(setenv "LSP_USE_PLISTS" "true")
