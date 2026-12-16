;;; cmake-config.el --- Tree-sitter setup for CMake -*- lexical-binding: t; -*-
;;; Commentary:
;; Minimal setup to use Tree-sitter’s `cmake-ts-mode` for CMake files.
;;
;; Requirements:
;; - Emacs with Tree-sitter support (Emacs 29+; `cmake-ts-mode` is in newer builds).
;; - The CMake grammar installed (e.g., via:
;;     (add-to-list 'treesit-language-source-alist
;;                  '(cmake "https://github.com/uyha/tree-sitter-cmake"))
;;     (treesit-install-language-grammar 'cmake)
;;   )
;; - Ensure Emacs can find the built grammar (.so on Linux/WSL2, .dylib on macOS):
;;   - Default location: ~/.emacs.d/tree-sitter/
;;   - Or point to your custom dir: (add-to-list 'treesit-extra-load-path "/path/to/dir")
;;
;; Verification:
;;   M-: (treesit-available-p)               ;; => t
;;   M-: (treesit-language-available-p 'cmake) ;; => t
;;   Open CMakeLists.txt and confirm mode line shows `cmake-ts-mode`.

;;; Code:

;; 1) File associations and the cmake-mode -> cmake-ts-mode upgrade are NOT
;;    hard-wired here any more.  Forcing `cmake-ts-mode' (auto-mode-alist /
;;    major-mode-remap-alist) while the grammar is not installed makes Emacs
;;    print a huge "Cannot activate tree-sitter ... grammar for cmake is
;;    unavailable" warning, once when cmake-ts-mode.el loads and once more
;;    when the mode runs.  Instead:
;;    - the `cmake-mode' package associates CMakeLists.txt / *.cmake with
;;      `cmake-mode';
;;    - treesit-auto (see treesit-compat.el; `cmake' is in
;;      `treesit-auto-langs') remaps that to `cmake-ts-mode' when the grammar
;;      is available, and otherwise offers to install it and falls back to
;;      plain `cmake-mode'.

(add-hook 'cmake-ts-mode-hook
          (lambda ()
            (setq-local cmake-ts-mode-indent-offset 4)))

(provide 'cmake-config)
;;; cmake-config.el ends here
