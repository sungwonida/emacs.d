;;; treesit-compat.el --- Make existing hooks & keymaps work with *-ts-modes  -------------------

;;; --- Tree-sitter integration -----------------------------------------------
;; Emacs 29 ships native treesit.el support.  Emacs ≤ 28 needs the external bridge.

(if (and (fboundp 'treesit-available-p) (treesit-available-p)) ; Emacs 29+
    ;; ── Native route ────────────────────────────────────────────────────────
    (progn
      ;; 1. Auto-install/compile grammars the first time you visit a file
      (use-package treesit-auto
        :straight (:host github :repo "renzmann/treesit-auto")
        :demand t
        :custom
        (treesit-auto-install 'prompt)   ; 'always | 'prompt | nil
        ;; Limit to the grammars actually used.  With the default (all ~60
        ;; recipes) treesit-auto re-probes EVERY grammar twice on EVERY
        ;; find-file (`treesit-auto--set-major-remap' advises set-auto-mode-0),
        ;; and each missing grammar costs a ~20 ms failed dlopen: measured
        ;; 2026-11-11, 1.6-3 s per file open (local and remote alike) vs 0.1 s
        ;; with this list.  To get the install prompt for a new language, add
        ;; its symbol here (names: `treesit-auto-recipe-list').
        (treesit-auto-langs '(bash c cpp css html javascript json lua python
                              toml yaml cmake))
        :config (global-treesit-auto-mode))

      ;; 2. Tell Emacs to prefer *-ts-mode over the legacy regex modes
      (setq major-mode-remap-alist
            '((c-mode          . c-ts-mode)
              (c++-mode        . c++-ts-mode)
              (python-mode     . python-ts-mode)
              (json-mode       . json-ts-mode)
              (yaml-mode       . yaml-ts-mode)
              (js-mode         . js-ts-mode)
              (typescript-mode . typescript-ts-mode)
              (sh-mode         . bash-ts-mode)
              ;; cmake: left to treesit-auto (only when the grammar exists)
              (lua-mode        . lua-ts-mode)))

      ;; 3. Where grammars aren’t bundled with Emacs, tell treesit-auto
      (setq treesit-language-source-alist
            '((c   "https://github.com/tree-sitter/tree-sitter-c")
              (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
              (python  "https://github.com/tree-sitter/tree-sitter-python")
              (yaml    "https://github.com/ikatyang/tree-sitter-yaml")
              (bash    "https://github.com/tree-sitter/tree-sitter-bash")
              (cmake   "https://github.com/uyha/tree-sitter-cmake")
              (lua     "https://github.com/tree-sitter-grammars/tree-sitter-lua")))

      ;; 4. (Optional) richer highlighting: 0–4, higher = more faces
      (setq treesit-font-lock-level 4))

  ;; ── Legacy route for Emacs 28 and earlier ────────────────────────────────
  (use-package tree-sitter         :straight t  :hook ((prog-mode . tree-sitter-mode)
                                                       (tree-sitter-after-on . tree-sitter-hl-mode)))
  (use-package tree-sitter-langs   :straight t))


(provide 'treesit-compat)
;;; treesit-compat.el ends here
