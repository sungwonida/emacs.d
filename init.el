;; Customization
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file)

;;; --- native-comp on macOS 26+ --------------------------------------------
;; The libgccjit bundled with this Emacs build derives the deployment target
;; from the Darwin kernel version (27.x -> "18.0"), a macOS version that never
;; existed, and Apple clang then aborts every native compilation with
;;   clang: error: invalid version number in '-mmacosx-version-min=18.0'
;; (so no .eln is ever produced and each library is retried and warned about
;; in every session).  Give ONLY the native-compiler subprocesses an explicit
;; target; 11.0 is this build's own minimum (Emacs-arm64-11).  Scoped via
;; advice rather than a global setenv so that M-x compile / terminals started
;; from Emacs do not inherit it.  Remove once the Emacs build is updated.
(when (eq system-type 'darwin)
  (defun my/native-comp-with-deployment-target (orig &rest args)
    (let ((process-environment
           (if (getenv "MACOSX_DEPLOYMENT_TARGET")
               process-environment
             (cons "MACOSX_DEPLOYMENT_TARGET=11.0" process-environment))))
      (apply orig args)))
  (with-eval-after-load 'comp-run        ; async (deferred/JIT) compilation
    (advice-add 'comp--run-async-workers
                :around #'my/native-comp-with-deployment-target))
  (with-eval-after-load 'comp            ; synchronous `native-compile'
    (advice-add 'comp--final
                :around #'my/native-comp-with-deployment-target)))
;; ---------------------------------------------------------------------------

;;; --- Local packages ---------------------------------------------------------
(defconst local-packages-dir
  (expand-file-name "local/packages" user-emacs-directory))

;; Add DIR itself if it has loose .el files, and every subdir that has .el files.
(defun my/add-el-dirs-to-load-path (dir)
  "Recursively add to `load-path` any subdir of DIR that contains .el files."
  (when (file-directory-p dir)
    (when (directory-files dir nil "\\.el\\'")
      (add-to-list 'load-path dir))
    (dolist (entry (directory-files dir t "\\`[^.]")) ; skip . and ..
      (when (file-directory-p entry)
        (my/add-el-dirs-to-load-path entry)))))

;; Do it once at startup
(my/add-el-dirs-to-load-path local-packages-dir)
;; ---------------------------------------------------------------------------

(let ((macro-file (expand-file-name "local/macros/macros.el" user-emacs-directory)))
  (when (file-exists-p macro-file)
    (load-file macro-file)
    ;; Check if the function exists (not variable)
    (when (fboundp 'copy-scenario-from-data-center)
      ;; Get the function definition to use as macro
      (let ((macro-def (symbol-function 'copy-scenario-from-data-center)))
        ;; Add your macro to the head of the macro ring
        (push macro-def kmacro-ring)
        ;; Trim the macro ring to its max size
        (when (> (length kmacro-ring) kmacro-ring-max)
          (setq kmacro-ring (butlast kmacro-ring (- (length kmacro-ring) kmacro-ring-max))))
        ;; Set the last-kbd-macro to your newly added macro
        (setq last-kbd-macro macro-def)))))

;; Install straight.el
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
	    (url-retrieve-synchronously
	     "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
	     'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Install use-package
(straight-use-package 'bind-key)  ; Required for use-package
(straight-use-package 'use-package)
(setq use-package-always-ensure t)

;; Configure straight.el (without use-package)
(setq straight-use-package-by-default t)  ; Replace the use-package call

;; Prefer reusing the selected window for anything that uses display-buffer.
(setq display-buffer-base-action
      '((display-buffer-reuse-window
         display-buffer-same-window)))

;; helm
(use-package helm
  :config
  (helm-mode)
  :bind
  ("M-x" . helm-M-x)
  ("C-x C-f" . helm-find-files)
  ("C-x C-l" . helm-locate)
  ("C-x C-b" . helm-mini)
  ("C-x r b" . helm-filtered-bookmarks)
  ("C-c C-r" . helm-recentf)
  ("M-y" . helm-show-kill-ring)
  ("M-s o" . helm-occur)
  ("M-g M-o M-k" . helm-google-suggest)
  :custom
  (helm-autoresize-mode t)
  (helm-move-to-line-cycle-in-source t)
  (helm-ff-search-library-in-sexp t)
  (helm-scroll-amount 8)
  (helm-ff-file-name-history-use-recentf t)
  (helm-show-completion-display-function #'helm-show-completion-default-display-function)
  (helm-buffer-max-length 60)
  ;; Otherwise helm-mini does one uncached TRAMP round trip per remote file
  ;; buffer on every keystroke (modified-on-disk check).
  (helm-buffer-skip-remote-checking t))

;; Make the helm child frame be located in the center
(defun my-helm-display-frame-center (buffer &optional resume)
  "Display `helm-buffer' in a separate frame centered in the parent frame."
  (if (not (display-graphic-p))
      ;; Fallback to default when frames are not usable.
      (helm-default-display-buffer buffer)
    (setq helm--buffer-in-new-frame-p t)
    (let* ((parent (selected-frame))
           (frame-pos (frame-position parent))
           (parent-left (car frame-pos))
           (parent-top (cdr frame-pos))
           ;; Calculate width and height for the new frame.
           (width (* (/ (frame-width parent) 3) 2))
           (height (/ (frame-height parent) 3))
           tab-bar-mode
           ;; Define default-frame-alist for the new Helm frame.
           (default-frame-alist
            `((parent . ,parent)
              (width . ,width)
              (height . ,height)
              (undecorated . ,helm-use-undecorated-frame-option)
              (left-fringe . 0)
              (right-fringe . 0)
              (tool-bar-lines . 0)
              (line-spacing . 0)
              (desktop-dont-save . t)
              (no-special-glyphs . t)
              (inhibit-double-buffering . t)
              ;; Center the new frame relative to the parent.
              (left . ,(+ parent-left (/ (* (frame-char-width parent)
                                            (- (frame-width parent) width)) 2)))
              (top . ,(+ parent-top (/ (* (frame-char-height parent)
                                          (- (frame-height parent) height)) 1)))
              ;; Frame title and other properties.
              (title . "Helm")
              (vertical-scroll-bars . nil)
              (menu-bar-lines . 0)
              (fullscreen . nil)
              ;; Ensure visibility.
              (visible . t))))
      ;; ;; Set internal border color to match the default face foreground.
      ;; (set-face-background 'internal-border
      ;;                      (face-foreground 'default nil 'default))
      ;; Display the Helm buffer in a popup frame.
      ;; Use `helm-display-buffer-popup-frame` correctly.
      (helm-display-buffer-popup-frame buffer default-frame-alist))))

(defun my-helm-display-bottom (buffer &optional _resume)
  "Display Helm BUFFER at the bottom of the frame."
  (let ((display-buffer-alist
         '(("\\`\\*helm.*?\\*\\'"
            (display-buffer-in-side-window)
            (inhibit-same-window . t)
            (window-height . 0.4)
            (side . bottom)))))
    (display-buffer buffer)))

;; Set the custom function as the display function for Helm buffers.
;; For WSL, avoid applying the custom function because it frequently creaks.
(cond ((and (eq system-type 'gnu/linux)
            (getenv "WSLENV"))
       (setq helm-display-function #'my-helm-display-bottom))
      (t
       (setq helm-display-function #'my-helm-display-frame-center)))

;; helm-git-grep
(use-package helm-git-grep
  :bind ("C-c g g" . helm-git-grep-at-point))

;; helm-ag
(defvar my/search-ignores '("svnet_output" "*.min.js" "compile_commands.json"))

(defun my/helm-ag-options-for (backend)
  (pcase backend
    ('ag (mapconcat (lambda (p)
                      (format "--ignore=%s" (shell-quote-argument p)))
                    my/search-ignores " "))
    ('rg (mapconcat (lambda (p)
                      (format "-g %s" (shell-quote-argument (concat "!" p))))
                    my/search-ignores " "))))

(use-package helm-ag
  :custom
  (helm-ag-insert-at-point 'symbol)
  (helm-ag-use-grep-ignore-list nil)
  (helm-ag-command-option (my/helm-ag-options-for 'ag)))

;; helm-descbinds
(use-package helm-descbinds
  :config (helm-descbinds-mode))

;; diminish
(use-package diminish)

;; theme
(use-package doom-themes
  :ensure t
  :config
  ;; Global settings (defaults)
  (setq doom-themes-enable-bold t    ; if nil, bold is universally disabled
        doom-themes-enable-italic t) ; if nil, italics is universally disabled
  (load-theme 'doom-one t)

  ;; Enable flashing mode-line on errors
  (doom-themes-visual-bell-config)
  ;; Enable custom neotree theme (all-the-icons must be installed!)
  (doom-themes-neotree-config)
  ;; or for treemacs users
  (setq doom-themes-treemacs-theme "doom-atom") ; use "doom-colors" for less minimal icon theme
  (doom-themes-treemacs-config)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))

;; face
(setq default-frame-alist
      '((width . 180)
        (height . 50)
        (font . "D2Coding")))

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(setq scroll-step 1)

(set-language-environment "Korean")
(prefer-coding-system 'utf-8)

;;; --- macOS 한글 IME 단축키 호환 ----------------------------------------------
;; 시스템 한글(2벌식) 입력 중에도 수식키(C-/M-/s-)와 프리픽스 시퀀스(C-x o,
;; M-s h r, C-c v l ...)가 동작하도록 하는 모듈.  key-translation-map 자모
;; 역번역 + sis(macism) 입력소스 자동전환.  메커니즘/한계/확장법은 모듈
;; Commentary 참고: local/packages/macos/korean-ime-keys.el
(use-package korean-ime-keys
  :if (eq system-type 'darwin)
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)
;; ---------------------------------------------------------------------------

;; Finder 에서 복사한 한글 파일명이 dired 의 `w' 로 복사한 문자열과 일치하지
;; 않는 문제.  Finder 는 디스크에 저장된 형태 그대로(NFD 인 파일은 NFD) 주는데
;; Emacs 는 file-name-coding-system = utf-8-hfs 때문에 파일명을 언제나 NFC 로
;; 디코드하고, NS 클립보드에는 정규화가 없다.  경계에서 접어 준다.
;; 기본값은 클립보드 유입만 ON — 탭 완성 보정과 경로 진입점은 OFF 다.
;; 진단은 C-c n ?, 원문 붙여넣기는 C-c n y, 명시적 정규화는 C-c n n.
;; 근거·한계(원격 FS, 비결정성, IME 도달성)는 모듈 Commentary 참고:
;; local/packages/macos/korean-nfc.el
(use-package korean-nfc
  :if (eq system-type 'darwin)
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)
;; ---------------------------------------------------------------------------

(use-package nerd-icons
  :ensure t)

(use-package all-the-icons
  :if (display-graphic-p))

;; anzu
(use-package anzu
  :config
  (global-anzu-mode +1)
  (setq anzu-search-threshold nil))

;; ediff
(use-package ediff
  :custom (ediff-split-window-function 'split-window-horizontally))

;;; --- treesit --------------------------------------------------------------
(use-package treesit-compat
  :straight nil
  :load-path (lambda () (list local-packages-dir)))
;; ---------------------------------------------------------------------------

;; octave
;;  Need a language server
(use-package octave
  :config
  (add-to-list 'auto-mode-alist '("\\.m\\'" . octave-mode))
  (defun my-octave-mode-hook ()
    (define-key octave-mode-map (kbd "M-s M-l") 'octave-send-line)
    (define-key octave-mode-map (kbd "M-s M-b") 'octave-send-block)
    (define-key octave-mode-map (kbd "M-s M-f") 'octave-send-defun)
    (define-key octave-mode-map (kbd "M-s M-a") 'octave-send-buffer)
    (define-key octave-mode-map (kbd "M-s M-r") 'octave-send-region))
  :hook
  (octave-mode . my-octave-mode-hook))

;;; --- TRAMP remote-file performance guards --------------------------------
;; Predicate used by hooks/filters below.
(defun my/file-is-remote-p () (file-remote-p default-directory))

;; lsp-mode: skip starting LSP on remote buffers (referenced from lsp-mode :hook).
;; Safe here because the major-mode-hook runs once per buffer; we just elect
;; not to call lsp-deferred — no mode toggling, no hook recursion.
(defun my/lsp-deferred-unless-remote ()
  (unless (my/file-is-remote-p) (lsp-deferred)))

;; magit-auto-revert: filter used in magit :config below — skips remote-tracked buffers.
(defun my/magit-auto-revert-filter-no-remote (buffer)
  (and (magit-auto-revert-repository-buffer-p buffer)
       (not (with-current-buffer buffer
              (file-remote-p default-directory)))))

;; Disable backups/lockfiles/auto-saves AND the heavy minor modes on remote files.
;; Done from find-file-hook (one fire per visit) — NOT from each mode's *-mode-hook,
;; because `define-minor-mode` runs the mode-hook on every toggle, so calling
;; (flycheck-mode -1) from flycheck-mode-hook would re-fire the hook and recurse
;; until max-lisp-eval-depth is exceeded.
(setq remote-file-name-inhibit-locks t)   ; Emacs 28+
(defun my/disable-heavy-modes-on-remote ()
  (when (and buffer-file-name (file-remote-p buffer-file-name))
    ;; backups / lockfiles / autosave — each saves one extra TRAMP roundtrip per save.
    (setq-local make-backup-files nil)
    (setq-local create-lockfiles nil)
    (setq-local auto-save-default nil)
    (auto-save-mode -1)
    ;; Disable heavy IDE modes if they were turned on by their globalized counterparts.
    (when (bound-and-true-p flycheck-mode) (flycheck-mode -1))
    (when (bound-and-true-p company-mode)  (company-mode -1))))
(add-hook 'find-file-hook #'my/disable-heavy-modes-on-remote)

;; conda.el: `conda-env-autoactivate-mode' advises `switch-to-buffer', and on
;; every switch into a file buffer it walks from the file's directory up to /
;; looking for environment.yml/.yaml (`conda--find-env-yaml' via f.el, which
;; bypasses TRAMP's cache with file-truename).  Measured 2026-11-11 on
;; /ssh:macmini_:~/develop/llm_wiki/bot.py: 25 remote round trips PER BUFFER
;; SWITCH (and again on find-file).  A remote project's conda env cannot be
;; activated into the local Emacs anyway, so skip remote buffers entirely.
(defun my/conda-skip-remote (orig &rest args)
  (unless (file-remote-p (or buffer-file-name default-directory))
    (apply orig args)))
(with-eval-after-load 'conda
  (advice-add 'conda-env-activate-for-buffer :around #'my/conda-skip-remote))

;; projectile: `projectile-track-known-projects-find-file-hook' also sits on
;; `dired-before-readin-hook' with no remote guard.  In a remote directory
;; that is not a project it probes every root marker at every ancestor:
;; measured 475 round trips / 7 s for the first dired of ~/develop on
;; macmini_ (35 / 0.6 s without).  Cost: remote projects are no longer
;; auto-added to the known list from dired (M-x projectile-add-known-project).
(defun my/projectile-skip-remote (orig &rest args)
  (unless (file-remote-p default-directory) (apply orig args)))
(with-eval-after-load 'projectile
  (advice-add 'projectile-track-known-projects-find-file-hook
              :around #'my/projectile-skip-remote))

;; helm-find-files: remote hosts without inotifywait/gio (macOS) cannot be
;; watched; helm then errors on the first listing of each remote directory
;; and afterwards serves a cache nothing ever invalidates.  Methods listed
;; here are neither watched nor cached by helm.
(with-eval-after-load 'helm-files
  (setq helm-ff-inotify-unsupported-methods
        '("adb" "ssh" "sshx" "scp" "scpx" "rsync" "sudo")))
;; -------------------------------------------------------------------------

;;; --- Remote LSP (M-x lsp in a TRAMP buffer) -------------------------------
;; By default TRAMP runs a remote async process inside an extra interactive
;; shell on a pty.  For a language server that is fatal: the multi-kB JSON
;; "initialize" request gets mangled on the way (clangd logs "JSON parse
;; error"), the server never answers and the workspace hangs forever in
;; "starting" even though lsp-mode already printed "Connected to ...".
;; (Measured 2026-11-12 against macmini with pyright and clangd.)
;; TRAMP's "direct async process" runs `ssh host cmd' directly instead and
;; works.  It is enabled ONLY while lsp-mode starts a server rather than via
;; the connection-local `tramp-direct-async-process', because direct async
;; rejects any command longer than the remote PIPE_BUF (512 bytes on macOS,
;; ~370 already used by TRAMP's env prefix) -- too tight for M-x compile etc.
(defvar my/tramp-force-direct-async nil
  "Non-nil while lsp-mode is starting a (possibly remote) language server.")
;; Forced only for single-hop paths (direct async knows just the last hop) and
;; only for methods rewritten below, whose value is then exactly t.
(defun my/tramp-direct-async-process-p (orig &rest args)
  (or (apply orig args)
      (and my/tramp-force-direct-async
           (let ((v (tramp-dissect-file-name default-directory)))
             (and (eq (tramp-get-method-parameter v 'tramp-direct-async) t)
                  (or (not (tramp-multi-hop-p v))
                      (null (cdr (tramp-compute-multi-hops v))))
                  t)))))
;; Additionally the ssh-family direct-async form is "ssh -t -t host cmd": a
;; remote pty, on which the server's stderr is merged into stdout.  clangd's
;; "I[12:00:00] ..." log lines then land inside the LSP stream ("Invalid
;; Content-Length value: 92I"), responses get lost and requests time out
;; after 30 s.  Method value t instead of ("-t" "-t") = no pty: clean pipes,
;; stderr goes to the *...::stderr* buffer.  Container methods (docker,
;; podman, ...: ("/bin/sh" "-c")) are left alone.
(defun my/tramp-methods-without-async-pty ()
  (mapcar (lambda (m)
            (if (equal (cadr (assq 'tramp-direct-async (cdr m))) '("-t" "-t"))
                (cons (car m)
                      (mapcar (lambda (p)
                                (if (eq (car-safe p) 'tramp-direct-async)
                                    '(tramp-direct-async t)
                                  p))
                              (cdr m)))
              m))
          tramp-methods))
(defvar tramp-remote-process-environment)
(defvar tramp-histfile-override)
;; ARGS = (session client project-root).  Nothing is bound for local starts.
(defun my/lsp-start-with-direct-async (orig &rest args)
  (let ((root (nth 2 args)))
    (if (not (and (boundp 'tramp-methods) (stringp root) (file-remote-p root)))
        (apply orig args)
      ;; Make sure the main TRAMP connection is already open, so that the
      ;; trimmed environment below can never be used to set up that shell.
      (ignore-errors (file-exists-p root))
      (let ((my/tramp-force-direct-async t)
            (tramp-methods (my/tramp-methods-without-async-pty))
            ;; "cd ROOT && ( env ... PATH=... cmd )" must fit in the remote
            ;; PIPE_BUF (512 bytes on macOS).  A server on plain pipes needs
            ;; none of TRAMP's interactive-shell env or HISTFILE; dropping
            ;; them frees ~130 bytes for deeper project roots.
            (tramp-remote-process-environment nil)
            (tramp-histfile-override nil))
        (apply orig args)))))
(with-eval-after-load 'tramp
  (advice-add 'tramp-direct-async-process-p
              :around #'my/tramp-direct-async-process-p))
(with-eval-after-load 'lsp-mode
  (advice-add 'lsp--start-connection
              :around #'my/lsp-start-with-direct-async))
;; ---------------------------------------------------------------------------

;; lsp-headerline breadcrumb must stay OFF in remote buffers.  On every idle
;; tick (`lsp--on-idle', lsp-idle-delay 0.2 s) it rebuilds the path from the
;; file's directory up to the project root with `lsp-f-same?' / `lsp-f-parent',
;; i.e. several TRAMP round trips per directory level per LSP buffer.  With a
;; file three levels deep on macmini this kept Emacs spinning at 120 % CPU and
;; unresponsive (2026-11-12; had to be interrupted with SIGUSR2).
(defun my/lsp-no-breadcrumb-on-remote ()
  (when (and (file-remote-p default-directory)
             (bound-and-true-p lsp-headerline-breadcrumb-mode))
    (lsp-headerline-breadcrumb-mode -1)))
(add-hook 'lsp-configure-hook #'my/lsp-no-breadcrumb-on-remote 90) ; after lsp's own entry
(with-eval-after-load 'lsp-headerline
  (advice-add 'lsp-headerline-check-breadcrumb :around
              (lambda (orig &rest args)
                (unless (file-remote-p default-directory) (apply orig args)))
              '((name . my/no-remote-breadcrumb))))

;;; --- lsp core -------------------------------------------------------------
(use-package lsp-mode
  :ensure t
  :commands (lsp lsp-deferred)
  :hook ((c++-ts-mode    . my/lsp-deferred-unless-remote)
         (c-ts-mode      . my/lsp-deferred-unless-remote)
         (python-ts-mode . my/lsp-deferred-unless-remote)
         (c++-mode       . my/lsp-deferred-unless-remote)
         (c-mode         . my/lsp-deferred-unless-remote)
         (python-mode    . my/lsp-deferred-unless-remote))
  :init
  (setq lsp-auto-guess-root t)
  :config
  ;; generic, cross-language defaults
  (setq lsp-prefer-capf                  t
        lsp-headerline-breadcrumb-enable t
        lsp-enable-file-watchers         nil
        lsp-enable-symbol-highlighting   nil
        lsp-log-io                       nil  ; Disable heavy IO logging
        lsp-response-timeout             30
        gc-cons-threshold                (* 100 1024 1024)  ; 100MB GC threshold
        read-process-output-max          (   * 3 1024 1024)  ; 3MB output buffer)
        lsp-enable-indentation           nil
        lsp-enable-on-type-formatting    nil))
;; ---------------------------------------------------------------------------

;;; --- language layers ------------------------------------------------------
(use-package cpp-config-lsp-clangd
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

(use-package python-config-lsp-pyright
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

(use-package yaml-config
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

(use-package cmake-config
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

(use-package json-config
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

(use-package lua-config
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)
;; ---------------------------------------------------------------------------

;; lsp-ui
(use-package lsp-ui
  :ensure t
  :commands lsp-ui-mode
  :config
  (defun my-lsp-ui-mode-hook ()
    (define-key lsp-ui-mode-map [remap xref-find-definitions] #'lsp-ui-peek-find-definitions)
    (define-key lsp-ui-mode-map [remap xref-find-references] #'lsp-ui-peek-find-references))
  (my-lsp-ui-mode-hook)
  :custom
  (setq lsp-ui-doc-enable t
        lsp-ui-doc-use-childframe nil  ; Disable heavy rendering
        lsp-ui-doc-position 'at-point
        lsp-ui-doc-include-signature t
        lsp-ui-sideline-enable t
        lsp-ui-sideline-show-hover t
        lsp-ui-sideline-show-code-actions t
        lsp-ui-sideline-show-diagnostics nil))  ; Disable constant analysis

;; company
(use-package company
  :ensure t
  :hook
  (after-init . global-company-mode)
  (prog-mode . (lambda ()
                 (company-mode t)
                 (define-key company-mode-map [backtab] 'company-complete)
                 (define-key company-active-map [tab] 'company-complete-selection)))
  :config
  (setq company-idle-delay 0
        company-minimum-prefix-length 1
        company-selection-wrap-around t
        company-show-quick-access t
        company-tooltip-align-annotations t
        company-backends '(company-capf)))

;; flycheck
(use-package flycheck
  :ensure t
  :hook (after-init . global-flycheck-mode))

(use-package company-lsp
  :commands company-lsp)

(use-package helm-lsp
  :commands helm-lsp-workspace-symbol)

;; NOTE: which-key is intentionally not enabled: helm-descbinds-mode
;; (enabled above) replaces the C-h-after-prefix flow and hard-blocks
;; `which-key-mode' (see `helm-descbinds-disable-which-key').

;; company-box
(use-package company-box
  :hook (company-mode . company-box-mode))

(use-package treemacs
  :ensure t
  :defer t
  :config
  (setq treemacs-is-never-other-window t))

(use-package lsp-treemacs
  :ensure t
  :after (lsp-mode treemacs)
  :commands lsp-treemacs-errors-list
  :config
  (setq lsp-treemacs-sync-mode 1)
  (global-set-key (kbd "M-9") 'treemacs)
  (global-set-key (kbd "C-x t t") 'treemacs)
  (global-set-key (kbd "C-x t b") 'treemacs-bookmark)
  (global-set-key (kbd "C-x t C-t") 'treemacs-find-file)
  (global-set-key (kbd "C-x t 1") 'treemacs-delete-other-windows)
  (global-set-key (kbd "C-c l e") 'lsp-treemacs-errors-list)
  (global-set-key (kbd "C-c l s") 'lsp-treemacs-symbols)
  (global-set-key (kbd "C-c l c") 'lsp-treemacs-call-hierarchy)
  (global-set-key (kbd "C-c l r") 'lsp-treemacs-references))

;; magit
(use-package magit
  :diminish
  magit-auto-revert-mode
  :config
  (setq magit-refresh-verbose t)
  (setq magit-refresh-status-buffer nil)
  (setq auto-revert-buffer-list-filter
        #'my/magit-auto-revert-filter-no-remote)
  :bind
  ("C-c v s" . magit-status)
  ("C-c v y" . magit-show-refs-popup)
  ("C-c v l" . magit-log-head))

(defun my-magit-log-with-git-dir (gitdir)
  "Show Magit log using GITDIR as --git-dir for this invocation."
  (interactive "DGit dir (the directory that contains HEAD, objects/, refs/, ...): ")
  (let ((magit-git-global-arguments
         (cons (concat "--git-dir=" (expand-file-name gitdir))
               magit-git-global-arguments)))
    (call-interactively #'magit-log-all)))

;; exec-path-from-shell
(use-package exec-path-from-shell
  :config
  (when (or (not (eq system-type 'windows-nt))
	    (memq window-system '(mac ns)))
    (setq exec-path-from-shell-check-startup-files nil)
    (setq exec-path-from-shell-variables '("PATH"))
    (exec-path-from-shell-initialize)))

;; Auto-save, File Lock and Backup
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;; yes-or-no
(defalias 'yes-or-no-p 'y-or-n-p)

;; Mark the region in Windows
(cond
 ((string-equal system-type "windows-nt")
  (global-set-key [C-kanji] 'set-mark-command)))

;; Suppress the startup page
(setq inhibit-startup-message t)

;; Google Translate
(use-package google-translate
  :config
  (defun my-google-translate-query-translate-ko-to-en ()
    (interactive)
    (let ((google-translate-default-source-language "ko")
          (google-translate-default-target-language "en"))
      (google-translate-query-translate)))
  :custom
  (google-translate-default-source-language "en")
  (google-translate-default-target-language "ko")
  :bind
  ("C-M-g" . google-translate-at-point)
  ("M-g t" . google-translate-query-translate)
  ("M-g k t" . my-google-translate-query-translate-ko-to-en))

;; Quick Insert-Date
(defun insert-date ()
  "Insert date at point."
  (interactive)
  (insert (format-time-string "%Y-%m-%d %a %p %l:%M")))

;; Easier transition between the windows
;;	 M-up, M-down, M-left, and M-right keys.
(windmove-default-keybindings 'meta)

;; spawning the windows
(fset 'spawn-window-right
      (lambda (&optional arg) "Keyboard macro." (interactive "p") (kmacro-exec-ring-item (quote ([24 49 24 51 M-left] 0 "%d")) arg)))
(fset 'spawn-window-left
      (lambda (&optional arg) "Keyboard macro." (interactive "p") (kmacro-exec-ring-item (quote ([24 49 24 51 M-right] 0 "%d")) arg)))
(fset 'spawn-window-down
      (lambda (&optional arg) "Keyboard macro." (interactive "p") (kmacro-exec-ring-item (quote ([24 49 24 50 M-down] 0 "%d")) arg)))
(fset 'spawn-window-up
      (lambda (&optional arg) "Keyboard macro." (interactive "p") (kmacro-exec-ring-item (quote ([24 49 24 50 M-up] 0 "%d")) arg)))
(bind-key* "C-<right>" 'spawn-window-left)
(bind-key* "C-<left>" 'spawn-window-right)
(bind-key* "C-<down>" 'spawn-window-down)
(bind-key* "C-<up>" 'spawn-window-up)

;; dired-mode

;; 한글 파일명 정렬 정상화.  BSD ls 는 이름을 strcoll 로 비교하는데 이 환경은
;; LC_COLLATE=C.UTF-8 이라 바이트 순서로 정렬된다.  그런데 macOS 디스크에는
;; NFD 이름(U+1100.. = E1 84 ..)과 NFC 이름(U+AC00.. = EA B0 ..)이 섞여 있어서
;; 같은 한글인데도 서로 다른 구간으로 흩어진다.  화면의 이름은 전부 NFC 로
;; 보이므로 원인을 짐작할 방법이 없다.  실측:
;;
;;   C.UTF-8      가나다 / 힣말 / 보고서 / 사과     ← 현재 상태, 깨짐
;;   en_US.UTF-8  가나다 / 사과 / 힣말 / 보고서     ← 이것도 깨짐
;;   ko_KR.UTF-8  가나다 / 보고서 / 사과 / 힣말     ← 정상
;;   ls-lisp      가나다 / 보고서 / 사과 / 힣말     ← 정상
;;
;; ls-lisp 는 Emacs 가 이미 NFC 로 디코드한 문자열을 직접 정렬하므로 로케일과
;; 무관하게 옳다.  아래 mydired-sort advice 와도 충돌하지 않는다 —
;; sort-regexp-fields 가 안정 정렬이라 "디렉터리 먼저" 그룹핑은 그대로 유지되고
;; 그룹 안의 이름 순서만 고쳐진다(실측).  -h/-t/-S 스위치와 `#' 토글도 동작한다.
;; 대가: 확장속성 `@' 표시가 사라지고 날짜 형식이 "09-17 15:35" 로 바뀐다.
;; 원격(TRAMP)은 자체 insert-directory 핸들러를 쓰므로 영향 없다.
(when (eq system-type 'darwin)
  (require 'ls-lisp)
  (setq ls-lisp-use-insert-directory-program nil
        ls-lisp-dirs-first t
        ls-lisp-use-string-collate t))

(defun mydired-sort ()
  "Sort dired listings with directories first."
  (save-excursion
    (let (buffer-read-only)
      (forward-line 2) ;; beyond dir. header
      (sort-regexp-fields t "^.*$" "[ ]*." (point) (point-max)))
    (set-buffer-modified-p nil)))

(defadvice dired-readin
  (after dired-after-updating-hook first () activate)
  "Sort dired listings with directories first before adding marks."
  (mydired-sort))

(add-hook 'dired-mode-hook
          (lambda ()
            (unless (file-remote-p default-directory)
              (load "dired-x")
              ;; Set dired-x buffer-local variables here.  For example:
              (setq dired-omit-files-p t)
              (setq dired-omit-files "^\\.?#\\|^\\.$\\|^\\.\\.$\\|^\\..+$")
              (setq dired-omit-extensions '("~")))))

(defun my-dired-toggle-human-readable ()
  "Toggle human-readable file sizes in current Dired buffer."
  (interactive)
  (setq-local dired-actual-switches
              (if (string-match "h" dired-actual-switches)
                  (replace-regexp-in-string "h" "" dired-actual-switches)
                (concat dired-actual-switches "h")))
  (dired-sort-other dired-actual-switches))

(defun my-dired-mode-hook ()
  (define-key dired-mode-map [backspace] 'dired-up-directory)
  (define-key dired-mode-map "#" 'my-dired-toggle-human-readable))
(add-hook 'dired-mode-hook 'my-dired-mode-hook)

;; Development generic
(add-hook 'prog-mode-hook '(lambda () (setq tab-width 4)))
(add-hook 'before-save-hook 'prog-delete-trailing-whitespace)

(defun prog-delete-trailing-whitespace ()
  (interactive)
  (when (derived-mode-p 'prog-mode 'emacs-lisp-mode)
    (delete-trailing-whitespace)))
(add-hook 'before-save-hook 'prog-delete-trailing-whitespace)

;; Projectile
(use-package projectile
  :ensure t
  :init
  (projectile-mode +1)
  (setq projectile-switch-project-action #'projectile-vc)

  :bind (:map projectile-mode-map
              ("s-p"        . projectile-command-map)
              ("C-c p"      . projectile-command-map)
              ("C-c p s s " . helm-ag)
              ("C-c p s r " . helm-ag-project-root))

  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*projectile-files-errors\\*\\'"
                 (display-buffer-no-window)
                 (allow-no-window . t)))

  (defun my/projectile-reset-root-cache ()
    "Wipe projectile's in-memory project-root cache.
Use when projectile incorrectly reports a directory as \"not a project\"
after a .git (or other root marker) was created mid-session."
    (interactive)
    (clrhash projectile-project-root-cache)
    (message "projectile-project-root-cache cleared")))

;; CMake
(setq cmake-tab-width 4)

;; Lisp
(define-key lisp-mode-shared-map (kbd "M-m") 'helm-semantic-or-imenu)

;; smartparens
(use-package smartparens
  :config
  (smartparens-global-mode t)
  :diminish
  (smartparens-mode "()"))

;; Recent files
;; (require 'recentf)
;; (setq recentf-auto-cleanup 'never)
(recentf-mode 1)
(setq recentf-keep
	  '(lambda (file)
		 (cond
          ((file-remote-p file nil t)
           (file-readable-p file))
          ((file-readable-p file)))))

;; redo
(use-package redo+
  :bind ("C-." . redo))

;; smart-compile
(use-package smart-compile)

;; tdd
;;		Turn on/off the mode manually because it runs recompile automatically
;;		after saving any buffer no matters it's prog-mode or not.
;; (use-package tdd
;;   :straight nil
;;   :load-path local-packages-path
;;   :init (defun selective-tdd-after-save ()
;; 		  (when (derived-mode-p 'c-mode 'c++-mode 'cmake-mode) (tdd-after-save)))
;;   :config (custom-set-variables '(tdd-test-function (smart-compile)))
;;   :hook (after-save . selective-tdd-after-save)
;;   :bind ([f12] . tdd-mode))

;; Pandoc
(if (or (eq system-type 'gnu/linux) (eq system-type 'darwin))
    (setq markdown-command "pandoc"))

;; Publishing the live buffer
;;		http://stackoverflow.com/questions/36183071/how-can-i-real-time-preview-markdown-in-emacs]]
;;		1) M-x httpd-start
;;		2) M-x impatient-mode
;;		3) localhost:8080/imp
(use-package simple-httpd)
(use-package impatient-mode)
;;		4) M-x imp-set-user-filter
(defun markdown-filter (buffer)
  "Render Markdown BUFFER to HTML for impatient-mode."
  (princ
   (with-temp-buffer
     (let ((tmp (generate-new-buffer-name "*markdown-html*")))
       (with-current-buffer buffer
         (markdown tmp)) ; Convert to HTML using markdown-mode
       (set-buffer tmp)
       (format "<!DOCTYPE html>
<html>
<head>
<title>Markdown Preview</title>
<link rel=\"stylesheet\" href=\"https://cdnjs.cloudflare.com/ajax/libs/github-markdown-css/3.0.1/github-markdown.min.css\"/>
</head>
<body>
<article class=\"markdown-body\" style=\"box-sizing: border-box;min-width: 200px;max-width: 980px;margin: 0 auto;padding: 45px;\">
%s
</article>
</body>
</html>"
               (buffer-string))))
   (current-buffer)))

(defun org-html-filter (buffer)
  "Render Org BUFFER to HTML for impatient-mode with buffer cleanup."
  (princ ; Return the HTML string to impatient-mode
   (with-temp-buffer
     (let ((tmp (get-buffer-create "*org-html*"))) ; Reuse single buffer
       (with-current-buffer buffer
         (save-selected-window ; Prevent window switching
           (org-export-to-buffer 'html tmp nil nil t t)))
       (with-current-buffer tmp
         (prog1 ; Return HTML while cleaning up
             (format "<!DOCTYPE html>
<html>
<head>
<title>Org Presentation</title>
<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/water.css@2/out/water.min.css\">
<style>
body { max-width: 900px; margin: auto; padding: 2em; }
</style>
</head>
<body>
%s
</body>
</html>"
                     (buffer-string))
           (kill-buffer tmp))))))) ; Clean up immediately

;; Replace the region with yank buffer
(delete-selection-mode 1)

;; conda
(use-package conda
  :config
  (conda-env-initialize-interactive-shells)
  (conda-env-initialize-eshell)
  (conda-env-autoactivate-mode t)
  (custom-set-variables
   '(conda-anaconda-home (concat (file-name-as-directory (getenv "HOME")) "miniconda3")))
  :hook
  (find-file . (lambda ()
                 (when (bound-and-true-p conda-project-env-path)
                   (conda-env-activate-for-buffer)))))

;; highlight-symbol
(use-package highlight-symbol
  :init
  (defun my-highlight-symbol-hook ()
	(highlight-symbol-mode)
	(define-key prog-mode-map [(shift control s)] 'highlight-symbol-next)
	(define-key prog-mode-map [(shift control r)] 'highlight-symbol-prev)
	(define-key prog-mode-map (kbd "C-c h h") 'highlight-symbol)
	(define-key prog-mode-map (kbd "C-c h r") 'highlight-symbol-remove-all)
	(define-key prog-mode-map (kbd "C-c h q") 'highlight-symbol-query-replace))
  :hook
  (prog-mode . my-highlight-symbol-hook)
  :custom
  (highlight-symbol-on-navigation-p t))

;; Saving Emacs Sessions
;; (desktop-save-mode 1)

;; cmake-mode
(use-package cmake-mode)

;; docker
(use-package docker
  :bind ("C-c d c" . docker-containers))

;; tramp
(setq tramp-verbose 1)
(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  ;; Skip VC entirely on remote paths (canonical TRAMP manual fix).
  ;; Local VC is unaffected; remote dirs no longer trigger .git/.hg/.svn/... probes.
  (setq vc-ignore-dir-regexp
        (format "\\(%s\\)\\|\\(%s\\)"
                vc-ignore-dir-regexp
                tramp-file-name-regexp)))

;; OpenSSH >= 9.5 quantises "keystrokes" on a tty session to a 20 ms tick
;; (ObscureKeystrokeTiming).  TRAMP's commands look like keystrokes to ssh, so
;; every back-to-back round trip waits for the next tick: measured 2026-11-11
;; against macmini_ (LAN, 4 ms RTT) ~22 ms per round trip with it, ~4 ms
;; without.  Worse, the tick is a timer, so when macOS throttles this process
;; tree's timers (Emacs started by launchd WITHOUT ProcessType=Interactive —
;; see ~/Library/LaunchAgents/emacs_server.plist) the 20 ms becomes ~280 ms.
;; Nobody is typing on a TRAMP connection, so there is nothing to obscure.
;; Same string TRAMP computes itself on macOS, plus the one option; only used
;; while `tramp-use-connection-share' is t.  Guarded because an ssh that does
;; not know the option (< 9.5, e.g. older WSL distros) would refuse to start.
(with-eval-after-load 'tramp-sh
  (when (and (eq tramp-use-connection-share t)
             (eq system-type 'darwin)
             (eq 0 (ignore-errors
                     (call-process "ssh" nil nil nil "-G" "-o"
                                   "ObscureKeystrokeTiming=no" "localhost"))))
    (setq tramp-ssh-controlmaster-options
          (concat "-o ControlMaster=auto -o ControlPath=tramp.%%C "
                  "-o ControlPersist=no -o ObscureKeystrokeTiming=no"))))

;; --- Recover from stale SSH masters after sleep/wake or Wi-Fi reconnect ---
;; When macOS sleeps (or Wi-Fi/VPN flaps), a ControlMaster's TCP dies but the
;; master process and its socket file remain. A subsequent TRAMP op attaches
;; to that zombie master and hangs until ssh keepalives notice (~minutes), or
;; trips over a dead socket FILE that delete-process left behind ("disabling
;; multiplexing" noise) and stalls connection setup.
;;
;; IMPORTANT: with `tramp-use-connection-share' = t (the macOS default), TRAMP
;; injects its OWN "-o ControlPath=tramp.%C" and on macOS that is a RELATIVE
;; path, so TRAMP's masters live at `tramp.*' under `temporary-file-directory'
;; (e.g. ~/.cache/emacs/) — NOT in ~/.ssh.  The ~/.ssh/control-* sockets only
;; hold the ProxyJump *hop* masters (those use ~/.ssh/config).  The old version
;; of this command cleaned only ~/.ssh/control-*, so for a DIRECT host like
;; `data' it never removed TRAMP's actual stale socket.  Clean both locations.
(defun my/tramp-reset-all ()
  "Tear down all TRAMP connections AND stale SSH ControlMaster sockets.
Run this when TRAMP hangs reconnecting after a sleep/wake cycle, or when a
remote that previously worked suddenly stalls mid-operation."
  (interactive)
  ;; 1. Drop Emacs-side connection state + cached connection properties.
  (tramp-cleanup-all-connections)
  ;; 2. Gracefully exit, then unlink, every ControlMaster socket in both
  ;;    locations.  `-O exit' is a local control-socket op (it does not touch
  ;;    the network), so it returns fast even on a TCP-dead master; the `x'
  ;;    host arg is required by ssh's parser but unused — `-S' supplies the
  ;;    real path.
  (dolist (sock (append
                 (file-expand-wildcards
                  (expand-file-name "tramp.*" temporary-file-directory))
                 (when (bound-and-true-p small-temporary-file-directory)
                   (file-expand-wildcards
                    (expand-file-name "tramp.*" small-temporary-file-directory)))
                 (file-expand-wildcards (expand-file-name "~/.ssh/control-*"))))
    (ignore-errors
      (call-process "ssh" nil nil nil
                    "-O" "exit" "-o" "BatchMode=yes" "-S" sock "x"))
    (when (file-exists-p sock)
      (ignore-errors (delete-file sock))))
  (message "TRAMP and SSH ControlMaster state reset. Reconnect normally."))

(global-set-key (kbd "C-c t r") #'my/tramp-reset-all)
;; -------------------------------------------------------------------------

;;; --- Stop helm-find-files from auto-connecting (freezing) on remote paths ---
;; helm computes candidates from a 0.05s idle timer as you type, and
;; `helm-find-files-get-candidates' deliberately binds `non-essential' to nil so
;; TRAMP OPENS the connection mid-typing (helm's own comment there: "the tramp
;; connection is triggered").  Inside that timer the minibuffer is occupied, so
;; any slow open — unreachable ProxyJump, password prompt, dead ControlMaster —
;; freezes ALL of Emacs until C-g.  Every TRAMP hang we hit entered through here
;; (`timer-event-handler' -> helm-check-minibuffer-input -> file-directory-p).
;;
;; TRAMP already refuses to open a NEW connection when `non-essential' is non-nil:
;; `tramp-maybe-open-connection' does (unless (tramp-connectable-p vec)
;; (throw 'non-essential ...)).  Rather than fight helm's internal nil binding at
;; each probe site (helm-ff-set-pattern, helm-ff--transform-pattern-for-completion,
;; an inner expand-file-name, ...), gate the single chokepoint they all funnel
;; through — `tramp-connectable-p' — for the duration of candidate computation:
;; report a not-yet-open host as non-connectable.  Net effect: typing a remote
;; path never auto-connects; the connection opens when you press RET, a normal
;; command context where TRAMP can prompt for a password and C-g aborts cleanly.
;; Already-open connections still complete, and host-name completion (/ssh:<TAB>,
;; which never connects) is unaffected.
(defvar my/ff-completing nil
  "Non-nil while helm is computing `find-files' candidates.")
(defun my/ff-completing-around (orig &rest args)
  (let ((my/ff-completing t)) (apply orig args)))
(defun my/tramp-connectable-p-around (orig vec-or-filename)
  "During helm completion, treat an unopened host as non-connectable."
  (if my/ff-completing
      (let ((non-essential t)) (funcall orig vec-or-filename))
    (funcall orig vec-or-filename)))
(with-eval-after-load 'tramp
  (advice-add 'tramp-connectable-p :around #'my/tramp-connectable-p-around))
(with-eval-after-load 'helm-files
  (advice-add 'helm-find-files-get-candidates :around #'my/ff-completing-around))
;; -------------------------------------------------------------------------

;; markdown
(use-package markdown-mode)

;; winner-mode
(winner-mode)

;; vterm
(use-package vterm
  :bind
  (:map vterm-mode-map ("C-v" . vterm-yank))
  (:map vterm-mode-map ("C-k" . vterm-send-C-k))
  (:map vterm-mode-map ("C-y" . vterm-send-C-y))
  (:map vterm-mode-map ("C-g" . vterm-send-C-g)))

;; eshell
(use-package eshell
  :hook (eshell-mode . (lambda ()
    		             (define-key eshell-mode-map (kbd "C-c C-h") 'helm-eshell-history))))

;; ghostel
(use-package ghostel
  :straight (ghostel :type git :host github :repo "dakra/ghostel"
                     :files (:defaults
                             "etc" "src"
                             "build.zig" "build.zig.zon"
                             "build.sh" "Makefile"))
  :custom
  ;; copy-mode를 vterm-copy-mode처럼: M-w는 복사 후 모드 유지(fast-exit가
  ;; t면 M-w/아무 self-insert 키나 RET에서 빠져나가버린다). 종료는 q로만.
  (ghostel-readonly-fast-exit nil)
  :config
  ;; fast-exit가 nil이면 copy/emacs 모드는 `ghostel-readonly-mode-map'을 쓰는데
  ;; 이 맵엔 q 바인딩이 없다(읽기전용이라 q는 그냥 무시됨). q 하나만 종료
  ;; 트리거로 추가 — fast-exit t의 "아무 키나 종료"는 피하면서 q는 살린다.
  ;; (이 맵은 copy/emacs 모드가 공유하므로 emacs 모드에서도 q로 나간다.)
  (define-key ghostel-readonly-mode-map (kbd "q") #'ghostel-readonly-exit)
  ;; C-g도 종료 트리거로 (fast-exit 맵엔 있지만 이 맵엔 없다). 수식키는
  ;; korean-ime-keys.el의 자모 역번역이 걸려 있어 한글 모드에서도 C-ㅎ → C-g로
  ;; 도착하므로, 입력소스와 무관하게 항상 먹히는 탈출구가 된다.
  ;; (맨 `q'가 한글 모드에서 왜 안 먹는지와 그 해법은 같은 모듈 3번 계층 참고.)
  (define-key ghostel-readonly-mode-map (kbd "C-g") #'ghostel-readonly-exit))

;;; --- 터미널(vterm/ghostel) IME·렌더링 수정 모듈 -----------------------------
;; macOS NS 포트의 IME preedit 3종 수정(0열 점프 / 커서 위치 / 폭 밀림).
;; 메커니즘·검증 내역·업그레이드 체크리스트는 모듈 Commentary 참고:
;; local/packages/macos/ns-preedit-terminal.el
(use-package ns-preedit-terminal
  :if (eq system-type 'darwin)
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)

;; ghostel 업스트림 버그 워크어라운드(끝공백 커서 클램프, 0.34 스피너 출렁임
;; 회귀).  upstream dakra/ghostel#399 #400 추적 — 수정 릴리스 후 제거 가능.
;; 상세는 local/packages/term/ghostel-fixes.el Commentary 참고.
(use-package ghostel-fixes
  :straight nil
  :load-path (lambda () (list local-packages-dir))
  :demand t)
;; NOTE: `my/ghostel-suppress-alt-screen' 을 claude로 켜봤으나 효과 없어 되돌림.
;; alt-screen 억제는 성공하지만(실측: :alt nil, :suppress-p t) claude 버퍼는
;; 여전히 정확히 한 화면(48줄 = 창 48줄)이었다 — claude는 뷰포트를 제자리에서
;; 다시 그리는 풀스크린 TUI라, 대체 화면이든 primary든 스크롤백에 줄이 쌓이지
;; 않는다.  터미널 쪽에서 고칠 수 있는 문제가 아님.  자세한 건 모듈 (6차) 참고.
;; ---------------------------------------------------------------------------

;; ssh 너머(원격 tmux 포함) Claude Code에 C-v로 로컬 클립보드 이미지 붙여넣기.
;; ssh 버퍼 + 클립보드에 이미지 → 원격 ~/.cache/claude-paste/ 로 올리고 그
;; 경로를 bracketed paste (Claude Code가 이미지로 첨부).  그 외엔 raw ^V 그대로.
;; 상세는 local/packages/term/ghostel-ssh-image-paste.el Commentary 참고.
(use-package ghostel-ssh-image-paste
  :if (eq system-type 'darwin)
  :straight nil
  :after ghostel
  :load-path (lambda () (list local-packages-dir))
  :demand t)

;; cuda-mode
(use-package cuda-mode)

;; Astyle in C/C++ modes: trigger only on TAB when region is active.
;; Plain TAB/RET keep normal mode behavior.
(use-package astyle
  :ensure t
  :when (executable-find "astyle")
  :init
  (setq astyle-default-rc-name ".astylerc"
        astyle-custom-args '("--quiet"))

  :preface
  (defun my/ts-ancestor-of-type (node types)
    (while (and node (not (member (treesit-node-type node) types)))
      (setq node (treesit-parent node)))
    node)

  (defun my/astyle-context-bounds ()
    "Return (BEG . END) of best context: class/struct > namespace > function."
    (condition-case nil
        (when (and (fboundp 'treesit-node-at) (treesit-available-p))
          (let* ((node (treesit-node-at (point)))
                 (class-like (my/ts-ancestor-of-type node '("class_specifier" "struct_specifier")))
                 (ns-like (and (not class-like)
                               (my/ts-ancestor-of-type node '("namespace_definition"))))
                 (func-like (and (not class-like) (not ns-like)
                                 (my/ts-ancestor-of-type node '("function_definition"))))
                 (target (or class-like ns-like func-like)))
            (when target
              (cons (treesit-node-start target)
                    (treesit-node-end target)))))
      (error nil)))

  (defun my/astyle-defun-bounds ()
    "Return (BEG . END) of current defun, or nil."
    (save-excursion
      (condition-case nil
          (progn
            (end-of-defun)
            (let ((end (point)))
              (beginning-of-defun)
              (let ((beg (point)))
                (when (< beg end)
                  (cons beg end)))))
        (error nil))))

  (defun my/astyle-brace-block-bounds ()
    "Return (BEG . END) of nearest enclosing {...} block, or nil."
    (save-excursion
      (condition-case nil
          (progn
            (unless (eq (char-after) ?{)
              (backward-up-list 1))
            (when (eq (char-after) ?{)
              (let ((beg (point)))
                (forward-list 1)
                (let ((end (point)))
                  (when (< beg end)
                    (cons beg end))))))
        (error nil))))

  (defun my/astyle-local-bounds ()
    "Pick a safe local formatting context around point."
    (or (my/astyle-context-bounds)
        (my/astyle-defun-bounds)
        (my/astyle-brace-block-bounds)))

  (defun my/astyle-bounds-at (pos)
    "Return local astyle bounds at POS, or nil."
    (save-excursion
      (goto-char pos)
      (my/astyle-local-bounds)))

  (defun my/astyle-valid-bounds-p (bds)
    "Return non-nil when BDS is a valid (BEG . END) range."
    (and bds (< (car bds) (cdr bds))))

  (defun my/astyle-bounds-enclose-region-p (bds beg end)
    "Return non-nil when BDS fully contains BEG..END."
    (and (my/astyle-valid-bounds-p bds)
         (<= (car bds) beg)
         (<= end (cdr bds))))

  (defun my/astyle-region-context-bounds (beg end)
    "Pick local bounds for formatting BEG..END with indentation context."
    (let* ((rbeg (min beg end))
           (rend (max beg end))
           (end-pos (if (> rend rbeg) (1- rend) rend))
           (from-beg (my/astyle-bounds-at rbeg))
           (from-end (my/astyle-bounds-at end-pos))
           (from-point (my/astyle-local-bounds)))
      (or (and (my/astyle-bounds-enclose-region-p from-beg rbeg rend) from-beg)
          (and (my/astyle-bounds-enclose-region-p from-end rbeg rend) from-end)
          (and (my/astyle-bounds-enclose-region-p from-point rbeg rend) from-point)
          from-beg
          from-end
          from-point)))

  (defun my/astyle-format-region-context (beg end)
    "Format BEG..END using enclosing context so indentation is preserved."
    (let ((bds (ignore-errors (my/astyle-region-context-bounds beg end))))
      (if (my/astyle-valid-bounds-p bds)
          (progn
            (save-excursion
              (astyle-region (car bds) (cdr bds)))
            t)
        nil)))

  (defun my/astyle-tab (arg)
    "TAB: format selected region with astyle context; else default TAB."
    (interactive "P")
    (if (use-region-p)
        (let ((beg (region-beginning))
              (end (region-end)))
          (unless (my/astyle-format-region-context beg end)
            (astyle-region beg end)))
      (indent-for-tab-command arg)))

  (defun my/astyle-keys-setup ()
    (local-set-key (kbd "<tab>") #'my/astyle-tab))

  :hook ((c-mode      . my/astyle-keys-setup)
         (c++-mode    . my/astyle-keys-setup)
         (c-ts-mode   . my/astyle-keys-setup)
         (c++-ts-mode . my/astyle-keys-setup)))

;; topsy
(use-package topsy
  :hook
  (magit-section-mode . topsy-mode))

;; mini-frame
(use-package mini-frame
  :custom
  (mini-frame-show-parameters
   '((top . 10)
     (width . 0.7)
     (left . 0.5))))

;; Smooth mouse-wheel scrolling
(defun enable-smooth-mouse-wheel-scrolling ()
  "Enable smooth mouse-wheel scrolling."
  (interactive)
  (setq pixel-scroll-precision-mode 1) ;; scroll one line at a time (less "jumpy" than defaults)
  (setq mouse-wheel-scroll-amount '(3 ((shift) . 1))) ;; one line at a time
  (setq mouse-wheel-progressive-speed nil) ;; don't accelerate scrolling
  (setq mouse-wheel-follow-mouse 't) ;; scroll window under mouse
  (setq scroll-step 1)) ;; keyboard scroll one line at a time

(defun disable-smooth-mouse-wheel-scrolling ()
  "Disable smooth mouse-wheel scrolling."
  (interactive)
  (setq pixel-scroll-precision-mode nil)
  (setq mouse-wheel-scroll-amount '(1
                                    ((shift)
                                     . hscroll)
                                    ((meta))
                                    ((control meta)
                                     . global-text-scale)
                                    ((control)
                                     . text-scale)))
  (setq mouse-wheel-progressive-speed t)
  (setq mouse-wheel-follow-mouse t)
  (setq scroll-step 0))

;; ztree
(use-package ztree)

;; large-file-warning-threshold
(defun my-large-file-warning-threshold ()
  "Set `large-file-warning-threshold' to nil for local files, default for remote."
  (when buffer-file-name
    (setq-local large-file-warning-threshold
                (if (file-remote-p buffer-file-name)
                    10000000   ;; threshold in bytes
                  nil))))

(add-hook 'find-file-hook #'my-large-file-warning-threshold)

;; ellama
(use-package ellama
  :init
  (setopt ellama-language "English")
  (require 'llm-ollama)
  (setopt ellama-provider
		  (make-llm-ollama
		   :chat-model "codellama" :embedding-model "codellama")))

;; gptel
(defun my-ollama-model-list ()
  "Return a list of available Ollama model names as strings."
  (let* ((output (shell-command-to-string "ollama list"))
         (lines (split-string output "\n" t))
         (data-lines (cdr lines))) ;; Skip the header line
    (mapcar (lambda (line)
              (car (split-string line))) ;; Take the first column (model name)
            data-lines)))

(use-package gptel
  :ensure t
  :config
  ;; Set your preferred model here
  (setq gptel-model "qwen3:14b-q4_K_M")
  ;; Register and set Ollama as the default backend
  (setq gptel-backend
        (gptel-make-ollama "Ollama"
          :host "localhost:11434"
          :stream t
          :models (my-ollama-model-list)))
  (setq gptel-default-mode 'org-mode))

(defun excluded-file-p (file patterns)
  "Return non-nil if FILE matches any regex in PATTERNS."
  (seq-some (lambda (pattern)
              (string-match-p pattern file))
            patterns))

(defun gptel-context-add-directory-recursively-with-filter (root-dir filter-exclude)
  ;; TODO: Write a function description
  (let* ((all-files (directory-files-recursively root-dir ""))
         (filtered-files
          (seq-remove (lambda (file)
                        (excluded-file-p file filter-exclude))
                      all-files)))
    (dolist (file filtered-files)
      (gptel-add-file file))))

(defun process-files-with-regex-filters (directory &optional include-patterns exclude-patterns processor-fn)
  "Process files in DIRECTORY that match INCLUDE-PATTERNS and don't match EXCLUDE-PATTERNS.
INCLUDE-PATTERNS is a list of regex patterns to include files (all files if nil).
EXCLUDE-PATTERNS is a list of regex patterns to exclude files (none excluded if nil).
PROCESSOR-FN is a function that takes a file path as argument (defaults to `gptel-add-file')."
  (let* ((processor (or processor-fn #'gptel-add-file))
         (all-files (directory-files-recursively directory ""))
         (filtered-files
          (seq-filter
           (lambda (file)
             (and
              ;; Include file if no include patterns or if it matches any include pattern
              (or (null include-patterns)
                  (seq-some (lambda (pattern) (string-match-p pattern file)) include-patterns))
              ;; Include file if no exclude patterns or if it doesn't match any exclude pattern
              (or (null exclude-patterns)
                  (not (seq-some (lambda (pattern) (string-match-p pattern file)) exclude-patterns)))))
           all-files)))
    (dolist (file filtered-files)
      (funcall processor file))
    filtered-files))

;; kill-current-buffer
;; 주의: C-S-k는 영문(ABC) 모드에서만 동작. 한글 IME에서는 NS 포트가
;; Ctrl+Shift+k의 shift를 소실시켜 Ctrl+k와 동일한 이벤트(C-ㅏ)가 됨
;; (실측 확인, elisp 복구 불가) → 한/영 공통으로 동작하는 s-k(Option+k) 병행.
(bind-key* (kbd "C-S-k") 'kill-current-buffer)  ; 영문 모드 전용
(bind-key* (kbd "s-k") 'kill-current-buffer)    ; 한/영 공통 (s-ㅏ→s-k 번역으로 생존)

;; helpful
(use-package helpful
  :bind (("C-h f"   . helpful-callable)
         ("C-h v"   . helpful-variable)
         ("C-h k"   . helpful-key)
         ("C-h x"   . helpful-command)
         ("C-h F"   . helpful-function)
         ("C-c C-d" . helpful-at-point)))

;; command-log-mode
(use-package command-log-mode
  :config
  (global-command-log-mode)
  (add-hook 'emacs-startup-hook #'clm/open-command-log-buffer)
  ;; Hide the *command-log* window shortly after it's shown
  (run-with-timer
   0.1 nil
   (lambda ()
     (let ((win (get-buffer-window " *command-log*")))
       (when (window-live-p win)
         (delete-window win))))))

;; indent-bars
(use-package indent-bars
  :custom
  (indent-bars-no-descend-lists t)
  (indent-bars-treesit-support t)
  (indent-bars-treesit-ignore-blank-lines-types '("module"))
  (indent-bars-treesit-scope '((python function_definition class_definition
                                      for_statement if_statement with_statement
                                      while_statement)))
  :hook ((python-mode python-base-mode) . indent-bars-mode))

;; Nerd Font 글리프 폴백 — starship 프롬프트(vterm/ghostel)의 powerline/아이콘
;; 글리프가 기본 폰트에 없어 hex 박스로 깨지는 것을 방지.
;; powerline 기본 세트(E0A0~E0B3)는 D2Coding이 자체 내장하므로 D2Coding으로
;; 명시 고정 — 기본 폰트 글리프는 셀 치수와 정확히 일치해 ghostel의 글리프
;; 축소 보정(display height 스케일)이 아예 개입하지 않는다. Meslo로 덮어쓰면
;; 셀(14px)보다 큰 15px 글리프가 되어 축소 보정·클램프를 타고, 스크롤백에서
;; 프롬프트 이음새가 변형되는 원인이 된다.
;; U+F8FF(Apple 로고)는 Nerd Font/D2Coding에 없어(폴백 실패 → American
;; Typewriter 같은 임의 폰트로 표시됨) Apple 로고를 가진 고정폭 Monaco로 고정.
;; 한글 조합형 자모(U+1100~11FF)는 AppleGothic으로 고정 — macOS 파일명은
;; NFD(자모 분해형)라 `ls' 출력 등에 자모가 그대로 나오는데, D2Coding에는 조합형
;; 자모가 하나도 없어(0/256) Arial Unicode MS(12px에서 16px 높이)로 폴백되고
;; ghostel이 0.82배 이하로 줄여 "작고 들쭉날쭉한 한글"이 된다(2026-11-16 진단,
;; docs/ghostel-nfd-hangul/README.md). AppleGothic은 자모를 한 글리프로 합성하고
;; 셀에 거의 맞아 균일 0.875배·14px 줄이 된다. 완성형 한글(U+AC00~)은 건드리지
;; 않는다 — 범위를 `hangul' 스크립트로 넓히면 D2Coding 한글까지 바뀐다.
(defun my/setup-nerd-font-fallback (&optional frame)
  (when (display-graphic-p frame)
    (set-fontset-font t '(#x1100 . #x11ff) "AppleGothic" frame)                 ; 한글 조합형 자모(NFD)
    (set-fontset-font t '(#xe000 . #xe09f) "MesloLGS Nerd Font Mono" frame)     ; BMP PUA 앞부분
    (set-fontset-font t '(#xe0a0 . #xe0b3) "D2Coding" frame)                    ; powerline 기본 세트
    (set-fontset-font t '(#xe0b4 . #xf8fe) "MesloLGS Nerd Font Mono" frame)     ; BMP PUA 나머지
    (set-fontset-font t #xf8ff "Monaco" frame)                                  ; Apple 로고
    (set-fontset-font t '(#xf0000 . #xfffff) "MesloLGS Nerd Font Mono" frame))) ; SPUA-A (MD icons)
(add-hook 'after-make-frame-functions #'my/setup-nerd-font-fallback)
(my/setup-nerd-font-fallback)

;;; init.el ends here
