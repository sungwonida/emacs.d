;;; korean-nfc.el --- macOS 한글 파일명 NFD/NFC 경계 정규화 -*- lexical-binding: t; -*-

;; 검토 이력: 초안에 대해 Codex(gpt-6-astra) 교차검증 12건, 그 수정본에 대해
;; Codex(gpt-5.6-terra) 재검증 4건, 다시 그 수정본에 1건 — 누적 17건 중 16건을
;; 반영했다.  남은 1건(혼재 디렉터리 탭 완성)은 의도적으로 보정을 포기한 것으로
;; `my/nfc--fnc-merge' 주석에 근거를 적어 두었다.
;; 회귀 스위트는 저장소 밖(스크래치패드)의 v2-test.el / v3-regress.el 에 있었고
;; 79건 전부 통과했다.  핵심 케이스는 각 함수 주석에 실측값으로 남겨 두었다.

;;; Commentary:
;;
;; ## 문제
;;
;; Finder 에서 복사한 한글 파일명과 dired `w' 로 복사한 문자열이 다르다.
;;
;;   Finder rename 필드 Cmd+C = **디스크에 저장된 형태 그대로** (GUI 자동화로 실측)
;;   dired `w'                = **항상 NFC**  (file-name-coding-system = utf-8-hfs
;;                              의 post-read-conversion 이 무조건 합성한다)
;;
;; 디스크는 혼재한다.  Foundation(NSFileManager)을 거쳐 만들어진 파일은 NFD,
;; POSIX 를 직접 쓰는 앱(Chrome/Slack/셸/파이썬)이 만든 파일은 NFC 다.
;; ~/Downloads+Desktop+Documents 실측: NFD 256 / NFC 305.
;; ⇒ NFD 로 저장된 파일에서만 불일치가 나므로 간헐적 증상으로 느껴진다.
;;
;; ## 왜 HFS-NFC 인가 (v1 의 근거는 틀렸다)
;;
;; v1 은 "plain NFC 를 쓰면 1,010개 문자에서 다른 파일을 가리킨다"고 썼는데
;; **이 APFS 에서는 틀렸다**.  Codex 가 그 1,010쌍을 실제 경로로 조회한 결과
;; 전부 같은 inode 였다(APFS 는 normalization-insensitive).  바이트가 달라도
;; 같은 파일을 연다.
;;
;; HFS-NFC 를 쓰는 진짜 이유는 둘이다:
;;   1. dired / directory-files 가 표시하는 문자열과 **정확히 일치**한다.
;;      (utf-8-hfs 의 post-read-conversion 이 HFS-NFC 를 쓰기 때문)
;;      plain NFC 는 U+2126·U+212A·U+212B·U+F900 등에서 dired 표시와 어긋난다.
;;   2. 기존 인코딩 바이트를 보존한다(전수 검증: 1,112,064 스칼라 중 차이 0).
;;      정규화에 민감한 다른 파일시스템으로 그 문자열이 나가도 안전하다.
;;
;; ## 기본 범위는 한글뿐이다
;;
;; `my/nfc-scope' 기본값 `hangul' 은 한글 자모(U+1100..U+11FF) 조합만 합성한다.
;; 일본어 탁음(か+U+3099), 베트남어, 유럽어 결합 악센트는 **건드리지 않는다**.
;; `all' 로 바꾸면 ucs-normalize-HFS-NFC-string 전체를 적용한다.
;;
;; 검증: 한글 음절 NFD 11,172개 + 부분합성 10,773개 + 무작위 유효 한글열
;; 120,000개(NFD/NFC/혼합/부분합성)에서 `ucs-normalize-HFS-NFC-string' 과 차이 0.
;;
;; ★ `hangul' 이 `all' 보다 **더 안전한** 이유가 하나 더 있다.
;;   `ucs-normalize' 는 자모 합성 시 두 번째 글자가 중성 범위인지 검사하지 않는다.
;;   유효하지 않은 자모열이 들어오면 조용히 다른 글자를 만든다:
;;
;;     (ucs-normalize-HFS-NFC-string "ᄇᆳ")  ; 초성ㅂ + 종성ㄼ
;;       => "씌" (씌)   ; 분해하면 U+110A U+1174 — 입력과 무관한 글자
;;
;;   이 모듈의 `hangul' 경로는 정규식으로 L/V/T 범위를 검증하므로 그런 입력을
;;   건드리지 않는다.  무작위 자모열 20,000개 중 1,884개에서 이 차이가 났고,
;;   전부 ucs-normalize 쪽이 입력을 훼손한 경우였다.
;;
;; ## 계층
;;
;;   1단계 (기본 ON ) 클립보드 유입     ← 신고된 증상의 직접 원인
;;   2단계 (기본 OFF) 파일명 탭 완성    ← helm 경로는 이미 정상이라 보류
;;   3단계 (기본 OFF) 경로 진입점       ← 이득이 작고 회귀가 있다
;;
;; 각 defcustom 은 **독립적으로** 동작한다(advice 함수가 호출 시점에 자기
;; 옵션을 본다).  v1 은 주석상 단계만 나뉘고 실제로는 전부 켜졌다.
;;
;; ## 일부러 넣지 않은 것
;;
;; - **helm 패턴 advice**: `helm-process-pattern-transformer' 는 모든 source 에
;;   쓰이므로 일반 텍스트 검색 패턴까지 정규화해 NFD 본문 매칭을 깨뜨린다.
;;   그리고 1단계가 붙여넣기 시점에 이미 정규화하므로 이 사용자의 helm 경로에는
;;   불필요하다.  (helm 의 로컬 후보 수집은 directory-files 라 원래 NFC 다.)
;; - **projectile advice**: 반환값만 보는 advice 로는 root 인자의 원격 여부를
;;   보존할 수 없다.
;; - **find-file-noselect advice**: 아래 3단계 주석 참조.  `ns-find-file' 쪽이
;;   훨씬 좁은 경계다.
;; - **isearch 폴딩 토글**: v1 Commentary 에는 있었지만 구현이 없었다.
;;   필요하면 별도 모듈로 만든다.
;;
;; ## 알려진 한계 (정직하게)
;;
;;   L1. 원격 파일시스템(리눅스 ext4)은 NFC/NFD 를 다른 파일로 본다.
;;       `my/nfc--looks-remote-p' 는 **완화책이지 보증이 아니다** — 상대
;;       파일명, 줄 중간의 경로, 일부 URL 형식을 놓친다.  확실한 보호가
;;       필요하면 `my/nfc-normalize-clipboard' 를 nil 로 두고 필요할 때만
;;       C-c n n (my/nfc-yank-normalized) 로 명시적으로 정규화해 붙여넣는다.
;;   L2. `my/nfc-scope' 를 `all' 로 바꾸면 일본어·베트남어·유럽어 결합 문자가
;;       합성된다.  기본값 `hangul' 에서는 해당 없음.
;;   L3. 같은 클립보드를 Emacs 안에서 M-w→C-y 하면 클립보드를 읽지 않으므로
;;       원본 그대로다.  다른 앱을 거친 뒤 C-y 하면 정규화된다.  단 NS 에서도
;;       같은 텍스트면 중복 검사에 걸릴 수 있어 "항상 다시 읽는다"는 아니다.
;;   L4. 한글 IME 켠 상태에서 C-c n 프리픽스가 도달하지 않을 수 있다
;;       (sis 의 prefix override 가 minibuffer 에서 비활성).
;;       그때는 M-x my/nfc-yank-raw 로 부른다.
;;
;; ## 이 모듈 밖에서 할 것
;;
;; dired 의 한글 정렬이 깨져 있다.  BSD ls 는 strcoll 로 정렬하는데 이 환경은
;; LANG=C.UTF-8 / LC_COLLATE=C.UTF-8 이라 NFD 이름과 NFC 이름이 다른 구간으로
;; 흩어진다("힣말.txt" 가 "보고서.txt" 보다 위에 온다).  실측:
;;
;;   C.UTF-8      가나다 / 힣말 / 보고서 / 사과     ← 현재 상태, 깨짐
;;   en_US.UTF-8  가나다 / 사과 / 힣말 / 보고서     ← 이것도 깨짐
;;   ko_KR.UTF-8  가나다 / 보고서 / 사과 / 힣말     ← 정상
;;   ls-lisp      가나다 / 보고서 / 사과 / 힣말     ← 정상
;;
;; init.el 의 dired 블록 앞에 아래를 넣는다(ls-lisp 는 Emacs 가 이미 NFC 로
;; 디코드한 문자열을 정렬하므로 로케일과 무관하게 옳다.  대신 확장속성 `@'
;; 표시가 사라지고 날짜 형식이 바뀐다):
;;
;;   (when (eq system-type 'darwin)
;;     (require 'ls-lisp)
;;     (setq ls-lisp-use-insert-directory-program nil
;;           ls-lisp-dirs-first t
;;           ls-lisp-use-string-collate t))
;;
;; ghostel-fixes.el 의 6차(붙여넣기 plain NFC)는 이 모듈과 별개다.  v1 은
;; "PTY 전용이라 plain NFC 로 충분하다"고 썼지만 그 안전성 근거는 없다 —
;; SSH 안의 파일명·정규식도 그 PTY 로 나간다.  원문이 필요할 때
;; `my/ghostel-normalize-paste-nfc' 를 nil 로 두는 수단이 이미 있다.

;;; Code:

(require 'ucs-normalize)
(require 'cl-lib)

(defgroup my/nfc nil
  "macOS 한글 NFD/NFC 경계 정규화."
  :group 'i18n :prefix "my/nfc-")

(defcustom my/nfc-scope 'hangul
  "정규화 범위.
`hangul' 은 한글 자모 조합만 합성한다(비한글 무변화).
`all' 은 `ucs-normalize-HFS-NFC-string' 을 문자열 전체에 적용한다."
  :type '(choice (const :tag "한글만 (기본)" hangul)
                 (const :tag "전체 HFS-NFC" all))
  :group 'my/nfc)

(defcustom my/nfc-max-length 1000000
  "이 길이를 넘는 문자열은 정규화하지 않는다."
  :type '(choice (const :tag "무제한" nil) integer)
  :group 'my/nfc)


;;;; ── 정규화 코어 ─────────────────────────────────────────────────────────

(defconst my/nfc--jamo-re "[\u1100-\u11FF\uA960-\uA97C\uD7B0-\uD7FB]"
  "한글 자모가 있는지 보는 싸구려 게이트.")

(defconst my/nfc--compose-re
  "\\([\u1100-\u1112]\\)\\([\u1161-\u1175]\\)\\([\u11A8-\u11C2]?\\)"
  "현대 한글 L+V(+T) 자모열.  옛한글 자모는 합성 대상이 아니다.")

(defconst my/nfc--lvt-re
  "\\([\uAC00-\uD7A3]\\)\\([\u11A8-\u11C2]\\)"
  "이미 합성된 음절 + 종성 자모.
NFD 도 NFC 도 아닌 **부분 합성** 상태인데 실제로 들어올 수 있고,
이걸 빼먹으면 `ucs-normalize-HFS-NFC-string' 과 10,773개 조합에서 발산한다
(초기 구현의 실제 버그였다).  유니코드 정식 한글 합성의 2단계에 해당한다.")

(defun my/nfc--hangul-compose (s)
  "S 의 한글 자모열만 음절로 합성한다.  나머지는 그대로 둔다.
유니코드 정식 한글 합성과 같은 2단계다: L+V(+T) 를 먼저 묶고,
남은 \\='LV 음절 + 종성\\=' 을 이어 붙인다.
전수 검증: NFD 11,172개 + 부분합성 10,773개 전부
`ucs-normalize-HFS-NFC-string' 과 일치."
  (if (not (string-match-p my/nfc--jamo-re s))
      s
    (let ((r (replace-regexp-in-string
              my/nfc--compose-re
              (lambda (m)
                (let ((l (- (aref m 0) #x1100))
                      (v (- (aref m 1) #x1161))
                      (t* (if (> (length m) 2) (- (aref m 2) #x11A7) 0)))
                  (char-to-string (+ #xAC00 (* (+ (* l 21) v) 28) t*))))
              s t t)))
      (replace-regexp-in-string
       my/nfc--lvt-re
       (lambda (m)
         (let ((syl (aref m 0)))
           ;; 종성이 이미 있는 LVT 음절에는 붙이지 않는다(정식 규칙).
           (if (zerop (% (- syl #xAC00) 28))
               (char-to-string (+ syl (- (aref m 1) #x11A7)))
             m)))
       r t t))))

(defun my/nfc--hfs-compose (s)
  "S 전체를 HFS-NFC 로 접는다.  게이트는 ucs-normalize 자신의 quick-check."
  (if (string-match-p ucs-normalize-hfs-nfc-quick-check-regexp s)
      (or (ignore-errors (ucs-normalize-HFS-NFC-string s)) s)
    s))

(defun my/nfc-string (s)
  "S 를 `my/nfc-scope' 에 따라 접는다.  필요 없으면 그대로 돌려준다."
  (if (or (not (stringp s))
          (and my/nfc-max-length (> (length s) my/nfc-max-length)))
      s
    (if (eq my/nfc-scope 'hangul)
        (my/nfc--hangul-compose s)
      (my/nfc--hfs-compose s))))

(defun my/nfc--hfs (s)
  "진단·비교 전용: 범위 설정과 무관하게 언제나 완전한 HFS-NFC.
dired 가 표시하는 문자열과 맞춰야 하므로 여기서는 scope 를 따르지 않는다."
  (if (stringp s) (my/nfc--hfs-compose s) s))


;;;; ── 안전 게이트 ─────────────────────────────────────────────────────────

(defconst my/nfc--remote-re
  (concat "\\(?:\\`\\|[[:space:]\"'(]\\)"
          "\\(?:/[^/:|[:space:]]+:"                    ; /ssh:host:, /sudo::
          "\\|\\(?:ssh\\|sftp\\|scp\\|smb\\|ftp\\)://\\)")
  "원격 경로처럼 보이는 문자열.
완전하지 않다 — 상대 파일명, 앞에 다른 글자가 붙은 경로는 놓친다.
L1 참조: 이건 완화책이지 보증이 아니다.")

(defun my/nfc--looks-remote-p (s)
  (and (stringp s) (string-match-p my/nfc--remote-re s) t))

(defun my/nfc-safe-to-fold-p (s)
  "임의의 텍스트 S 를 자동 정규화해도 되는가.
원격 경로처럼 보이거나, 지금 원격 버퍼 안이면 건드리지 않는다."
  (and (stringp s)
       (not (my/nfc--looks-remote-p s))
       (not (file-remote-p default-directory))))

(defun my/nfc-file-name (name)
  "로컬 경로일 때만 NAME 을 접는다.
`file-remote-p' 는 **상대** 파일명에 대해서는 원격 default-directory 안에서도
nil 을 돌려주므로(실측), 상대명일 때만 default-directory 를 같이 본다.
절대경로에서는 default-directory 가 무관하므로 보지 않는다 — 원격 버퍼에 있는
동안 Finder 가 로컬 파일을 넘기는 경우를 괜히 막지 않기 위해서다."
  (if (and (stringp name)
           (not (file-remote-p name))
           (or (file-name-absolute-p name)
               (not (file-remote-p default-directory))))
      (my/nfc-string name)
    name))


;;;; ── 1단계: 클립보드 유입 (기본 ON) ──────────────────────────────────────

(defcustom my/nfc-normalize-clipboard t
  "OS 클립보드·서비스·드롭으로 들어오는 텍스트를 정규화한다."
  :type 'boolean :group 'my/nfc)

(defun my/nfc--fold-incoming (v)
  (cond ((not my/nfc-normalize-clipboard) v)
        ((stringp v) (if (my/nfc-safe-to-fold-p v) (my/nfc-string v) v))
        ((consp v) (mapcar (lambda (x)
                             (if (and (stringp x) (my/nfc-safe-to-fold-p x))
                                 (my/nfc-string x) x))
                           v))
        (t v)))

(defun my/nfc--selection-filter (v) (my/nfc--fold-incoming v))

(defun my/nfc--dnd-insert-text-args (args)
  (if (and my/nfc-normalize-clipboard (stringp (nth 2 args)))
      (list (nth 0 args) (nth 1 args) (my/nfc--fold-incoming (nth 2 args)))
    args))

(defun my/nfc--ns-service-return (s) (my/nfc--fold-incoming s))

(defvar ns-input-spi-arg)
(defun my/nfc--ns-spi-arg (&rest _)
  (when (and my/nfc-normalize-clipboard (stringp ns-input-spi-arg))
    (setq ns-input-spi-arg (my/nfc--fold-incoming ns-input-spi-arg))))

(defun my/nfc--xterm-paste-args (args)
  "`xterm-paste' 는 interprogram-paste-function 을 스텁으로 갈아끼운 뒤 yank
하므로 클립보드 계층 advice 가 원리적으로 닿지 않는다 (emacs -nw 전용)."
  (let ((ev (car args)))
    (if (and my/nfc-normalize-clipboard
             (eq (car-safe ev) 'xterm-paste) (stringp (nth 1 ev)))
        (cons (cons 'xterm-paste
                    (cons (my/nfc--fold-incoming (nth 1 ev)) (cddr ev)))
              (cdr args))
      args)))


;;;; ── 원문 조회 / 탈출구 ──────────────────────────────────────────────────
;;
;; v1 의 `my/nfc-yank-raw' 는 변수만 nil 로 바꾸고 `yank' 를 불렀다.  그런데
;; 한 번 정상 붙여넣기를 하면 kill-ring 에 정규화된 값이 들어가고, 같은
;; 클립보드를 다시 읽을 때 `gui-selection-value' 는 중복 검사 때문에 nil 을
;; 돌려준다.  그래서 raw 명령이 **이미 정규화된 kill-ring 값**을 넣었다.
;;
;; `gui-get-selection' 은 중복 검사 경로를 타지 않고 pasteboard 를 직접 읽는다
;; (실측 확인).  advice 도 `gui-selection-value' 에만 걸려 있으므로 원문이 온다.

(defun my/nfc-raw-clipboard ()
  "OS 클립보드의 **원문**을 정규화·중복검사 없이 읽는다."
  (or (ignore-errors (gui-get-selection 'CLIPBOARD))
      (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING))))

(defun my/nfc-yank-raw ()
  "클립보드 원문을 정규화 없이 삽입한다 (kill-ring 을 거치지 않는다)."
  (interactive)
  (let ((s (my/nfc-raw-clipboard)))
    (unless (and (stringp s) (> (length s) 0))
      (user-error "클립보드가 비어 있습니다"))
    (push-mark)
    (insert-for-yank s)))

(defun my/nfc-yank-normalized ()
  "클립보드 원문을 읽어 **명시적으로** 정규화해 삽입한다.
`my/nfc-normalize-clipboard' 를 nil 로 두고 이 명령만 쓰면 자동 변환의
위험(L1) 없이 필요한 순간에만 정규화할 수 있다."
  (interactive)
  (let ((s (my/nfc-raw-clipboard)))
    (unless (and (stringp s) (> (length s) 0))
      (user-error "클립보드가 비어 있습니다"))
    (push-mark)
    (insert-for-yank (my/nfc-string s))))


;;;; ── 2단계: 파일명 탭 완성 (기본 OFF) ────────────────────────────────────
;;
;; NFC 로 저장된 한글 파일은 내장 완성이 일부 prefix 에서 실패한다.  C 구현이
;; prefix 를 utf-8-hfs 로 인코드(=NFD)해 생 dirent 와 비교하기 때문이다.
;;
;; v1 은 directory-files 로 후보를 직접 만들어 합쳤는데, 그러면 무시확장자·
;; predicate·대소문자·정확일치 규칙을 손으로 재구현해야 하고 실제로 회귀 4건이
;; 나왔다.  v2 는 재구현하지 않는다 — **원래 함수를 두 번 부른다.**
;;
;;   1회차: 기본 utf-8-hfs   → prefix 가 NFD 바이트로 인코드 → NFD 저장 파일에 매칭
;;   2회차: utf-8 바인딩     → prefix 가 NFC 바이트로 인코드 → NFC 저장 파일에 매칭
;;
;; 두 호출 모두 내장 규칙을 그대로 적용하므로 재구현 회귀가 구조적으로 없다.
;; 실측(보고서.txt=NFC저장, 가나다.txt=NFD저장):
;;   prefix "보고": 1회차 nil            / 2회차 ("보고서.txt" ...)  fnc="보고서.txt"
;;   prefix "가나": 1회차 ("가나다.txt"…) / 2회차 nil
;;
;; 주의: 2회차는 decode 도 utf-8 이 되므로 NFD 저장 이름은 NFD 문자열로 온다.
;; 그래서 합칠 때 HFS-NFC 로 접는다.

(defcustom my/nfc-fix-file-name-completion nil
  "내장 파일명 탭 완성을 NFD/NFC 양방향으로 보정한다.
기본 nil: 이 설정의 `C-x C-f' 는 helm 이고 helm 은 로컬 후보를
`directory-files' 로 모으므로(NFC 반환) 이미 정상 동작한다.  내장
`file-name-all-completions' 를 실제로 타는 경로에서만 값이 있다.

제한: 한 디렉터리에 같은 prefix 로 NFC 저장 파일과 NFD 저장 파일이 **동시에**
있으면 `file-name-completion'(TAB) 은 보정을 포기하고 내장 결과를 그대로 쓴다.
그 경우 TAB 은 한쪽 도메인의 답으로 완성되고, 두 도메인을 합친 답
(ignored-extensions 규칙을 가로질러 적용한 결과)과 다를 수 있다.
`file-name-all-completions' 합집합에는 양쪽이 다 나오므로 후보 목록을 쓰는
완성 UI 에서는 둘 다 보인다.  `my/nfc--fnc-merge' 주석 참조.

비용: 비-ASCII prefix 에서만 디렉터리를 두 번 훑는다.  ASCII prefix 는
게이트에서 걸러져 손대지 않는다.  단 `file-remote-p' 는 TRAMP 만 잡고
SMB/AFP 마운트(/Volumes/...)는 못 잡으므로, 느린 네트워크 마운트에서
한글 이름을 완성하면 stat 이 두 배가 된다."
  :type 'boolean :group 'my/nfc)

(defun my/nfc--completion-applicable-p (prefix dir)
  ;; 원격 판정은 **확장한 뒤에** 해야 한다.  상대 DIR 를 TRAMP 버퍼에서 주면
  ;; (file-remote-p "sub/") 는 nil 이라 게이트가 열린다 (Codex 지적, 실측).
  (and my/nfc-fix-file-name-completion
       (stringp prefix)
       (string-match-p "[^\0-\177]" prefix)        ; ASCII prefix 는 손대지 않는다
       (not (file-remote-p prefix))
       (not (file-remote-p (expand-file-name (or dir default-directory))))))

(defmacro my/nfc--with-utf8 (&rest body)
  "BODY 를 file-name-coding-system = utf-8 로 실행한다."
  (declare (indent 0) (debug t))
  `(let ((file-name-coding-system 'utf-8-unix)) ,@body))

(defun my/nfc--fnac-union (orig prefix dir &rest rest)
  (let ((res (apply orig prefix dir rest)))
    (if (not (my/nfc--completion-applicable-p prefix dir))
        res
      (let ((alt (ignore-errors (my/nfc--with-utf8 (apply orig prefix dir rest)))))
        (if (null alt)
            res
          (delete-dups (mapcar #'my/nfc--hfs (append res alt))))))))

(defun my/nfc--fnc-merge (orig name dir &optional pred)
  "`file-name-completion' 을 NFD/NFC 두 도메인에서 부르고 **보수적으로** 합친다.

한쪽만 후보가 있으면 그 결과를 쓴다(=보정이 실제로 동작하는 경우).
양쪽 다 후보가 있으면 **내장 결과 R1 을 그대로 돌려준다.**

양쪽을 최장공통접두사로 합치면 안 된다.  두 결과는 각각 자기 도메인 안에서
`completion-ignored-extensions' 가 적용된 값이라, LCP 를 취하면 그 규칙이
도메인을 가로질러 무너진다.  Codex 가 찾은 반례:

  NFD 저장 `파일.tmp/' + NFC 저장 `파일.txt', ignored=(\".tmp/\")
    LCP 병합      => \"파일.t\"     (틀림)
    내장 규칙의 답 => \"파일.txt\"

그 규칙을 도메인 너머로 정확히 재현하려면 결국 C 구현을 Lisp 로 다시 써야
하는데, 그게 v1 에서 회귀 4건을 만든 원인이다.  그래서 이 드문 경우
(한 디렉터리에 같은 prefix 로 NFC 저장 파일과 NFD 저장 파일이 동시에 존재)
에는 **보정을 포기한다** — 개선은 없지만 회귀도 없다.
`file-name-all-completions' 합집합에는 양쪽이 다 나오므로, 후보 목록을 쓰는
완성 UI(helm 등)에서는 그래도 둘 다 보인다."
  (let ((r1 (funcall orig name dir pred)))
    (if (not (my/nfc--completion-applicable-p name dir))
        r1
      (let ((r2 (ignore-errors (my/nfc--with-utf8 (funcall orig name dir pred)))))
        (cond
         ((null r2) r1)                                  ; 보정 불필요
         ((null r1) (if (eq r2 t) t (my/nfc--hfs r2)))   ; 보정이 동작하는 경우
         (t r1))))))                                     ; 양쪽 존재 -> 내장 그대로


;;;; ── 3단계: 경로 진입점 (기본 OFF) ───────────────────────────────────────
;;
;; Finder 더블클릭 / Open With Emacs / Dock 드롭은 `ns-find-file' 이
;; `file-truename' 만 거쳐서 NFD buffer-file-name 을 만든다
;; (nsterm.m:6116 의 [fileName lispString] 에 DECODE_FILE 이 없다).
;; 단 s-o(NSOpenPanel)는 해당 없다 — nsfns.m:1879 가 DECODE_FILE 을 적용한다.
;;
;; **그런데 이득이 v1 이 주장한 것보다 훨씬 작다.**  기본값
;; find-file-existing-other-name=t / buffer-file-numbers-unique=t 에서
;; `find-buffer-visiting' 이 inode 검사까지 하므로, **이미 존재하는 파일**은
;; NFC 로 열든 NFD 로 열든 같은 버퍼를 재사용한다(실측).  두 버퍼가 생기는 건
;; 아직 존재하지 않는 파일뿐이다.  그래서 v1 의 "supersession 경고 + 작업
;; 유실" 서술은 과장이었다.
;;
;; 반대로 전역 `find-file-noselect' advice 는 미존재 NFD 경로 P 를 방문한 뒤
;; `get-file-buffer P' 와 `find-buffer-visiting P' 를 둘 다 nil 로 만든다.
;; ⇒ v2 는 `find-file-noselect' 를 건드리지 않고, 훨씬 좁은 `ns-find-file'
;;   입력 경계만 잡는다.  기본은 그래도 OFF 다.

(defcustom my/nfc-normalize-paths nil
  "Finder 에서 들어온 경로와 `dired-goto-file' 인자를 정규화한다.
기본 nil: 이득이 작고(위 주석) 경계가 좁아 굳이 켤 필요가 없다."
  :type 'boolean :group 'my/nfc)

(defvar ns-input-file)
(defun my/nfc--ns-input-file (&rest _)
  "Finder 가 넘긴 경로 목록을 정규화한다 (`ns-find-file' 직전)."
  (when (and my/nfc-normalize-paths (consp ns-input-file))
    (setq ns-input-file (mapcar #'my/nfc-file-name ns-input-file))))

(defun my/nfc--dired-goto-file-args (args)
  (if my/nfc-normalize-paths
      (cons (my/nfc-file-name (car args)) (cdr args))
    args))


;;;; ── 진단 ────────────────────────────────────────────────────────────────
;;
;; v1 의 진단은 (a) `gui-selection-value' 를 불러 "마지막으로 본 클립보드"
;; 상태를 소비해 **다음 붙여넣기 내용을 바꿨고**, (b) 디스크 실물을 보려고
;; /bin/ls 출력을 줄 단위로 파싱해 개행 포함 파일명을 처리 못 했으며,
;; (c) 끝에 / 가 붙은 디렉터리에서 NOTFOUND 를 냈다.
;; v2 는 상태를 소비하지 않는 `gui-get-selection' 과 `directory-files' 를 쓴다.
;; "Emacs 안에서는 디스크 실물을 볼 수 없다"던 v1 주석도 틀렸다 —
;; file-name-coding-system 을 잠깐 utf-8 로 바인딩하면 된다.

(defun my/nfc--form (s)
  (cond ((not (stringp s)) 'N/A)
        ((not (string-match-p "[^\0-\177]" s)) 'ASCII)
        ((string= s (ucs-normalize-HFS-NFC-string s)) 'NFC)
        ((string= s (ucs-normalize-HFS-NFD-string s)) 'NFD)
        (t 'MIX)))

(defun my/nfc-disk-form (file)
  "FILE 이 디스크에 어떤 형태로 저장돼 있는지 (형태 . 실제이름) 로 돌려준다."
  (let* ((file (directory-file-name (expand-file-name file)))
         (dir (file-name-directory file))
         (target (my/nfc--hfs (file-name-nondirectory file))))
    (cond
     ((file-remote-p file) (cons 'REMOTE nil))
     ((null dir) (cons 'NOTFOUND nil))
     (t (let ((raw (ignore-errors
                     (my/nfc--with-utf8 (directory-files dir nil nil t)))))
          (or (cl-loop for n in raw
                       when (equal (my/nfc--hfs n) target)
                       return (cons (my/nfc--form n) n))
              (cons 'NOTFOUND nil)))))))

(declare-function dired-get-filename "dired" (&optional localp no-error-if-not-filep))
(defun my/nfc-report ()
  "지금 보는 이름 / 클립보드 / 디스크 실물의 정규화 형태를 보고한다.
클립보드 상태를 소비하지 않으므로 이 명령을 실행해도 다음 붙여넣기가 바뀌지 않는다."
  (interactive)
  (let* ((s (or (and (use-region-p)
                     (buffer-substring-no-properties (region-beginning) (region-end)))
                (and (derived-mode-p 'dired-mode) (dired-get-filename nil t))
                buffer-file-name
                (thing-at-point 'filename t)
                ""))
         (clip (my/nfc-raw-clipboard))
         (disk (and (> (length s) 0)
                    (not (file-remote-p s))
                    (ignore-errors (file-exists-p s))
                    (my/nfc-disk-form s))))
    (message "문자열=%s  클립보드=%s  디스크실물=%s  [scope=%s clip=%s]"
             (my/nfc--form s) (my/nfc--form clip)
             (if disk (car disk) "-")
             my/nfc-scope (if my/nfc-normalize-clipboard "on" "off"))))


;;;; ── 설치 / 해제 ─────────────────────────────────────────────────────────
;;
;; 훅 지점: 내부 함수 `gui--selection-value-internal' 이 아니라 공개 함수
;; `gui-selection-value' 에 건다.  내부 함수에 걸면 select.el 의 중복 검사
;; `gui--clipboard-selection-unchanged-p' 가 NFC vs NFD 비교로 실패해
;; kill-ring 에 눈에 구별 안 되는 중복이 쌓이고 내용이 조용히 바뀐다(실측).

(defvar my/nfc--advice-specs
  '((gui-selection-value        :filter-return my/nfc--selection-filter)
    (gui-get-primary-selection  :filter-return my/nfc--selection-filter)
    (dnd-insert-text            :filter-args   my/nfc--dnd-insert-text-args)
    (ns-perform-service         :filter-return my/nfc--ns-service-return)
    (ns-spi-service-call        :before        my/nfc--ns-spi-arg)
    (ns-find-file               :before        my/nfc--ns-input-file)
    (file-name-all-completions  :around        my/nfc--fnac-union)
    (file-name-completion       :around        my/nfc--fnc-merge))
  "즉시 설치하는 advice.  각 함수는 호출 시점에 자기 defcustom 을 본다.")

(defvar my/nfc--deferred-specs
  '((dired dired-goto-file :filter-args my/nfc--dired-goto-file-args)
    (term/xterm xterm-paste :filter-args my/nfc--xterm-paste-args))
  "패키지 로드 후 설치하는 advice.")

(defvar my/nfc--enabled nil
  "설치 상태.  `with-eval-after-load' 훅은 한 번 등록하면 제거할 수 없으므로,
해제 후 해당 패키지가 뒤늦게 로드돼도 advice 가 되살아나지 않도록 이 플래그를
훅 안에서 확인한다 (Codex 지적: 해제 후 term/xterm 을 로드하면 부활했다).")

(defvar my/nfc-command-map)             ; 아래에서 정의 — 전방 참조
(defun my/nfc--owns-key-p ()
  "지금 C-c n 이 **우리 맵**인가.
\"설치 때 우리가 바인딩했다\"는 플래그로는 부족하다 — 설치 후 사용자가 다시
바인딩하면 해제가 그 새 바인딩까지 지운다(Codex 지적, 실측 ignore→nil).
해제 시점의 실제 소유권을 봐야 한다."
  (eq (global-key-binding (kbd "C-c n")) my/nfc-command-map))

(defun my/nfc--install ()
  (setq my/nfc--enabled t)
  (dolist (s my/nfc--advice-specs)
    (if (fboundp (nth 0 s))
        (advice-add (nth 0 s) (nth 1 s) (nth 2 s))
      (lwarn 'my/nfc :warning "%s 없음 — 해당 경계 미설치" (nth 0 s))))
  (dolist (s my/nfc--deferred-specs)
    (let ((feat (nth 0 s)) (fn (nth 1 s)) (how (nth 2 s)) (adv (nth 3 s)))
      (with-eval-after-load feat
        (cond ((not my/nfc--enabled) nil)      ; 해제된 뒤라면 설치하지 않는다
              ((fboundp fn) (advice-add fn how adv))
              (t (lwarn 'my/nfc :warning "%s 없음(패키지 업데이트?) — 미설치" fn)))))))

(defun my/nfc-remove-advice ()
  "이 모듈이 건 advice 와 키 바인딩을 전부 제거한다."
  (interactive)
  (setq my/nfc--enabled nil)
  (dolist (s my/nfc--advice-specs)  (ignore-errors (advice-remove (nth 0 s) (nth 2 s))))
  (dolist (s my/nfc--deferred-specs) (ignore-errors (advice-remove (nth 1 s) (nth 3 s))))
  (when (my/nfc--owns-key-p)
    (ignore-errors (global-unset-key (kbd "C-c n"))))
  (message "my/nfc: 전부 제거"))

(defvar my/nfc-command-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "y") #'my/nfc-yank-raw)
    (define-key m (kbd "n") #'my/nfc-yank-normalized)
    (define-key m (kbd "?") #'my/nfc-report)
    m)
  "C-c n 프리픽스.  한글 IME 에서 안 눌리면 M-x 로 명령명을 직접 부른다(L4).")

;;;###autoload
(defun my/nfc-setup ()
  "이 모듈을 설치한다."
  (when (eq system-type 'darwin)
    (my/nfc--install)
    (let ((cur (global-key-binding (kbd "C-c n"))))
      (if (and cur (not (eq cur my/nfc-command-map)))
          (lwarn 'my/nfc :warning
                 "C-c n 이 이미 %S 에 바인딩돼 있어 건드리지 않는다 — M-x 로 명령을 부르거나 직접 바인딩하라"
                 cur)
        (global-set-key (kbd "C-c n") my/nfc-command-map)))))

(my/nfc-setup)

(provide 'korean-nfc)
;;; korean-nfc.el ends here
