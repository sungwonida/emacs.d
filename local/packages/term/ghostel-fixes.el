;;; ghostel-fixes.el --- ghostel 업스트림 버그 워크어라운드 모음 -*- lexical-binding: t; -*-

;;; Commentary:
;; Purpose
;; -------
;; ghostel의 알려진 업스트림 버그에 대한 init 레벨 워크어라운드.  각 항목은
;; 업스트림 수정이 릴리스되면 제거 가능 — 아래 추적 목록 참고.
;;
;;   1. (3차) 끝공백 커서 클램프 보정: Ink TUI(Claude Code 등)는 끝 공백을
;;      그리지 않고 하드웨어 커서만 옮기는데, ghostel <=0.26.0은 trim된 빈 셀
;;      위의 커서를 줄 끝으로 클램프해 스페이스가 "숨고" 커서가 멈췄다.
;;      → redraw 후 raw 커서 칸(ghostel--cursor-pos)과의 차이만큼 실제 공백을
;;      패딩.  upstream PR #346(v0.34.0)으로 근본 수정됨 — 현재는 deficit이
;;      항상 0인 no-op 보험.
;;   2. (4차) 폴백 글리프 스케일 클램프: 0.27 d28f711이 글리프 스케일 상한을
;;      제거해 폴백 글리프(⎿ U+23BF, ⏺ U+23FA 등)가 셀 높이를 넘고, 0.34
;;      2a39536의 픽셀 정밀 bottom-anchor가 그 ±1px 펄럭임을 매 프레임
;;      vscroll로 흡수해 뷰포트 전체가 출렁인다(스피너 동작 중 "꿈틀").
;;      → anchor 직전에 글리프 줄을 줄 전체 실측으로 균일 높이로 클램프.
;;      upstream 추적: https://github.com/dakra/ghostel/issues/399
;;   3. (4차 보강) anchored 판정 엄격화: +1줄 슬랙 때문에 활성 출력 중 한 줄
;;      위로 스크롤하면 바닥으로 스냅백.  → 엄격 위치 판정으로 교체.
;;      upstream 추적: https://github.com/dakra/ghostel/issues/400
;;   4. (보험) break-glass: (4차)가 패키지 업데이트로 무력화될 때만 주석
;;      해제하는 픽셀 anchor 비활성 스위치.
;;   5. (5차) 잔류 터미널 모드 차단·청소: tmux 등 TUI가 비정상 종료해
;;      DECRST를 못 보내면 모드가 남는다.  두 가지 증상이 같은 뿌리다.
;;      (5a) 잔류 *마우스* 모드 → 셸 프롬프트에서 휠을 굴리면 SGR 리포트가
;;           pty로 새어 "65;50;44M…"이 찍히고 스크롤이 죽는다.
;;      (5b) 잔류 *alt-screen* → alt-screen은 VT 설계상 스크롤백이 없어서,
;;           그 뒤에 띄운 프로그램의 출력이 전부 '현재 한 페이지'에만 그려지고
;;           스크롤백에 안 쌓인다.  결과: copy-mode에서 방향키·휠이 한 화면
;;           밖으로 못 나감.  ※ 앱이 *살아서 정당하게* 켜 둔 alt-screen은 여기
;;           해당 없음(게이트가 막는다) — 그건 (6차)가 따로 다룬다.
;;      → pty 포그라운드가 셸 자신이면(=실행 중인 앱 없음) 마우스 포워딩을
;;      막고, 유휴 시점에 이벤트 모드와 잔류 alt-screen을 DECRST.
;;      이미 물린 버퍼는 C-u M-x my/ghostel-reset-mouse-modes 로 즉시 복구.
;;      업스트림 버그는 아니며(0.35~0.49에 관련 이슈·수정 없음) 실제 터미널도
;;      같은 상황에선 같은 증상 — 표준 처방이 `reset'인 영역의 UX 개선.
;;
;;   6. (6차) 붙여넣기 NFD→NFC 정규화: macOS 파일명은 NFD(자모 분해)라서
;;      Finder에서 복사한 한글을 셸에 붙여넣으면 zsh가 표시폭을 코드포인트별
;;      wcwidth 합(초성2+중성1+종성1)으로 39칸으로 세는데, libghostty-vt는
;;      L+V+T를 한 grapheme으로 묶어 35칸만 전진한다.  zsh가 붙여넣기
;;      하이라이트를 다시 그릴 때 실제 커서 37열에서 CUB 39를 내보내고,
;;      이게 왼쪽 여백에서 잘려 0열부터 덧그려져 프롬프트의 '❯ '를 덮는다.
;;      첫 그리기의 35~36열은 지워지지 않아 쓰레기 두 글자로 남는다.
;;      → 붙여넣기 페이로드를 pty로 보내기 전에 NFC로 정규화.
;;
;; Requirements
;; ------------
;; - ghostel (straight).  모든 블록이 with-eval-after-load 가드라 ghostel이
;;   없으면 무해.  플랫폼 무관(클램프는 graphical frame에서만 의미).
;;
;; Limitations / 업그레이드 체크리스트
;; -----------------------------------
;; - advice 인자 규칙: ghostel 내부 함수에 거는 :before/:after advice는 반드시
;;   `&rest _' 로 남는 인자를 흡수한다.  업스트림이 선택 인자를 늘리면(예:
;;   ghostel--anchor-window 0.32 (window) → 0.36 (window force) → 0.47
;;   (window force following), ghostel--redraw-now 0.39 (buffer force))
;;   advice는 apply로 불리므로 본문의 `ignore-errors' *밖에서*
;;   wrong-number-of-arguments 가 난다.  2026-12-18 실제 사고: 0.68.0으로
;;   올라간 뒤 키 입력 경로(ghostel--on-user-input → (ghostel--anchor-window
;;   nil t))가 매번 이 에러로 끊겨 터미널에 글자가 전혀 안 들어갔다.
;; - 내부 심볼 의존: ghostel--redraw-now(구 ghostel--delayed-redraw),
;;   ghostel--cursor-pos, ghostel--cursor-char-pos,
;;   ghostel--buffer-editable-p((3차) 전용 — 0.39.0에서 사라졌고 그래서 (3차)는
;;   그 뒤로 꺼져 있다. 의도된 상태), ghostel-foreground-pid /
;;   ghostel-command-running-p((5차) — 네이티브 PTY에서 포그라운드 판정),
;;   ghostel--anchor-window, ghostel--window-anchored-p, ghostel--input-mode,
;;   ghostel--pixel-anchor-supported-p, ghostel--forward-scroll-event,
;;   ghostel--mouse-tracking-active-p(>=0.42.0 제거됨 — 없으면 조용히 생략),
;;   ghostel--write-vt(구 ghostel--write-input), ghostel--mode-enabled.
;;   소실 시 lwarn으로 알림.
;; - (5차)는 macOS에서 ghostel이 셸을 /usr/bin/login 래퍼로 띄우는 것에 의존해
;;   fg pgrp 기준선을 잡는다.  기동 방식이 바뀌어도 기준선이 자기교정되므로
;;   무해하지만, 마우스 포워딩이 이상하면 M-x my/ghostel-reset-mouse-modes 로
;;   즉시 복구하고 my/ghostel-mouse-forward-require-command 를 nil로 두면 된다.
;; - 렌더러 display prop 모양 ((min-width (N)) (height S))이 바뀌면 (4차)는
;;   조용히 no-op → 출렁임 재발 시 break-glass 활성화 후 재진단.
;; - 폰트/배율 변경 후엔 M-x my/ghostel-clamp-reset-cache.
;;
;; History: 2026-06 ghostel 0.26→0.34 업그레이드 전후 이슈를 배치/GUI A/B
;; 실측으로 진단·검증해 작성.  상세 검증 수치는 아래 각 블록 주석 참고.

;;; Code:

;;; --- (3차) ghostel: Ink TUI(Claude Code 등)에서 끝 공백이 "숨고" 커서가 멈추는 문제 보정 ---
;;; 원인: Ink는 입력줄을 끝 공백을 잘라낸(trim) 채로 그리고, 캐럿은 하드웨어
;;; 커서 이동(CUF/CUB)으로만 알린다. ghostel(<=0.26.0)은 trim된 빈 셀 위의
;;; 커서를 줄 끝(eol)으로 클램프한다(Renderer.zig positionCursorByCell의 @min).
;;; 해법: redraw 직후, 터미널 raw 커서 칸(ghostel--cursor-pos의 COL)이
;;; 버퍼 줄 폭보다 크면 그 차이만큼 실제 공백을 eol에 채워서 point와
;;; ghostel--cursor-char-pos가 진짜 캐럿 칸에 앉게 한다.
;;; (vterm은 C의 goto_col이 같은 방식으로 이미 패딩하므로 이 버그가 없음.
;;;  ghostel을 PR #346 포함 버전(>=0.34.0)으로 올리면 deficit이 항상 0이라
;;;  이 advice는 자동으로 no-op — 보험으로 남겨 둠.)
(with-eval-after-load 'ghostel
  (defun my/ghostel--pad-hidden-tail (buffer &rest _)
    "redraw 후 BUFFER에서 trim된 끝 빈 칸을 실제 공백으로 채워 커서를 복원.
`ghostel--redraw-now' 의 선택 인자(0.39.0부터 FORCE)는 &rest 로 흡수한다."
    ;; process-filter 꼬리에서 실행 — 어떤 에러도 출력 처리를 끊으면 안 됨.
    (ignore-errors
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (and (derived-mode-p 'ghostel-mode)
                     ;; 이 가드는 *일부러* 옛 이름만 본다: 0.39.0(9e8460a)에서
                     ;; `ghostel--terminal-input-mode-p' 로 이름이 바뀌어 그
                     ;; 뒤로는 항상 nil → 이 보정은 0.39+에서 꺼져 있다.
                     ;; 되살리지 말 것 — 렌더러가 0.34부터 커서 밑 빈 칸을
                     ;; 직접 채우는데, 이 함수는 폭을 `string-width' 로 재서
                     ;; 터미널 셀 폭과 어긋나는 글자(❤️ = 터미널 2칸, Emacs
                     ;; 1칸)에서 가짜 공백을 넣고 커서를 한 칸 민다(0.68.0
                     ;; batch 실측, 2026-12-18 교차검증에서 발견).
                     (fboundp 'ghostel--buffer-editable-p)
                     (ghostel--buffer-editable-p) ; copy/emacs/line 모드 제외
                     (consp ghostel--cursor-pos)
                     (integerp ghostel--cursor-char-pos))
            (let* ((cx (car ghostel--cursor-pos)) ; 터미널 raw 커서 칸(0-based)
                   (cpos ghostel--cursor-char-pos)
                   (deficit
                    (save-excursion
                      (goto-char cpos)
                      ;; 클램프는 eol에서만 발생. 줄 중간이면 손대지 않는다.
                      (if (eolp)
                          (- cx (string-width
                                 (buffer-substring-no-properties
                                  (line-beginning-position) (point))))
                        0))))
              (when (> deficit 0)
                (let ((inhibit-read-only t)
                      (inhibit-modification-hooks t)
                      (at-cursor (= (point) cpos))
                      (wins (seq-filter
                             (lambda (w) (= (window-point w) cpos))
                             (get-buffer-window-list buffer nil t))))
                  (save-excursion
                    (goto-char cpos)
                    (insert (make-string deficit ?\s))
                    (setq ghostel--cursor-char-pos (point)))
                  ;; redraw가 point를 커서에 두었던 경우에만 따라가 준다
                  ;; (preedit anchor/emacs-mode 등 예외 위치는 건드리지 않음).
                  (when at-cursor (goto-char ghostel--cursor-char-pos))
                  (dolist (w wins)
                    (set-window-point w ghostel--cursor-char-pos))))))))))
  ;; depth -100: 같은 함수의 :after 중 가장 먼저 실행 →
  ;; 뒤따르는 my/ns-preedit--ghostel-reanchor가 보정된
  ;; ghostel-cursor-point(=ghostel--cursor-char-pos)를 보게 한다.
  (advice-add (if (fboundp 'ghostel--redraw-now)
                  'ghostel--redraw-now
                'ghostel--delayed-redraw)
              :after #'my/ghostel--pad-hidden-tail
              '((depth . -100))))

;;; --- (4차) ghostel 0.34: 폴백 글리프 스케일 클램프 — 스피너 viewport 출렁임 제거 ---
;;; 증상: Claude Code 스피너(✻ Running…) 동작 중 뷰포트 전체가 프레임마다
;;; 1~2px 아래위로 출렁임(0.26에는 없던 회귀). 원인은 두 변경의 합작(실측):
;;;  (a) d28f711(0.27): Renderer.zig adjustGlyph의 claim-loop 개편으로 글리프
;;;      스케일 '상한'이 사라짐 — scale = max(min(scale_w, scale_h), floor)에
;;;      ceiling이 없어 폴백 폰트 글리프가 셀보다 커진다. ⎿ U+23BF(BIZ
;;;      UDGothic 폴백)는 display ((min-width (3)) (height 1.0769…)) →
;;;      14px 그리드(D2Coding-12)에서 15px 줄, ⏺ U+23FA(STIX Two Math)도 동일.
;;;      스피너 글자 자체(· ✢ ✳ ✶ ✻ ✽ *)는 전부 D2Coding 커버 → 항상 14px.
;;;  (b) 2a39536(0.34): 매 redraw 픽셀 정밀 bottom-anchor — "⎿ Running…" 줄이
;;;      프레임마다 그려졌다/지워졌다 하며 줄높이가 ±1px 펄럭이면 anchor가
;;;      그 차이를 vscroll로 흡수해 뷰포트 전체가 같이 움직인다.
;;; 해법: 글리프가 있는 줄의 display height 스케일을 "줄 전체 실측"으로 기본
;;; 줄높이 안에 들어올 때까지 줄여 모든 줄을 균일(14px)하게 만든다.
;;; → 픽셀 anchor는 켠 채 유지(픽셀 정밀 바닥 정렬). anchor를 끄는 우회의
;;; 부작용(바닥 틈 최대 13px, 한 줄 위 스크롤 스냅백)이 아예 생기지 않는다.
;;;
;;; 측정 원리(이전 실패작의 교훈):
;;;  * 글리프 런만 재면 안 된다 — col-0의 ⏺ 같은 배치에서 런 단독 측정은
;;;    13px("맞음")인데 줄 전체는 15px로 실현된다(베이스라인 정렬에 의한 줄
;;;    성장은 런 범위 측정에 안 잡힘). 반드시 줄 전체 bol..min(point-max,1+eol).
;;;  * "맞음" 판정은 절대 캐시하지 않는다(문맥 의존 → 캐시 오염). 캐시에는
;;;    (글리프 . 원본스케일) → 지금까지의 '최소 안전 스케일'만 단조 감소로
;;;    기록하고, 글리프 줄은 매 패스 재실측한다(글리프 줄은 소수 → ~수십 µs).
;;;  * window-text-pixel-size는 창의 현재 vscroll만큼 측정 높이를 깎아
;;;    돌려준다(실측: vscroll=3이면 15px 줄이 12px로 측정). 이 advice는
;;;    anchor 직전에 돌아 직전 redraw의 vscroll이 남아 있으므로 측정 전에
;;;    0으로 리셋한다(anchor가 어차피 바로 다시 계산).
;;;  * 넘치는 줄의 런을 '합동'으로 줄이지 않는다(2026-11-16 개정). 예전에는
;;;    한 줄의 모든 런을 함께 ×0.85 하고 그 결과를 글리프별 전역 캐시에
;;;    남겼다 — 한 글리프 때문에 넘친 줄의 무고한 이웃까지 줄어들고, 그 값이
;;;    다른 줄에 선적용되어 새 글리프와 만날 때마다 한 단계씩 더 내려갔다
;;;    (래칫: 0.8235→0.70→0.595→0.506→0.5). NFD 한글 파일명(`ls' 출력)이
;;;    음절마다 다른 크기로 작아지던 원인. 줄 높이는 글리프들의 (최대 ascent
;;;    + 최대 descent)라서 "줄이 맞는다 = 각 런이 혼자서 맞는다"이므로, 런을
;;;    모두 숨기고 하나씩만 보이게 해 줄을 키운 런만 줄인다
;;;    (`my/ghostel--clamp-line-runs'). 런을 다 숨겨도 넘치는 줄(스펙 없는
;;;    글자가 높이를 지배)과 하한까지 줄여도 혼자 넘치는 런은 건드리지
;;;    않는다 — 예전에는 이런 줄의 런이 하한까지 내려가 캐시를 오염시켰다.
;;;    그런 줄은 `my/ghostel--clamp-unfixable'에 기억해 재판정을 건너뛴다.
;;;  * 숨길 때 가로 폭은 유지한다(`my/ghostel--hide-run'). 폭 없이 숨기면
;;;    창 오른쪽 밖으로 잘려 있던 글자가 당겨져 들어와 판정이 틀어진다.
;;; 검증(전부 별도 -Q GUI 프로세스 + 실제 0.34 모듈, 합성 스피너 드라이버):
;;; stock은 vscroll 펄럭임 재현 → 클램프 후 완전 고정(504샘플 비트 동일),
;;; 전 줄 14px. 레이아웃 매트릭스(col-0/단독/들여쓰기/한 줄 2글리프/한글
;;; 인접) 전부 통과, 캐시 오염 없음. 위 preedit·Ink advice와 동시 적용 검증.
;;; 비용 평균 0.33ms/redraw(글리프 빽빽한 스크롤백은 2~3ms — 33ms 주기 대비
;;; 체감 없음).
;;; 2026-11-16 개정 재검증(docs/ghostel-nfd-hangul/, 같은 방식): 스피너
;;; 드라이버에서 stock은 vscroll 5↔6 펄럭임 재현 → 개정 전·후 모두 고정(전 줄
;;; 14px); 레이아웃 매트릭스는 개정 전과 줄 높이·스케일·캐시가 완전히 동일;
;;; NFD 한글 + ⏺/⎿ 혼합 줄에서 개정 전은 한글이 0.595~0.70(AppleGothic이면
;;; 0.63~0.875)으로 갈리고 개정 후는 균일(0.70 / 0.875). 측정 도중 error/quit을
;;; 주입해도 숨겨진 채 남는 런 없음. gpt-6.1-sol/terra, opus 5.5 교차검증 반영.
;;; 알려진 한계(개정 전부터): 캐시 키가 글리프 문자열뿐이라 같은 글리프가 다른
;;; face·칸 수에서 더 작게 판정되면 그 값이 공유된다; 런이 빽빽한 화면(마지막
;;; 250줄에 런 ~2000개 이상)은 redraw당 33ms를 넘는다.
;;; 주의: 내부 심볼 의존 — ghostel--anchor-window(advice 대상; 없으면 lwarn),
;;; 렌더러 display prop 모양 ((min-width (N)) (height S))(바뀌면 조용히 no-op
;;; → 출렁임 재발, 아래 break-glass 활성화). 폰트/배율 변경 후엔
;;; M-x my/ghostel-clamp-reset-cache.

(defconst my/ghostel--glyph-min-scale 0.5
  "글리프 축소 하한.  이 값 밑으로는 절대 줄이지 않는다.

없으면 폭주한다: 캐시는 단조 감소인데 렌더러가 프롭을 다시 쓰지 않는 줄에서는
클램프가 *자기 출력*을 다음 회차의 \"원본 스케일\"로 다시 읽어, 줄 높이가 런
축소로 절대 안 잡히는 줄(높이를 지배하는 글자에 display 스펙이 없는 경우)에서는
매 redraw마다 ×0.85가 무한 반복된다.  실측(2026-09-06): 캐시 743개 중 570개가
1.5e-323(=0)까지 내려가 U+F8FF(애플 로고)가 화면에서 아예 사라져 있었고,
한글 음절은 0.8235→0.7→0.595→0.5057→…로 내려가는 중이었다(스크린샷의
\"작고 띄엄띄엄한 한글\").  0.5는 셀 안에서 아직 읽히는 최소치.")

(defconst my/ghostel--glyph-broken-scale 0.05
  "이 값 밑의 스케일은 렌더러가 낸 값이 아니라 옛 폭주의 잔재로 간주해 되살린다.
렌더러 정상 출력은 0.4~0.9 범위였다(실측) — 0.05 밑은 1e-300대의 붕괴값뿐이라
정상값을 잘못 올릴 위험이 없다.  `my/ghostel--glyph-min-scale'(축소 하한)과
역할이 다르다: 이쪽은 *복구* 임계값이다.")

(defvar my/ghostel--glyph-safe-scale (make-hash-table :test 'equal)
  "글리프문자열 → 도출된 가장 작은 안전 스케일(수).

키에 렌더러 원본 스케일을 넣지 않는다: 그 값이 클램프 자신의 이전 출력일 수
있어(위 참조) 키 공간이 폭발하고 폭주가 감춰진다.  \"이 스케일로 맞음\"(t)
판정은 여전히 절대 넣지 않는다 — 캐시 오염 교훈.")

(defun my/ghostel-clamp-reset-cache ()
  "글리프 스케일 캐시 초기화 (폰트/배율 변경 후 호출).
이후에 그려지는 줄에만 효과가 있다 — 이미 그려진 줄의 줄어든 스케일은 버퍼의
텍스트 속성에 남아 있고 클램프는 스케일을 올리지 않는다(터미널 버퍼를 새로
열거나 Emacs를 재시작해야 깨끗해진다)."
  (interactive)
  (clrhash my/ghostel--glyph-safe-scale)
  (when (boundp 'my/ghostel--clamp-unfixable)
    (clrhash my/ghostel--clamp-unfixable)))

(defsubst my/ghostel--glyph-run-scale (disp)
  "DISP가 ghostel 렌더러의 글리프 보정 spec이면 그 height 스케일을 반환.
렌더러는 정확히 ((min-width (N)) (height S)) 꼴만 쓴다(Renderer.zig
adjustGlyph). (space :width 0)(claim된 칸)이나 다른 display는 건드리지 않는다."
  (and (consp disp)
       (consp (car-safe disp))          ; spec 리스트 꼴만
       (assq 'min-width disp)
       (let ((spec (assq 'height disp)))
         (and (consp spec) (numberp (cadr spec)) (cadr spec)))))

(defsubst my/ghostel--set-run-scale (start end disp new-scale)
  "START..END 런의 display DISP에서 height만 NEW-SCALE로 바꾼 사본을 적용.
NEW-SCALE은 `my/ghostel--glyph-min-scale' 밑으로 내려가지 않는다.
실제로 적용된 스케일을 반환한다(하한에 걸렸는지 호출부가 알 수 있게)."
  (let ((new (copy-tree disp))
        (scale (max new-scale my/ghostel--glyph-min-scale)))
    (setcar (cdr (assq 'height new)) scale)
    (put-text-property start end 'display new)
    scale))

(defvar my/ghostel--clamp-joint-fallbacks 0
  "런별 단독 판정 후에도 줄이 넘쳐 합동 축소로 넘어간 횟수(진단용).
정상이면 0이다.  0이 아니면 \"줄 높이 = 런별 높이의 최댓값\" 가정이 깨진
배치가 있다는 뜻 — 그 줄은 예전 방식(합동 축소, 캐시 기록 없음)으로 처리됐다.")

(defvar my/ghostel--clamp-unfixable (make-hash-table :test 'eq :weakness 'key)
  "런을 줄여도 줄 높이가 안 잡힌다고 판정된 줄의 기억: display 객체 → (창 . 줄높이).
키는 그 줄 한 런의 display 값(객체 동일성).  렌더러는 줄을 다시 쓸 때마다 새
객체를 만들므로 줄 내용이 바뀌면 자동으로 무효가 되고, 약한 키라 옛 객체와
함께 사라진다.  이게 없으면 그런 줄(예: 하한까지 줄여도 넘치는 폴백 폰트,
스펙 없는 키 큰 글자)을 매 redraw·매 키 입력마다 런별로 다시 판정한다.")

(defsubst my/ghostel--line-px (win bol eol limit)
  "WIN에서 BOL..EOL 줄(개행 포함) 전체의 픽셀 높이."
  (cdr (window-text-pixel-size win bol (min limit (1+ eol)))))

(defsubst my/ghostel--hide-run (start end disp)
  "START..END 런을 측정에서 빼되 가로 폭은 유지한다.
런의 display DISP를 같은 칸 수의 빈칸 `(space :width N)'으로 바꾼다(N은
DISP의 min-width — 칸 수 또는 픽셀).  폭 없이 숨기면 뒤 글자들이 왼쪽으로 당겨져, 창 오른쪽
밖으로 잘려 있던 글자가 측정에 들어온다(잘린 글자는 줄 높이에 안 잡힌다).
빈칸 높이는 1px로 고정해(`:height (1)') 그 자리의 face(overline·box 등)가
무엇이든 줄을 키우지 않게 한다.  런마다 새 리스트를 만든다 — 이웃 런과
`eq'인 값을 쓰면 하나의 빈칸으로 합쳐져 폭이 줄어든다."
  (put-text-property
   start end 'display
   (list 'space
         ;; min-width 값은 0.59까지 (N)=칸 수, 0.60부터 ((PX))=픽셀
         ;; (Renderer.zig adjustGlyph).  space :width 는 수=칸, (PX)=픽셀이라
         ;; 한 겹만 벗기면 양쪽 다 그대로 넘길 수 있다.  예전처럼 수만 받으면
         ;; 0.60+에서 폭이 0이 되어 위에 적은 판정 오류가 그대로 난다.
         :width (let ((w (car-safe (cadr (assq 'min-width disp)))))
                  (cond ((numberp w) w)
                        ((and (consp w) (numberp (car w)) (null (cdr w))) w)
                        (t 0)))
         :height (list 1))))

(defun my/ghostel--clamp-line-runs (win bol eol limit h runs)
  "넘치는 줄의 RUNS를 런별 단독 판정으로 줄인다.
RUNS는 ((START END KEY) ...).  줄 높이는 그 줄 글리프들의 (최대 ascent +
최대 descent)라서, 줄이 H 안에 드는 것은 각 런이 *혼자서* 드는 것과 같다.
그래서 런을 모두 숨긴 뒤(`my/ghostel--hide-run', 폭은 유지) 하나씩만 보이게
해 그 런이 줄을 키우는지 실측한다.
줄을 키운 런만 줄어들고, 같은 줄의 무고한 런은 건드리지 않는다.

반환값은 (OK . SHRUNK).  SHRUNK는 축소된 런의 ((KEY . 새스케일) ...)로
호출부가 캐시에 기록한다.  OK는 모든 런이 혼자서는 H 안에 들게 됐다는 뜻.
런을 다 숨겨도 줄이 넘치면(높이를 display 스펙 없는 글자가 지배) 아무것도
바꾸지 않고, 하한까지 줄여도 혼자 넘치는 런은 원래 스케일로 되돌린다 —
두 경우 모두 OK는 nil이다(런을 더 줄여 봐야 줄 높이가 안 잡힌다)."
  (let* ((inhibit-quit t)               ; 숨긴 채로 C-g에 끊기면 안 된다(짧고 유한)
         (n (length runs))
         (orig (make-vector n nil))     ; 들어올 때의 display 값
         (result (make-vector n nil))   ; 나갈 때 복원할 display 값
         (shrunk nil)
         (ok nil)
         (i 0))
    (dolist (r runs)
      (let ((disp (get-text-property (nth 0 r) 'display)))
        (aset orig i disp)
        (aset result i disp))
      (setq i (1+ i)))
    ;; 어떤 경로로 빠져나가도 런이 숨겨진 채 남으면 안 된다.
    (unwind-protect
        (progn
          (setq i 0)
          (dolist (r runs)
            (my/ghostel--hide-run (nth 0 r) (nth 1 r) (aref orig i))
            (setq i (1+ i)))
          (when (<= (my/ghostel--line-px win bol eol limit) h)
            (setq ok t i 0)
            (dolist (r runs)
              (let* ((s (nth 0 r)) (e (nth 1 r))
                     (disp (aref orig i))
                     (scale (my/ghostel--glyph-run-scale disp))
                     (start-scale scale)
                     (iter 0)
                     (fits nil))
                (put-text-property s e 'display disp)
                (setq fits (<= (my/ghostel--line-px win bol eol limit) h))
                (while (and (not fits) (< iter 8)
                            (> scale my/ghostel--glyph-min-scale))
                  (setq scale (my/ghostel--set-run-scale s e disp (* scale 0.85))
                        iter (1+ iter)
                        fits (<= (my/ghostel--line-px win bol eol limit) h)))
                (if fits
                    (progn
                      (aset result i (get-text-property s 'display))
                      (when (< scale start-scale)
                        (push (cons (nth 2 r) scale) shrunk)))
                  ;; 하한까지 줄여도 혼자 넘친다 — 줄여 봐야 줄 높이가 안
                  ;; 잡히니 원래 스케일로 두고(result는 그대로) 캐시에도
                  ;; 남기지 않는다.
                  (setq ok nil))
                (my/ghostel--hide-run s e disp))
              (setq i (1+ i)))))
      (setq i 0)
      (dolist (r runs)
        (put-text-property (nth 0 r) (nth 1 r) 'display (aref result i))
        (setq i (1+ i))))
    (cons ok shrunk)))

(defun my/ghostel--clamp-glyph-scales (&optional window force following &rest _)
  "WINDOW 뷰포트의 ghostel 글리프 display 스케일을 줄 단위 실측으로 클램프.
글리프 런이 있는 각 줄의 전체 픽셀 높이가 기본 줄높이를 넘으면, 그 줄을
키운 런만 골라(`my/ghostel--clamp-line-runs') 0.85배씩 줄인다.
FORCE·FOLLOWING은 `ghostel--anchor-window' 의 인자(0.36, 0.47에 추가)이고 그
뒤에 더 늘어도 &rest 로 흡수한다 — 안 그러면 키 입력마다
wrong-number-of-arguments 로 입력이 끊긴다.
anchor가 스스로 물러나는 경우(copy 모드처럼 터미널이 얼어 있거나, FORCE·
FOLLOWING 없이 창이 출력을 따라가는 중이 아님)에는 아무것도 하지 않는다 —
아래에서 vscroll을 0으로 되돌리는데 anchor가 다시 잡아 주지 않으면 뷰포트가
한 줄 미만으로 튄다."
  ;; redraw 경로(:before ghostel--anchor-window)에서 실행 —
  ;; 어떤 에러도 출력 처리/anchoring을 끊으면 안 됨.
  (ignore-errors
    (when-let* ((win (or window (selected-window)))
                ((window-live-p win))
                (buf (window-buffer win)))
      (with-current-buffer buf
        (when (and (derived-mode-p 'ghostel-mode)
                   ;; `ghostel--anchor-window' 의 진입 조건과 같게 둔다(0.68.0).
                   (or (not (fboundp 'ghostel--terminal-live-p))
                       (ghostel--terminal-live-p))
                   (or force following
                       (not (fboundp 'ghostel--window-follows-p))
                       (ghostel--window-follows-p win)))
          (with-silent-modifications
            ;; vscroll 잔존분이 측정을 오염시키므로 먼저 0으로(위 주석 참조).
            (when (> (window-vscroll win t) 0)
              (set-window-vscroll win 0 t))
            (let* ((h (window-default-line-height win))
                   (limit (point-max))
                   ;; 렌더러가 props를 다시 쓰는 곳은 끝부분 뷰포트뿐.
                   ;; 스크롤백으로 밀린 줄은 뷰포트에 있을 때 이미 클램프됨.
                   (start (save-excursion (goto-char limit)
                                          (forward-line -250) (point))))
              (save-excursion
                (goto-char start)
                (while (< (point) limit)
                  (let* ((bol (point))
                         (eol (line-end-position))
                         (runs nil))    ; ((start end 키) ...)
                    ;; 1) 이 줄의 글리프 런 수집 + 캐시된 안전 스케일 선적용
                    (let ((p bol))
                      (while (< p eol)
                        (let* ((disp (get-text-property p 'display))
                               (end (min eol (or (next-single-property-change
                                                  p 'display nil eol)
                                                 eol)))
                               (scale (my/ghostel--glyph-run-scale disp)))
                          (when scale
                            ;; 이전(하한 없던) 버전이 0까지 줄여놓은 잔재를 되살린다.
                            ;; 렌더러는 뷰포트 끝부분만 프롭을 다시 쓰므로, 스크롤백
                            ;; 으로 밀린 줄은 스스로 복구되지 않는다.
                            (when (< scale my/ghostel--glyph-broken-scale)
                              (my/ghostel--set-run-scale
                               p end disp my/ghostel--glyph-min-scale)
                              (setq disp (get-text-property p 'display)
                                    scale my/ghostel--glyph-min-scale))
                            (let* ((key (buffer-substring-no-properties p end))
                                   (hit (gethash key my/ghostel--glyph-safe-scale)))
                              (when (and (numberp hit) (< hit scale))
                                (my/ghostel--set-run-scale p end disp hit))
                              (push (list p end key) runs)))
                          (setq p end))))
                    ;; 2) 런이 있는 줄만: 줄 전체 실측 → 초과 시 런별 단독 판정
                    (when (and runs
                               (> (my/ghostel--line-px win bol eol limit) h))
                      (let ((memo (gethash (get-text-property (nth 0 (car runs)) 'display)
                                           my/ghostel--clamp-unfixable)))
                        ;; 이미 "못 고치는 줄"로 판정했고 그 뒤로 안 바뀐 줄은 건너뛴다.
                        (unless (and memo (eq (car memo) win) (eql (cdr memo) h))
                          (let ((res (my/ghostel--clamp-line-runs
                                      win bol eol limit h runs)))
                            ;; 3) 글리프 → 최소 안전 스케일 기록(단조 감소만 허용).
                            ;;    단독 판정으로 줄어든 런만 들어오므로 같은 줄의
                            ;;    이웃 탓에 내려간 값은 섞이지 않는다.  키는 여전히
                            ;;    글리프 문자열뿐이라, 같은 글리프가 다른 face
                            ;;    (overline·box)나 다른 칸 수로 더 작게 판정되면 그
                            ;;    값이 평범한 쪽에도 선적용된다(개정 전부터의 한계).
                            (dolist (s (cdr res))
                              (let ((old (gethash (car s) my/ghostel--glyph-safe-scale)))
                                (when (or (not (numberp old)) (< (cdr s) old))
                                  (puthash (car s) (cdr s) my/ghostel--glyph-safe-scale))))
                            ;; 4) 각 런이 혼자서는 맞는데 합치면 넘친다 — 가정이 깨진
                            ;;    배치.  줄 높이 균일(출렁임 방지)이 우선이므로 예전
                            ;;    방식으로 합동 축소하되, 누구 탓인지 모르니 캐시에는
                            ;;    남기지 않는다.
                            (when (and (car res)
                                       (> (my/ghostel--line-px win bol eol limit) h))
                              (let ((iter 0) (progressed t))
                                (setq my/ghostel--clamp-joint-fallbacks
                                      (1+ my/ghostel--clamp-joint-fallbacks))
                                (while (and (< iter 8) progressed
                                            (> (my/ghostel--line-px win bol eol limit) h))
                                  (setq progressed nil)
                                  (dolist (r runs)
                                    (let ((disp (get-text-property (nth 0 r) 'display)))
                                      (when-let* ((cur (my/ghostel--glyph-run-scale disp)))
                                        (when (> cur my/ghostel--glyph-min-scale)
                                          (let ((applied (my/ghostel--set-run-scale
                                                          (nth 0 r) (nth 1 r) disp (* cur 0.85))))
                                            (when (< applied cur) (setq progressed t)))))))
                                  (setq iter (1+ iter)))))
                            ;; 5) 그래도 넘치면 이 줄은 런으로 못 고친다 — 기억해 두고
                            ;;    줄이 다시 쓰일 때까지 재판정하지 않는다.
                            (when (> (my/ghostel--line-px win bol eol limit) h)
                              (puthash (get-text-property (nth 0 (car runs)) 'display)
                                       (cons win h)
                                       my/ghostel--clamp-unfixable))))))
                    (goto-char (min limit (1+ eol)))))))))))))

(with-eval-after-load 'ghostel
  (if (fboundp 'ghostel--anchor-window)
      (advice-add 'ghostel--anchor-window :before #'my/ghostel--clamp-glyph-scales)
    (lwarn 'my/ghostel :warning
           "ghostel--anchor-window 없음(패키지 업데이트?) — 글리프 클램프 미설치, 스피너 출렁임 재발 가능")))

;;; --- (4차 보강) ghostel: anchored 판정의 +1 슬랙 스냅백 코너 제거 ---
;;; 2026-12-18 개정(0.68.0 대응): 예전에는 업스트림 판정을 *통째로 대체*했다.
;;; 그 뒤 업스트림 판정에 조건이 늘어서(0.47~: `ghostel--window-follows-p' —
;;; region이 활성이면 따라가지 않음, emacs 모드는 point가 라이브 커서 위일 때만,
;;; line 모드는 라이브 가장자리일 때만; 커서 클램프 anchor) 통째 대체는 그걸
;;; 전부 무시하게 된다.  실측(batch, 0.68.0)으로 어긋난 두 경우:
;;;  * region을 잡은 창(0.68은 mark가 켜지면 copy 모드로 들어간다) —
;;;    업스트림 nil, 옛 대체판 t.  copy 모드에서는 redraw 자체가 멈춰 있어
;;;    이 경우의 실해는 확인하지 못했다.
;;;  * emacs 모드에서 point가 라이브 커서 위 — 업스트림 t(출력을 따라감),
;;;    옛 대체판 nil(절대 안 따라감).
;;; → 이제는 업스트림 판정을 먼저 통과한 창에만 엄격 기하 판정을 *추가로*
;;; 건다(결과는 항상 업스트림의 부분집합).  업스트림이 인정하는 커서 클램프
;;; anchor(window-start가 정확히 라이브 커서 줄)는 기하 한계 위에서 시작할 수
;;; 있으므로 그대로 통과시킨다 — 안 그러면 그런 창이 출력을 못 따라간다.
;;; 기하 판정 자체는 0.34에서 GUI 실측한 그대로다(픽셀 anchor 계산식
;;; `ghostel--pixel-anchor' 는 0.34와 0.68이 동일).  다만 0.68 GUI에서 다시
;;; 실측하지는 못했다 — 터미널이 새 출력을 안 따라가면(입력하면 다시 붙음)
;;; `my/ghostel-strict-anchored' 를 nil로 두어 업스트림 판정만 쓸 것.
(defcustom my/ghostel-strict-anchored t
  "非nil이면 ghostel의 anchored 판정에서 1줄 슬랙을 없앤다.
nil이면 업스트림 `ghostel--window-anchored-p' 판정을 그대로 쓴다(활성 출력 중
한 줄 위로 스크롤하면 바닥으로 스냅백하는 코너가 돌아온다)."
  :type 'boolean
  :group 'ghostel)

(with-eval-after-load 'ghostel
  (if (and (fboundp 'ghostel--window-anchored-p)
           (boundp 'ghostel--input-mode)
           (boundp 'ghostel--pixel-anchor-supported-p))
      (progn
        (defun my/ghostel--window-anchored-p-strict (orig window &optional body-pixel-height &rest rest)
          "`ghostel--window-anchored-p'의 엄격판 — 1줄 슬랙 없음.
업스트림 판정(ORIG)이 참인 창 중에서 `window-start' 가 엄격한 바닥 범위
안에 있는 것만 anchored로 본다.  커서 클램프 anchor는 예외로 통과.
`my/ghostel-strict-anchored' 가 nil이면 업스트림 판정 그대로."
          (and (apply orig window body-pixel-height rest)
               (with-current-buffer (window-buffer window)
                 (or
                  (not my/ghostel-strict-anchored)
                  ;; 업스트림의 커서 클램프 절(ghostel--anchor-window 참고).
                  (and (bound-and-true-p ghostel--cursor-char-pos)
                       (not (eq ghostel--input-mode 'line))
                       (eql (window-start window)
                            (save-excursion
                              (goto-char ghostel--cursor-char-pos)
                              (line-beginning-position))))
                  (let* ((dlh (max 1.0 (float (with-selected-window window
                                                 (default-line-height)))))
                         (lines (if body-pixel-height
                                    (/ (float body-pixel-height) dlh)
                                  (with-selected-window window (window-screen-lines))))
                         (n (if (and ghostel--pixel-anchor-supported-p
                                     (display-graphic-p (window-frame window)))
                                (ceiling lines)   ; 픽셀 anchor: ≤ ceil 줄 + vscroll
                              (floor lines))))    ; vscroll-0 폴백: 정확히 floor 줄
                    (save-excursion
                      (goto-char (point-max))
                      (forward-line (- n))
                      (>= (window-start window) (point))))))))
        (advice-add 'ghostel--window-anchored-p :around
                    #'my/ghostel--window-anchored-p-strict))
    (lwarn 'my/ghostel :warning
           "ghostel--window-anchored-p/내부 변수 없음(패키지 업데이트?) — 엄격 anchored 판정 미설치(한 줄 위 스크롤 스냅백 가능)")))

;;; --- (보험) ghostel break-glass: 픽셀 bottom-anchor 끄기 (평소엔 주석 유지) ---
;;; 위 (4차) 클램프가 무력화됐을 때만(패키지 업데이트로 내부 심볼/prop 모양
;;; 변경 → lwarn 경고 또는 출렁임 재발) 주석 해제하는 비상 스위치.
;;; 효과: ghostel--anchor-window가 0.26식 라인 단위 anchoring으로 복귀
;;; (window-start 줄 경계 + vscroll 0 고정) → 줄높이 펄럭임이 vscroll로
;;; 번지지 않아 뷰포트 출렁임 정지.
;;; 대가(이 모드의 내재 한계): 바닥 정렬이 줄 단위가 되어 내용이 창 바닥에서
;;; 최대 (1- 기본줄높이) = 13px 떠 보일 수 있음. 스냅백은 위 (4차 보강) 엄격
;;; 판정이 함께 설치돼 있으면 이 모드에서도 발생하지 않는다(e2e 실측) —
;;; 반드시 함께 둘 것. 또한 upstream #384(아이콘/CJK 대량 출력 시 뷰포트
;;; 오배치)가 픽셀 anchor의 도입 동기였으므로 클램프 없이 장기 사용은 비추천.
;;; ghostel--pixel-anchor-supported-p는 defconst지만 with-eval-after-load가
;;; 패키지 재로드 때마다 다시 실행되므로 setq override가 유지된다.
;;; 주의: 실행 중 세션에서 eval로 활성화하면 창 본문높이가 줄높이 정배수가
;;; 아닌 창은 그 순간 바닥 추적이 잠시 멈춤 — 터미널에 아무 키나 입력하면
;;; 즉시 재고정. init.el 주석 해제 후 재시작 경로에는 해당 없음.
;; (with-eval-after-load 'ghostel
;;   (if (boundp 'ghostel--pixel-anchor-supported-p)
;;       (setq ghostel--pixel-anchor-supported-p nil)
;;     (lwarn 'my/ghostel :warning
;;            "ghostel--pixel-anchor-supported-p 없음 — break-glass 미적용")))


;;; --- (5차) ghostel: TUI가 남긴 마우스 트래킹 모드로 셸에서 휠이 새는 문제 ---
;;; 증상: tmux(`set -g mouse on')를 쓰고 나온 뒤 *tmux 밖* 일반 셸에서 휠을
;;; 굴리면 "65;50;44M65;50;44M…" 같은 문자가 프롬프트에 찍히고 화면은 전혀
;;; 스크롤되지 않는다.  찍히는 건 ghostel이 pty로 보낸 SGR 마우스 리포트
;;; ESC[<64;COL;ROW M 에서 readline이 ESC[< 를 먹고 남은 리터럴이다.
;;;
;;; 원인(batch 실측으로 확정): ghostel의 휠 포워딩 게이트 자체는 정상이다 —
;;; ghostel--forward-scroll-event → ghostel--mouse-event → (Zig)
;;; mouse_encode.shouldReport 는 DEC 이벤트 모드가 .none이면 0바이트를 내고
;;; nil을 반환, 상위 인터셉트가 ghostel--redispatch-scroll-event 로 로컬
;;; 스크롤에 폴백한다.  실측: 모드 전부 off → forward-ret=nil, sent=<NOTHING>;
;;; 1002+1006 on → forward-ret=t, sent="ESC[<64;21;11M".  즉 바이트가 나갔다는
;;; 것은 1000/1002/1003 중 하나가 *실제로* 켜져 있다는 뜻이고, 형식이
;;; SGR(1006)인 것은 그 모드를 켠 주체가 tmux임을 가리킨다.  tmux는 종료·디태치
;;; 때 DECRST를 보내지만 SSH가 끊기거나 비정상 종료하면 그 리셋이 ghostel에
;;; 도달하지 못한다 → "잔류 모드"로 남아 셸에서까지 휠이 pty로 새어 나간다.
;;; (일반 터미널도 같은 상황에선 같은 증상이며 보통 `reset'으로 푼다.)
;;;
;;; 판별자 선택 — alt-screen이 아니라 "pty 포그라운드 프로세스 그룹":
;;; 처음엔 alt-screen 여부로 갈랐으나 실측 리뷰에서 세 군데가 깨졌다.
;;;  * 비정상 종료는 ESC[?1002l 과 함께 ESC[?1049l 도 잃는다 → alt-screen까지
;;;    켜진 채 남아(프롬프트가 alt 화면 위에 그려짐) alt 판별은 통과해 버리고,
;;;    t→nil 전환이 없으니 청소도 영영 안 돈다(즉 목표 시나리오에서 무력).
;;;  * `fzf --height'·Bubble Tea·Ink 같은 인라인 TUI는 primary screen에서
;;;    마우스를 쓴다 → alt 게이트는 이들을 부당하게 막는다.
;;;  * tmux `set -ga terminal-overrides ",*:smcup@:rmcup@"' 나 GNU screen은
;;;    아예 primary screen에서 돈다 → 고치려던 워크플로가 오히려 깨진다.
;;; 반면 `process-running-child-p'(tcgetpgrp 1회)는 "지금 pty 포그라운드가
;;; 셸 자신인가"를 직접 답한다.  셸이 포그라운드면 화면 위에 마우스를 원할
;;; 프로그램이 아예 없으므로 그 마우스 모드는 정의상 잔류물이다.  OS가 알 수
;;; 없으면 t(=자식 있음)를 돌려주므로 그런 플랫폼에선 기존 동작이 유지된다.
;;;
;;; 해법 2단:
;;;  (a) 게이트 — 셸이 포그라운드일 때(=프롬프트)만 포워딩을 막고 ghostel
;;;      자체 스크롤백을 스크롤한다.  실행 중인 TUI(tmux/vim/less/htop,
;;;      인라인 TUI 포함)는 전부 포그라운드 자식이므로 영향이 없다.
;;;  (b) 청소 — 같은 조건에서 잔류 마우스 *이벤트* 모드에 DECRST를 먹여
;;;      실제로 꺼 준다(ghostel--write-vt/--write-input 은 pty가 아니라 터미널
;;;      파서에만 쓰므로 셸 입력줄이 오염되지 않는다).  redraw 꼬리에서 바로
;;;      쓰면 파서가 이스케이프 시퀀스 중간일 때 리터럴이 찍히므로(실측)
;;;      유휴 타이머로 미뤄 조건을 재확인한 뒤 쓴다.
;;; 이미 막힌 버퍼는 M-x my/ghostel-reset-mouse-modes 로 즉시 복구
;;; (C-u 를 주면 alt-screen에 갇힌 경우 rmcup까지 함께 보낸다).
;;;
;;; 인코딩 모드(1005/1006/1015/1016)는 일부러 건드리지 않는다: 살아남은 앱이
;;; 이벤트 모드만 다시 켜면 조용히 X10으로 강등돼 223열 넘는 좌표가 깨진다.
;;;
;;; 주의: 내부 심볼 의존 — ghostel--forward-scroll-event,
;;; ghostel--mouse-tracking-active-p(>=0.42.0에서 제거됨 — 없으면 조용히 생략),
;;; ghostel--write-vt(구 ghostel--write-input), ghostel--mode-enabled.
;;; 소실 시 lwarn으로 알림.

(declare-function ghostel--write-vt "ghostel-module")
(declare-function ghostel--write-input "ghostel-module")
(declare-function ghostel--mode-enabled "ghostel-module")
(defvar ghostel--term)
(defvar ghostel--process)

(defcustom my/ghostel-mouse-forward-require-command t
  "非nil이면 pty 포그라운드에 실제 프로그램이 있을 때만 마우스를 포워딩한다.
셸 프롬프트에서는 휠이 항상 ghostel 자체 스크롤백을 스크롤한다.
nil로 두면 (a) 게이트가 꺼지고 아래 (b) 자동 청소에만 의존한다."
  :type 'boolean
  :group 'ghostel)

(defconst my/ghostel--mouse-mode-reset "\e[?9l\e[?1000l\e[?1002l\e[?1003l"
  "DEC 마우스 *이벤트* 모드(9/1000/1002/1003)만 끄는 시퀀스.
인코딩 모드(1005/1006/1015/1016)는 일부러 남긴다 — 살아남은 앱이 이벤트
모드만 다시 켜면 X10으로 강등돼 223열 넘는 좌표가 깨지기 때문.
1001(highlight tracking)은 libghostty 미구현이라 넣지 않는다(경고 발생).")

(defconst my/ghostel--alt-screen-exit "\e[?1049l\e[?1047l\e[?47l"
  "alt-screen에서 primary로 되돌리는 시퀀스(1049/1047/47 전부).
정상 동작 중인 TUI에 먹이면 화면이 어긋나므로, 대화형 명령에서는
prefix-arg로만 보내고 자동 청소는 '셸이 포그라운드'일 때만 보낸다.")

(defun my/ghostel--vt-writer ()
  "터미널 파서에 raw 바이트를 먹이는 모듈 함수. 없으면 nil.
0.34 이후 업스트림에서 `ghostel--write-input' → `ghostel--write-vt' 로
이름이 바뀌었다.  `ghostel--write-pty' 는 셸 stdin으로 나가므로 절대 쓰지 않는다."
  (cond ((fboundp 'ghostel--write-vt) #'ghostel--write-vt)
        ((fboundp 'ghostel--write-input) #'ghostel--write-input)))

(defvar-local my/ghostel--shell-pgid nil
  "이 버퍼 pty의 셸 프로세스 그룹 ID 추정치 = 지금까지 관측한 최소 fg pgrp.
셸은 이 버퍼에서 가장 먼저 생기고 pid는 증가하므로, 셸이 띄우는 어떤
명령의 pgid보다도 작다.  따라서 최소값이 곧 셸이며, 더 작은 값을 보면
자동으로 내려가 스스로 교정된다(첫 관측이 명령 실행 중이었어도 프롬프트로
돌아오는 순간 바로잡힌다).")

(declare-function ghostel-foreground-pid "ghostel")
(declare-function ghostel-command-running-p "ghostel")

(defun my/ghostel--fg-pgrp ()
  "pty 포그라운드 프로세스 그룹.
nil = Emacs가 띄운 프로세스 자신, 정수 = 그 pgid, t = 알 수 없음.

0.68.0 대응(2026-12-18): `ghostel-use-native-pty'(기본 t)에서는 pty를 모듈이
쥐고 `ghostel--process' 는 이벤트 *파이프*라서 `process-running-child-p' 가
에러를 낸다.  예전에는 그 에러를 `ignore-errors' 로 nil(=셸 자신)로 읽어
\"항상 프롬프트\"로 판정했다 — 실측: 살아 있는 TUI(alt-screen + 1002) 위에서
at-prompt=t, 유휴 청소가 그 TUI의 alt-screen과 마우스 모드를 꺼 버렸고 휠
포워딩도 항상 막혔다.  그래서 (1) 업스트림 공개 API `ghostel-foreground-pid'
(모듈의 tcgetpgrp 경유)를 먼저 쓰고, (2) 어떤 실패든 nil이 아니라 t(모름)로
돌려 \"모르면 건드리지 않는다\"를 지킨다."
  (cond
   ((fboundp 'ghostel-foreground-pid)
    (let ((fg (ignore-errors (ghostel-foreground-pid))))
      (if (integerp fg) fg t)))
   ((and (bound-and-true-p ghostel--process)
         (process-live-p ghostel--process))
    (condition-case nil
        (process-running-child-p ghostel--process)
      (error t)))
   (t t)))

(defun my/ghostel--shell-at-prompt-p ()
  "pty 포그라운드가 셸 자신이면 非nil(= 실행 중인 앱이 없다).
알 수 없으면 nil을 돌려 기존 동작(포워딩, 청소 안 함)을 유지한다.

업스트림에 `ghostel-command-running-p' 가 있으면 그 판정을 쓴다 — macOS
`login' 래퍼의 셸 pgid 채택(`ghostel--shell-pgid')과 OSC 133 명령 구간까지
알고 있다.  없는 옛 버전에서는 아래 자체 기준선으로 판정한다:
macOS에서 ghostel은 셸을 `/usr/bin/login' 래퍼로 띄우므로 Emacs가 아는
프로세스(login)와 실제 셸의 pid가 다르다 → `process-running-child-p' 는
프롬프트에서도 셸의 pgid를 돌려준다(실측).  그래서 nil 하나로 판정하지
않고 `my/ghostel--shell-pgid' 기준선과 비교한다.  래퍼가 없는 구성에서는
프롬프트에서 nil이 나오므로 그 경우도 함께 참으로 취급한다."
  (let ((fg (my/ghostel--fg-pgrp)))
    (cond
     ((null fg) t)                      ; fg == Emacs가 띄운 프로세스 자신
     ((not (integerp fg)) nil)          ; t = 모름 → 기존 동작 유지
     ((fboundp 'ghostel-command-running-p)
      (condition-case nil
          (not (ghostel-command-running-p))
        (error nil)))                   ; 판정 실패 = 모름
     (t
      ;; 기준선 갱신(단조 감소) — 예측 자체가 기준선을 만든다.
      (when (or (null my/ghostel--shell-pgid) (< fg my/ghostel--shell-pgid))
        (setq my/ghostel--shell-pgid fg))
      (eql fg my/ghostel--shell-pgid)))))

(defun my/ghostel--mouse-modes-stale-p ()
  "마우스 이벤트 모드(9/1000/1002/1003)가 하나라도 켜져 있으면 非nil."
  (and (bound-and-true-p ghostel--term)
       (fboundp 'ghostel--mode-enabled)
       (or (ghostel--mode-enabled ghostel--term 1000)
           (ghostel--mode-enabled ghostel--term 1002)
           (ghostel--mode-enabled ghostel--term 1003)
           (ghostel--mode-enabled ghostel--term 9))))

(defun my/ghostel--mouse-forwardable-p ()
  "지금 이 버퍼에서 마우스 이벤트를 터미널로 넘겨도 되는지."
  (or (not my/ghostel-mouse-forward-require-command)
      (not (my/ghostel--shell-at-prompt-p))))

(defcustom my/ghostel-reset-alt-screen-when-idle t
  "非nil이면 잔류 alt-screen도 셸 프롬프트에서 자동으로 해제한다.
마우스 모드와 완전히 같은 이유·같은 게이트다: 비정상 종료한 TUI는
`ESC[?1002l' 과 함께 `ESC[?1049l' 도 잃어버리기 때문에 alt-screen이 켜진
채 남는다.  alt-screen 은 VT 설계상 스크롤백이 없으므로, 그 뒤에 실행하는
프로그램의 출력이 전부 '현재 한 페이지'에만 그려지고 스크롤백에 쌓이지
않는다 → ghostel copy-mode에서 방향키·휠이 한 화면 밖으로 못 나간다.
셸이 포그라운드면(=실행 중인 앱 없음) 그 alt-screen 은 정의상 잔류물이라
꺼도 안전하다.  끄는 순간 화면이 primary 로 돌아가 직전 프롬프트 그림이
사라지는 1회성 이질감이 있으나, 다음 프롬프트 출력에서 자연히 복구된다."
  :type 'boolean
  :group 'ghostel)

(defun my/ghostel--alt-screen-stale-p ()
  "alt-screen(1049/1047/47)이 켜져 있으면 非nil."
  (and (bound-and-true-p ghostel--term)
       (fboundp 'ghostel--mode-enabled)
       (or (ghostel--mode-enabled ghostel--term 1049)
           (ghostel--mode-enabled ghostel--term 1047)
           (ghostel--mode-enabled ghostel--term 47))))

(defun my/ghostel--residual-reset-string ()
  "이 버퍼에서 지금 꺼야 할 잔류 모드의 DECRST 시퀀스.  없으면 nil.
호출자가 '셸이 포그라운드'임을 이미 확인했다고 가정한다."
  (let ((s (concat (and (my/ghostel--mouse-modes-stale-p)
                        my/ghostel--mouse-mode-reset)
                   (and my/ghostel-reset-alt-screen-when-idle
                        (my/ghostel--alt-screen-stale-p)
                        my/ghostel--alt-screen-exit))))
    (and (> (length s) 0) s)))

;;;###autoload
(defun my/ghostel-reset-mouse-modes (&optional exit-alt-screen)
  "현재 ghostel 버퍼에 남은 DEC 마우스 트래킹 모드를 강제 해제.
prefix arg(\\[universal-argument])를 주면 alt-screen에서도 빠져나온다(rmcup) —
SSH가 끊겨 tmux의 복원 버스트를 통째로 못 받아 화면이 alt에 물린 경우에 사용.
pty에는 아무것도 보내지 않고 터미널 상태만 되돌린다(입력줄 안전)."
  (interactive "P")
  (let ((writer (my/ghostel--vt-writer)))
    (unless (and (derived-mode-p 'ghostel-mode)
                 (bound-and-true-p ghostel--term) writer)
      (user-error "ghostel 버퍼가 아니거나 터미널 핸들/VT writer가 없음"))
    (funcall writer ghostel--term
             (concat my/ghostel--mouse-mode-reset
                     (and exit-alt-screen my/ghostel--alt-screen-exit)))
    (message "ghostel: 마우스 트래킹 모드 해제%s"
             (if exit-alt-screen " + alt-screen 이탈" ""))))

;;; (a) 게이트: 셸 프롬프트에서는 마우스를 pty로 넘기지 않는다.
;;; 두 advice의 가드를 분리한다 — ghostel--mouse-tracking-active-p 는
;;; >=0.42.0에서 제거됐지만 ghostel--forward-scroll-event 는 남아 있으므로,
;;; 묶어서 검사하면 휠 게이트까지 통째로 미설치돼 버린다.
(with-eval-after-load 'ghostel
  (if (fboundp 'ghostel--forward-scroll-event)
      (progn
        (defun my/ghostel--forward-scroll-gate (orig event button)
          "프롬프트에서는 휠을 포워딩하지 않고 nil을 돌려 로컬 스크롤로 폴백."
          (when (my/ghostel--mouse-forwardable-p)
            (funcall orig event button)))
        (advice-add 'ghostel--forward-scroll-event :around
                    #'my/ghostel--forward-scroll-gate))
    (lwarn 'my/ghostel :warning
           "ghostel--forward-scroll-event 없음(패키지 업데이트?) — 휠 게이트 미설치, 셸에서 휠이 샐 수 있음")))

(with-eval-after-load 'ghostel
  (when (fboundp 'ghostel--mouse-tracking-active-p)
    (defun my/ghostel--mouse-tracking-gate (orig)
      "프롬프트에서는 클릭/드래그도 터미널로 넘기지 않는다."
      (and (my/ghostel--mouse-forwardable-p)
           (funcall orig)))
    (advice-add 'ghostel--mouse-tracking-active-p :around
                #'my/ghostel--mouse-tracking-gate)))

;;; (b) 청소: 프롬프트에 있고 잔류 모드가 있으면 유휴 시점에 DECRST.
(defvar-local my/ghostel--mouse-cleanup-timer nil
  "예약된 잔류 마우스 모드 청소 타이머(중복 예약 방지).")

(defun my/ghostel--mouse-cleanup-needed-p ()
  "이 버퍼에 잔류 모드(마우스/alt-screen)가 있고 지금 꺼도 안전하면 非nil."
  (and (derived-mode-p 'ghostel-mode)
       (bound-and-true-p ghostel--term)
       (my/ghostel--shell-at-prompt-p)
       (my/ghostel--residual-reset-string)))

(defun my/ghostel--flush-mouse-cleanup (buffer)
  "유휴 시점에 조건을 재확인한 뒤에만 DECRST를 파서에 먹인다.
redraw 꼬리에서 바로 쓰면 파서가 이스케이프 시퀀스 중간일 때 리터럴이
화면에 찍힌다(실측) — 그래서 여기서 쓴다.
끌 대상은 유휴 시점에 다시 계산한다(그 사이 모드가 바뀌었을 수 있다)."
  (ignore-errors
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq my/ghostel--mouse-cleanup-timer nil)
        (when-let* (((derived-mode-p 'ghostel-mode))
                    ((bound-and-true-p ghostel--term))
                    ((my/ghostel--shell-at-prompt-p))
                    (reset (my/ghostel--residual-reset-string))
                    (writer (my/ghostel--vt-writer)))
          (funcall writer ghostel--term reset))))))

(defun my/ghostel--schedule-mouse-cleanup (buffer &rest _)
  "redraw 후 잔류 마우스 모드가 보이면 유휴 청소를 1회 예약.
`ghostel--redraw-now' 는 0.39.0부터 선택 인자 FORCE를 받으므로 &rest 로
흡수한다 — :after advice는 apply로 불려서 arity가 어긋나면 본문의
`ignore-errors' *밖에서* wrong-number-of-arguments 가 난다."
  (ignore-errors
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (not my/ghostel--mouse-cleanup-timer)
                   (my/ghostel--mouse-cleanup-needed-p))
          (setq my/ghostel--mouse-cleanup-timer
                (run-with-idle-timer
                 0.2 nil #'my/ghostel--flush-mouse-cleanup buffer)))))))

(with-eval-after-load 'ghostel
  (let ((fn (cond ((fboundp 'ghostel--redraw-now) 'ghostel--redraw-now)
                  ((fboundp 'ghostel--delayed-redraw) 'ghostel--delayed-redraw))))
    (if fn
        (advice-add fn :after #'my/ghostel--schedule-mouse-cleanup)
      (lwarn 'my/ghostel :warning
             "ghostel--redraw-now 없음(패키지 업데이트?) — 잔류 마우스 모드 자동 청소 미설치"))))


;;; --- (6차) alt-screen을 쓰는 앱의 출력을 스크롤백으로 흘려보내기 ------------
;;; 문제: alt-screen(대체 화면)은 VT 설계상 스크롤백이 없다.  그래서 alt-screen을
;;; 쓰는 앱(claude 실측: 기동 0.4초에 ESC[?1049h + ESC[?1002h + ESC[?1006h)의
;;; 출력은 전부 '현재 한 페이지'에만 그려지고 터미널 스크롤백에 쌓이지 않는다.
;;; 결과: ghostel copy-mode에서 방향키·휠이 한 화면 밖으로 못 나간다(버퍼에
;;; 그 내용이 아예 존재하지 않는다 — 키맵 문제가 아님).
;;;
;;; 이건 (5차)의 '잔류 모드'와 다르다.  앱이 살아서 정당하게 켜 둔 것이라
;;; (5차)의 게이트(셸이 포그라운드일 때만 청소)는 의도대로 발화하지 않는다.
;;;
;;; 해법: tmux의 `smcup@:rmcup@' 과 같은 처방을 터미널 쪽에서 한다 — pty 출력이
;;; 파서에 닿기 전에 alt-screen 전환 시퀀스를 지운다.  앱은 자기가 대체 화면에
;;; 있다고 믿고 계속 그리지만 실제로는 primary에 그려지므로 출력이 스크롤백에
;;; 쌓이고 copy-mode 스크롤이 정상 동작한다.
;;;
;;; 적용 범위를 좁힌 이유: 전역으로 켜면 vim/less/htop 같은 앱이 종료 후 화면을
;;; 복원하지 못하고 스크롤백을 어지럽힌다(smcup@의 알려진 대가).  그래서 기본은
;;; nil이고, `my/ghostel-suppress-alt-screen' 에 포그라운드 명령 이름 정규식을
;;; 나열한 경우에만 그 앱에 대해 억제한다(실측: claude의 comm 은 "claude",
;;; 원격 tmux는 "ssh" — 원격 tmux는 서버 쪽 terminal-overrides로 따로 처리).
;;;
;;; 바이트 스트림을 건드리므로 청크 경계가 관건이다.  ESC[?1049h 는 8바이트라
;;; 두 청크에 걸쳐 도착할 수 있어, 뒤쪽 최대 7바이트가 대상 시퀀스의 진부분
;;; 접두사면 다음 청크까지 보류한다(carry).  ESC[?25l 처럼 접두사가 아닌 건
;;; 그대로 통과한다.
;;;
;;; 한계 (실측으로 확정 — claude에는 쓰지 말 것):
;;; 이 처방이 통하려면 앱이 '대체 화면이 아니라 흐르는 출력'으로 그려야 한다.
;;; tmux는 terminfo의 smcup/rmcup을 *읽고* 그에 맞춰 렌더링 전략을 바꾸므로
;;; 통한다(서버 쪽 terminal-overrides로 처리).  반면 claude는 시퀀스를 하드코딩해
;;; 보내고 렌더링은 언제나 풀스크린 제자리 갱신이라, 전환만 걷어내면 그리는
;;; '위치'가 primary로 바뀔 뿐 스크롤백에 줄이 쌓이지 않는다.
;;; 실측: 억제가 걸린 상태(:alt nil, :suppress-p t)에서도 claude 버퍼는 정확히
;;; 한 화면(48줄 = 창 48줄), 표본 4회(72/50/48/48) 내내 증가 없음.
;;; → claude에서 터미널 스크롤백이 필요하면 `claude --ax-screen-reader'
;;;   (실측: 1049h·1002h 모두 안 보냄, 평문으로 흘러 스크롤백에 쌓임).
;;;   일반 모드에서는 앱 자체 스크롤(휠은 1002h가 살아 있어 앱으로 포워딩됨).
;;;
;;; 주의: 내부 심볼 의존 — ghostel--filter.  소실 시 lwarn으로 알림.
;;; 주의(0.68.0): `ghostel-use-native-pty'(기본 t)에서는 pty 출력을 모듈이 직접
;;; 읽어 `ghostel--filter' 를 거치지 않는다 → 이 억제는 로컬 버퍼에서 아무 일도
;;; 하지 않는다(TRAMP 원격 버퍼만 Emacs 프로세스 경로라 적용된다).  기본값
;;; nil이라 실해는 없다 — 다시 쓰려면 그 옵션을 nil로 두어야 한다.

(defcustom my/ghostel-suppress-alt-screen nil
  "alt-screen 전환(ESC[?1049h 등)을 억제할 대상.
nil          억제하지 않음(기본).
t            모든 앱 — vim/less/htop도 화면 복원을 못 하게 되므로 주의.
정규식 리스트  pty 포그라운드 프로세스 그룹 리더의 명령 이름(ps -o comm=)이
             하나라도 매치하면 그 앱에 대해서만 억제.

억제하면 그 앱의 출력이 primary 화면에 그려져 터미널 스크롤백에 쌓이므로
ghostel copy-mode에서 방향키·휠로 이전 내용까지 스크롤할 수 있다.  대가는
그 앱이 종료돼도 화면이 복원되지 않고 출력이 스크롤백에 남는다는 점이다."
  :type '(choice (const :tag "억제 안 함" nil)
                 (const :tag "모든 앱" t)
                 (repeat :tag "명령 이름 정규식" regexp))
  :group 'ghostel)

(defconst my/ghostel--alt-screen-decsets
  '("\e[?1049h" "\e[?1049l" "\e[?1047h" "\e[?1047l" "\e[?47h" "\e[?47l")
  "제거 대상 alt-screen 전환 시퀀스.
결합형(CSI ?1049;1002h)은 다루지 않는다 — claude/tmux 모두 개별로 보낸다(실측).")

(defvar-local my/ghostel--alt-carry ""
  "청크 경계에 걸쳐 보류 중인 부분 시퀀스.")

(defvar-local my/ghostel--alt-suppress-cache nil
  "(FG-PGRP . BOOLEAN) — 포그라운드가 그대로면 ps 재조회를 피한다.")

(defun my/ghostel--fg-command ()
  "pty 포그라운드 프로세스 그룹 리더의 명령 이름.  못 구하면 nil."
  (let ((fg (my/ghostel--fg-pgrp)))
    (when (integerp fg)
      (with-temp-buffer
        (when (eq 0 (ignore-errors
                      (call-process "ps" nil t nil "-o" "comm="
                                    "-p" (number-to-string fg))))
          (let ((s (string-trim (buffer-string))))
            (and (> (length s) 0) (file-name-nondirectory s))))))))

(defun my/ghostel--suppress-alt-screen-p ()
  "지금 이 버퍼에서 alt-screen 전환을 억제해야 하면 非nil."
  (let ((opt my/ghostel-suppress-alt-screen))
    (cond
     ((null opt) nil)
     ((eq opt t) t)
     ((consp opt)
      (let ((fg (my/ghostel--fg-pgrp)))
        (if (and my/ghostel--alt-suppress-cache
                 (equal (car my/ghostel--alt-suppress-cache) fg))
            (cdr my/ghostel--alt-suppress-cache)
          (let* ((cmd (my/ghostel--fg-command))
                 (hit (and cmd (and (seq-some (lambda (re) (string-match-p re cmd))
                                              opt)
                                    t))))
            (setq my/ghostel--alt-suppress-cache (cons fg hit))
            hit))))
     (t nil))))

(defun my/ghostel--strip-alt-screen (s)
  "S에서 alt-screen 전환 시퀀스를 제거해 (CLEAN . CARRY) 로 반환.
CARRY는 대상 시퀀스의 진부분 접두사인 꼬리로, 다음 청크 앞에 다시 붙인다."
  (let ((clean s))
    (dolist (seq my/ghostel--alt-screen-decsets)
      (setq clean (string-replace seq "" clean)))
    (let* ((maxn (1- (apply #'max (mapcar #'length my/ghostel--alt-screen-decsets))))
           (n (min maxn (length clean)))
           (carry ""))
      (while (> n 0)
        (let ((tail (substring clean (- (length clean) n))))
          (if (seq-some (lambda (seq)
                          (and (< n (length seq)) (string-prefix-p tail seq)))
                        my/ghostel--alt-screen-decsets)
              (setq carry tail
                    clean (substring clean 0 (- (length clean) n))
                    n 0)
            (setq n (1- n)))))
      (cons clean carry))))

(defun my/ghostel--filter-suppress-alt (orig process output)
  "`ghostel--filter' 앞에서 alt-screen 전환 시퀀스를 걷어낸다.
pty로는 아무것도 보내지 않는다 — 파서에 들어갈 바이트만 손본다."
  (let ((buf (and (processp process) (process-buffer process))))
    (if (not (buffer-live-p buf))
        (funcall orig process output)
      (let (clean handled)
        (with-current-buffer buf
          (when (and (derived-mode-p 'ghostel-mode)
                     my/ghostel-suppress-alt-screen
                     (my/ghostel--suppress-alt-screen-p))
            (let ((res (my/ghostel--strip-alt-screen
                        (concat my/ghostel--alt-carry output))))
              (setq clean (car res)
                    my/ghostel--alt-carry (cdr res)
                    handled t))))
        (cond
         ((not handled) (funcall orig process output))
         ((> (length clean) 0) (funcall orig process clean)))))))

(with-eval-after-load 'ghostel
  (if (fboundp 'ghostel--filter)
      (advice-add 'ghostel--filter :around #'my/ghostel--filter-suppress-alt)
    (lwarn 'my/ghostel :warning
           "ghostel--filter 없음(패키지 업데이트?) — alt-screen 억제 미설치")))

;;; --- (6차) 붙여넣기 페이로드 NFD→NFC 정규화 ---------------------------
;;; 증상(2026-09-06 신고): Finder/파일명에서 복사한 한글을 zsh에 붙여넣기만
;;; 해도 프롬프트가 깨지고 맨 왼쪽 '❯' 가 사라지며 줄 끝에 쓰레기 두 글자가
;;; 붙는다.  영문은 멀쩡하다.
;;;
;;; 원인: macOS 파일명은 NFD다.  zsh는 버퍼 표시폭을 코드포인트별 wcwidth
;;; 합으로 계산하므로 분해된 한글을 초성2+중성1(+종성1)로 세어
;;; "X-ray 2차 리포트_degsign_fn (1).pdf"를 39칸으로 본다(NFC면 35칸).
;;; 반면 libghostty-vt는 L+V+T를 한 grapheme으로 묶어 2칸만 전진시킨다.
;;; zsh가 붙여넣기 하이라이트(반전영상)를 다시 그릴 때 실제 커서 37열에서
;;; CUB 39(ESC[39D)를 내보내는데, CUB는 왼쪽 여백에서 잘리므로 커서가 0열에
;;; 서고 재그리기가 프롬프트 '❯ '(0~1열)를 덮어쓴다.  재그리기는 35칸만
;;; 그리고 erase-to-EOL이 없어 첫 그리기의 35~36열('d','f')이 그대로 남는다
;;; — 남는 글자 수는 정확히 프롬프트 마지막 줄의 폭과 같다.
;;;
;;; 실측(pty 재현, /bin/zsh -i + 실제 ~/.zshrc, 142칸):
;;;   NFC 붙여넣기 → '❯ X-ray 2차 리포트_degsign_fn (1).pdf'   (정상, ESC[35D)
;;;   NFD 붙여넣기 → 'X-ray 2ᄎ ᄅᄑᄐ_degsign_fn (1).pdfdf'      (재현, ESC[39D)
;;; zsh 폭: NFC chars=31 width=35 / NFD chars=35 width=39.
;;; bracketed-paste-magic(oh-my-zsh)을 꺼도 동일하게 재현된다 — 재그리기는
;;; zsh 자신의 paste 하이라이트 경로라 그 위젯과 무관하다.
;;;
;;; 해법: pty로 보내기 전에 붙여넣기 페이로드를 NFC로 정규화한다.  터미널
;;; 그리드가 어차피 같은 grapheme으로 묶으므로 보이는 결과는 동일하고,
;;; APFS/HFS+는 정규화에 둔감해 파일명 조회도 그대로 된다(실측: 같은 파일이
;;; NFC 이름과 NFD 이름 양쪽으로 열린다).  업스트림 이슈는 아니다 — 어느
;;; 터미널이든 zsh와 grapheme 클러스터링이 다르면 같은 증상이 난다.
;;;
;;; 주의: 내부 심볼 의존 — ghostel--paste-text(모든 붙여넣기 진입점
;;; ghostel-paste / -yank / -yank-pop / -xterm-paste / 마우스 붙여넣기가
;;; 여기로 모인다).  소실 시 lwarn으로 알림.

(defcustom my/ghostel-normalize-paste-nfc t
  "非nil이면 ghostel 붙여넣기 페이로드를 pty로 보내기 전에 NFC로 정규화한다.
NFD로 보낸 그대로가 꼭 필요하면(정규화에 민감한 원격 파일시스템 등) nil로."
  :type 'boolean
  :group 'ghostel)

(defun my/ghostel--paste-nfc-args (args)
  "`ghostel--paste-text' 의 TEXT 인자를 NFC로 정규화한다 (:filter-args)."
  (if (and my/ghostel-normalize-paste-nfc (stringp (car args)))
      (cons (or (ignore-errors (ucs-normalize-NFC-string (car args))) (car args))
            (cdr args))
    args))

(with-eval-after-load 'ghostel
  (require 'ucs-normalize)
  (if (fboundp 'ghostel--paste-text)
      (advice-add 'ghostel--paste-text :filter-args #'my/ghostel--paste-nfc-args)
    (lwarn 'my/ghostel :warning
           "ghostel--paste-text 없음(패키지 업데이트?) — 붙여넣기 NFC 정규화 미설치")))

(provide 'ghostel-fixes)
;;; ghostel-fixes.el ends here
