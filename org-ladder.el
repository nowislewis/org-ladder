;;; org-ladder.el --- Gamification ladder for org-mode  -*- lexical-binding: t; -*-

;; Author: Org Ladder System
;; Version: 3.2
;; Package-Requires: ((emacs "27.1") (org "9.0"))

;;; Commentary:
;; Core framework: time utilities, score aggregation, and Campfire Hub display.
;; No org-file scanning happens here.
;;
;; Scores come from sources registered in `org-ladder-score-sources'.
;; Each source is a zero-argument function returning ((TIME-KEY . SCORE) ...).
;;
;; Bundled sources:
;;   org-ladder-clock.el  — DONE tasks via effort/clock  (loaded by default)
;;   org-ladder-sm.el     — org-sm review history        (opt-in)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'calendar)

;;; ── Customisation ────────────────────────────────────────────────────────────

(defgroup org-ladder nil
  "Org Ladder gamification system."
  :group 'org
  :prefix "org-ladder-")

(defcustom org-ladder-score-sources nil
  "Functions returning ((TIME-KEY . SCORE) ...) without arguments.
TIME-KEY is (YEAR MONTH DAY), optionally followed by HOUR and MINUTE."
  :type '(repeat function)
  :group 'org-ladder)

;;; ── State ────────────────────────────────────────────────────────────────────

(defvar org-ladder--cache nil
  "Alist of ((year month) . score) for every month seen; nil when stale.")

(defvar org-ladder--daily-cache nil
  "Hash-table of day-key -> score cached alongside `org-ladder--cache'.")

(defvar org-ladder--event-cache nil
  "Timestamped score rows from the same scan as `org-ladder--daily-cache'.")

(defvar org-ladder--cache-time nil
  "Emacs time of last cache computation.")

;;; ── Time key & file helpers ──────────────────────────────────────────────────

(defun org-ladder-call-with-file (file fn)
  "Call FN at `point-min' of FILE's widened visiting buffer or a temp buffer."
  (if-let* ((buf (get-file-buffer file)))
      (with-current-buffer buf
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (funcall fn))))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (funcall fn))))

(defun org-ladder-hash-to-alist (tbl)
  "Convert hash-table TBL to an alist of (KEY . VALUE)."
  (let (result)
    (maphash (lambda (k v) (push (cons k v) result)) tbl)
    result))

(defun org-ladder-time-parse-iso (string)
  "Return (YEAR MONTH DAY [HOUR MINUTE]) from STRING, or nil."
  (when (string-match
         (concat "\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)"
                 "\\(?:[^0-9\n]+\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\)?")
         string)
    (mapcar #'string-to-number
            (delq nil (mapcar (lambda (n) (match-string n string)) '(1 2 3 4 5))))))

(defun org-ladder-time-from-emacs (time)
  "Convert Emacs TIME to a day key (YEAR MONTH DAY)."
  (let ((d (decode-time time)))
    (list (decoded-time-year d) (decoded-time-month d) (decoded-time-day d))))

(defun org-ladder-time-today ()
  "Return today as a day key."
  (org-ladder-time-from-emacs (current-time)))

;;; ── Score aggregation ────────────────────────────────────────────────────────

(defun org-ladder--month-key (time)
  "Return (year month) from Emacs TIME."
  (let ((d (decode-time time)))
    (list (decoded-time-year d) (decoded-time-month d))))

(defun org-ladder--sort-monthly (rows)
  "Sort monthly score ROWS descending by (year month)."
  (sort rows (lambda (a b) (value< (car b) (car a)))))

(defun org-ladder--collect-raw ()
  "Return a flat list of all raw (TIME-KEY . SCORE) entries from every source.
Errors in individual sources are logged and skipped."
  (let (result)
    (dolist (src org-ladder-score-sources)
      (condition-case err
          (setq result (nconc result (funcall src)))
        (error (message "org-ladder: source %s: %s" src
                        (error-message-string err)))))
    result))

(defun org-ladder--normalize-entries (raw-entries)
  "Aggregate day-key RAW-ENTRIES into a monthly alist ((year month) . score)."
  (let ((tbl (make-hash-table :test 'equal)))
    (dolist (entry raw-entries)
      (let ((ym (list (caar entry) (cadar entry))))
        (puthash ym (+ (gethash ym tbl 0) (cdr entry)) tbl)))
    (org-ladder-hash-to-alist tbl)))

(defun org-ladder-calculate-scores (&optional force)
  "Return alist ((year month) . score) for every month with data.
Also cache the original timestamped rows and daily totals from the same scan.
Cached for 5 minutes; pass FORCE to bypass."
  (when (or force
            (null org-ladder--daily-cache)
            (null org-ladder--cache-time)
            (> (float-time (time-since org-ladder--cache-time)) 300))
    (let ((raw   (org-ladder--collect-raw))
          (daily (make-hash-table :test 'equal)))
      (dolist (e raw)
        (let ((day (seq-take (car e) 3)))
          (puthash day (+ (gethash day daily 0) (cdr e)) daily)))
      (setq org-ladder--event-cache raw
            org-ladder--daily-cache daily
            org-ladder--cache (org-ladder--sort-monthly
                               (org-ladder--normalize-entries raw))
            org-ladder--cache-time (current-time))))
  org-ladder--cache)

(defun org-ladder--collect-daily ()
  "Return cached hash-table of day-key -> score across all sources."
  (org-ladder-calculate-scores)
  org-ladder--daily-cache)

(defun org-ladder-score-events ()
  "Return cached timestamped score rows; callers must not mutate them."
  (org-ladder-calculate-scores)
  org-ladder--event-cache)

(defun org-ladder-current-score ()
  "Return the current month's total score (0 if none)."
  (or (cdr (assoc (org-ladder--month-key (current-time))
                  (org-ladder-calculate-scores)))
      0))

(defun org-ladder--progress-bar (current total width)
  "Return a progress bar string of WIDTH chars for CURRENT/TOTAL."
  (let ((filled (max 0 (min width (round (* width (/ (float current) total)))))))
    (concat "[" (make-string filled ?█) (make-string (- width filled) ?░) "]")))

;;; ── Commands ─────────────────────────────────────────────────────────────────

;;;###autoload
(defcustom org-ladder-status-quotes
  '("Small wins compound."
    "Ship one brick today."
    "Momentum beats motivation."
    "Lock in and move."
    "One clean rep."
    "Make it count."
    "Progress, not perfection."
    "You are already in motion."
    "Stay in the pocket."
    "Another rep, another level."
    "Tiny push. Big arc.")
  "Short motivational lines randomly shown in the Campfire Hub."
  :type '(repeat string)
  :group 'org-ladder)

(declare-function org-sm-review-start-light "org-sm")
(declare-function org-sm-review-start "org-sm")
(declare-function org-sm-tree "org-sm")
(declare-function org-ladder-sm--format-prev "org-ladder-sm")
(declare-function org-ladder-sm-clean-log-entry "org-ladder-sm")
(defvar org-ladder-sm-last-log)
(declare-function org-ladder-art-insert-current "org-ladder-art")

(defvar-local org-ladder--vine-days 1
  "Number of calendar days shown in this buffer's vine history.")

(defun org-ladder-set-vine-days (days)
  "Show vine history for DAYS calendar days, including today."
  (interactive (list (read-number "藤蔓显示几天（含今天）: " org-ladder--vine-days)))
  (unless (and (integerp days) (> days 0))
    (user-error "请输入正整数天数"))
  (with-current-buffer (get-buffer-create "*Org Ladder*")
    (unless (derived-mode-p 'org-ladder-mode) (org-ladder-mode))
    (setq-local org-ladder--vine-days days))
  (org-ladder-show-details))

(defvar org-ladder-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map "s" #'org-sm-review-start-light)
    (define-key map "S" #'org-sm-review-start)
    (define-key map "l" #'org-sm-tree)
    (keymap-set map "t" #'org-ladder-set-vine-days)
    map)
  "Keymap for `org-ladder-mode' Campfire Hub.")

(define-derived-mode org-ladder-mode special-mode "Org-Ladder"
  "Campfire Hub mode for `*Org Ladder*'.
\\[org-sm-review-start-light] starts a 6-card random expedition,
\\[org-sm-review-start] reviews all due cards, \\[org-sm-tree] opens the
card tree, \\[org-ladder-set-vine-days] sets the vine history range, and
\\[forward-button] cycles through stage buttons."
  (setq-local header-line-format
              (substitute-command-keys
               " \\[org-sm-review-start-light] 随机远征  \\[org-sm-review-start] 全量出征  \\[org-sm-tree] 卡片树图  \\[org-ladder-set-vine-days] 藤蔓天数  \\[forward-button] 跳按钮  \\[revert-buffer] 刷新  \\[quit-window] 退出")
              revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (setq org-ladder--cache nil
                      org-ladder--daily-cache nil
                      org-ladder--cache-time nil)
                (org-ladder-show-details))))

;;;###autoload
(defun org-ladder-show-details (&optional months)
  "Show the Org Ladder Campfire Hub dashboard.
With prefix argument MONTHS, also expand top deepest Clozes."
  (interactive "P")
  (let ((top-n (cond ((null months) 0)
                     ((listp months) 10)
                     (t (prefix-numeric-value months)))))
    (with-current-buffer (get-buffer-create "*Org Ladder*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (unless (derived-mode-p 'org-ladder-mode)
          (org-ladder-mode))

        (let ((quote (nth (random (length org-ladder-status-quotes))
                          org-ladder-status-quotes)))
          (insert (propertize (format "🔥 %s\n" quote)
                              'face '(:weight bold :height 1.2)))
          (insert "  "
                  (buttonize (substitute-command-keys
                              "[🎲 随机远征 6 张 (\\[org-sm-review-start-light])]")
                             (lambda (_) (require 'org-sm) (org-sm-review-start-light)))
                  "   "
                  (buttonize (substitute-command-keys
                              "[⚔️ 全量出征 (\\[org-sm-review-start])]")
                             (lambda (_) (require 'org-sm) (org-sm-review-start)))
                  "   "
                  (buttonize (substitute-command-keys
                              "[🌲 卡片树图 (\\[org-sm-tree])]")
                             (lambda (_) (require 'org-sm) (call-interactively #'org-sm-tree)))
                  "\n")
          (insert (propertize "────────────────────────────────────────────────────────\n\n"
                              'face '(:foreground "#444444"))))

        ;; ── Vine climb first: next goals and earned relics at a glance ──
        (require 'org-ladder-art nil t)
        (if (fboundp 'org-ladder-art-insert-current)
            (org-ladder-art-insert-current org-ladder--vine-days)
          (insert "  artifact module not loaded.\n\n"))

        ;; ── Last session review log (pure symbols, grouped by count) ───
        (when-let* ((log (bound-and-true-p org-ladder-sm-last-log)))
          (insert (propertize (format "🔥 上次战报 (%d 张)\n" (length log))
                              'face '(:weight bold :height 1.2))
                  (propertize (concat "  🌱幼苗 · 🌿成株 · 🌲常青 · 🗿古树 · ⛰️远古\n"
                                      "  🐣菜鸡 · 🐱小猫 · 🐯老虎 · 👹魔王\n"
                                      "  🏆击败 · ✨新卡\n")
                              'face 'shadow))
          (let ((counts (make-hash-table :test 'equal))
                order)
            (dolist (raw log)
              (let ((k (if (fboundp 'org-ladder-sm-clean-log-entry)
                           (org-ladder-sm-clean-log-entry raw)
                         raw)))
                (unless (gethash k counts) (push k order))
                (puthash k (1+ (gethash k counts 0)) counts)))
            (dolist (k (nreverse order))
              (let ((n (gethash k counts))
                    (s (if (fboundp 'org-ladder-sm--format-prev)
                           (org-ladder-sm--format-prev k)
                         k)))
                (insert "  " s (if (> n 1) (format " ×%d" n) "") "\n")))
            (insert "\n")))

        ;; ── Permanent Forest stock & climb chronicle ───────────────────
        (require 'org-ladder-stock nil t)
        (when (fboundp 'org-ladder-stock-insert-section)
          (org-ladder-stock-insert-section nil top-n))
        (when (fboundp 'org-ladder-art-insert-chronicle)
          (org-ladder-art-insert-chronicle))

        (goto-char (point-min))
        (setq buffer-read-only t))
      (display-buffer (current-buffer)))))

(provide 'org-ladder)

;;; ── Load default sources ─────────────────────────────────────────────────────

(require 'org-ladder-clock)
(require 'org-ladder-stock)

;;; org-ladder.el ends here
