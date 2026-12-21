;;; org-stat-test.el --- Tests for org-stat -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'org-stat)

(defconst org-stat-test--agenda "\
* Task A :work:
:LOGBOOK:
CLOCK: [2026-01-01 Thu 23:00]--[2026-01-02 Fri 01:00] =>  2:00
CLOCK: [2026-01-01 Thu 09:00]--[2026-01-01 Thu 10:30] =>  1:30
CLOCK: [2025-12-31 Wed 09:00]--[2025-12-31 Wed 10:00] =>  1:00
:END:
* Task B :work:home:
:LOGBOOK:
CLOCK: [2026-01-01 Thu 10:00]--[2026-01-01 Thu 11:00] =>  1:00
:END:
* Task C
:LOGBOOK:
CLOCK: [2026-01-03 Sat 08:00]
:END:
"
  "Agenda fixture: overlapping tasks, a clock across midnight and an open clock.")

(defun org-stat-test--day (month day year)
  "Return the absolute day number of MONTH/DAY/YEAR."
  (calendar-absolute-from-gregorian (list month day year)))

(defun org-stat-test--at (day hour minute)
  "Return epoch minutes of HOUR:MINUTE local time on absolute DAY."
  (+ (org-stat--midnight day) (* 60 hour) minute))

(defmacro org-stat-test--with-agenda (&rest body)
  "Run BODY with `org-stat-test--agenda' as the only agenda file."
  (declare (indent 0) (debug t))
  `(let* ((file (make-temp-file "org-stat-test" nil ".org" org-stat-test--agenda))
          (org-agenda-files (list file))
          (org-stat-directory nil)
          (org-clock-marker (make-marker)))
     (unwind-protect (progn ,@body)
       ;; Org asks before killing a buffer that holds the running clock.
       (set-marker org-clock-marker nil)
       (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
       (delete-file file))))

(defun org-stat-test--titles (tasks)
  "Return titles and minutes of TASKS in report order."
  (mapcar (lambda (task) (cons (org-stat-task-title task) (org-stat-task-minutes task)))
          tasks))

(ert-deftest org-stat-period-bounds ()
  (let ((wednesday (org-stat-test--day 1 14 2026)))
    (dolist (case `((day   ,wednesday ,(1+ wednesday))
                    (week  ,(org-stat-test--day 1 12 2026) ,(org-stat-test--day 1 19 2026))
                    (month ,(org-stat-test--day 1 1 2026) ,(org-stat-test--day 2 1 2026))
                    (year  ,(org-stat-test--day 1 1 2026) ,(org-stat-test--day 1 1 2027))
                    (3     ,(- wednesday 2) ,(1+ wednesday))))
      (pcase-let ((`(,unit ,start ,end) case))
        (should (equal (cdr (org-stat--period unit wednesday)) (list start end)))))
    (should (equal (org-stat--period 'month (org-stat-test--day 2 10 2024))
                   (list 'month (org-stat-test--day 2 1 2024) (org-stat-test--day 3 1 2024))))
    (should-error (org-stat--period 0 wednesday) :type 'user-error)))

(ert-deftest org-stat-shift-periods ()
  (let ((january (org-stat--period 'month (org-stat-test--day 1 31 2026))))
    (should (equal (org-stat--shift january 1) (org-stat--period 'month (org-stat-test--day 2 1 2026))))
    (should (equal (org-stat--shift january -1) (org-stat--period 'month (org-stat-test--day 12 1 2025)))))
  (let ((range (org-stat--range (org-stat-test--day 1 1 2026) (org-stat-test--day 1 3 2026))))
    (should (equal (org-stat--shift range 1)
                   (org-stat--range (org-stat-test--day 1 4 2026) (org-stat-test--day 1 6 2026)))))
  (should-error (org-stat--range 10 9) :type 'user-error))

(ert-deftest org-stat-merge-spans ()
  (dolist (case '((nil nil)
                  (((5 . 9) (1 . 3)) ((1 . 3) (5 . 9)))
                  (((1 . 5) (3 . 8) (8 . 10)) ((1 . 10)))
                  (((1 . 10) (2 . 3)) ((1 . 10)))))
    (should (equal (org-stat--merge (copy-tree (car case))) (cadr case)))))

(ert-deftest org-stat-daily-splits-at-midnight ()
  (let* ((day (org-stat-test--day 1 1 2026))
         (spans (list (cons (org-stat-test--at day 23 0) (org-stat-test--at (1+ day) 1 0))))
         (days (org-stat--daily day (+ day 3) spans)))
    (should (equal (mapcar #'org-stat-day-minutes days) '(60 60 0)))
    (should (equal (org-stat-day-spans (aref days 1))
                   (list (cons (org-stat--midnight (1+ day)) (org-stat-test--at (1+ day) 1 0)))))))

(ert-deftest org-stat-tag-totals-count-shared-time-once ()
  (let ((tasks (list (make-org-stat-task :tags '("work") :spans '((0 . 90)))
                     (make-org-stat-task :tags '("work" "home") :spans '((60 . 120)))
                     (make-org-stat-task :tags nil :spans '((200 . 210))))))
    (should (equal (org-stat--tag-totals tasks)
                   `(("work" . 120) ("home" . 60) (,org-stat--untagged . 10))))))

(ert-deftest org-stat-collect-clips-and-groups-clocks ()
  (org-stat-test--with-agenda
    (let ((tasks (org-stat--read-tasks (org-stat-test--day 1 1 2026) (org-stat-test--day 1 3 2026))))
      (should (equal (org-stat-test--titles tasks) '(("Task A" . 210) ("Task B" . 60))))
      (should (equal (org-stat-task-tags (cadr tasks)) '("work" "home")))
      (should (equal (org-stat-task-file (car tasks)) (file-name-nondirectory (car org-agenda-files)))))))

(ert-deftest org-stat-collect-open-clock-only-when-active ()
  (org-stat-test--with-agenda
    (let ((saturday (org-stat-test--day 1 3 2026)))
      (should-not (org-stat--read-tasks saturday (1+ saturday)))
      (with-current-buffer (org-get-agenda-file-buffer (car org-agenda-files))
        (goto-char (point-min))
        (re-search-forward "^CLOCK: \\[2026-01-03 Sat 08:00\\]$")
        (set-marker org-clock-marker (line-beginning-position)))
      ;; The clock is still running now, long after the end of the period.
      (should (equal (org-stat-test--titles (org-stat--read-tasks saturday (1+ saturday)))
                     '(("Task C" . 960)))))))

(ert-deftest org-stat-summarize-applies-tag-filter ()
  (org-stat-test--with-agenda
    (with-temp-buffer
      (let ((start (org-stat-test--day 1 1 2026)))
        (setq org-stat--view (org-stat--range start (1+ start))
              org-stat--all-tasks (org-stat--read-tasks start (+ start 2)))
        (let ((report (org-stat--summarize)))
          (should (= (org-stat-report-total report) 240))
          (should (equal (mapcar #'org-stat-day-minutes (org-stat-report-days report)) '(180 60))))
        (setq org-stat--filter "home")
        (let ((report (org-stat--summarize)))
          (should (= (org-stat-report-total report) 60))
          (should (equal (org-stat-test--titles (org-stat-report-tasks report)) '(("Task B" . 60))))
          ;; Equal totals keep no particular order.
          (should (equal (sort (copy-sequence (org-stat-report-tags report))
                               (lambda (a b) (string< (car a) (car b))))
                         '(("home" . 60) ("work" . 60)))))))))

(defmacro org-stat-test--with-dashboard (tabs &rest body)
  "Open the dashboard on 1 Jan 2026 with TABS and run BODY in its buffer."
  (declare (indent 1) (debug t))
  `(org-stat-test--with-agenda
     (let ((org-stat-tabs ,tabs)
           (org-stat-default-tab 1)
           (org-stat-default-period 'day)
           (org-stat--widgets (copy-alist org-stat--widgets)))
       (cl-letf (((symbol-function 'org-stat--today)
                  (lambda () (org-stat-test--day 1 1 2026))))
         (unwind-protect
             (progn (org-stat) ,@body)
           (when-let* ((buffer (get-buffer "*Org Stat*"))) (kill-buffer buffer)))))))

(defun org-stat-test--text ()
  "Return the dashboard text without properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest org-stat-dashboard-opens-today-with-every-builtin-widget ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (let ((text (org-stat-test--text)))
      (should (string-match-p " DAY +Thursday 01 Jan 2026" text))
      ;; Tab numbers are key hints: hidden by default, muted once shown.
      (should-not (string-search "2 ▦" text))
      (org-stat-toggle-hints)
      (goto-char (point-min))
      (search-forward "2 ▦")
      (should (memq 'org-stat-label (ensure-list (get-text-property (- (point) 3) 'face))))
      ;; The selected tab is a badge button.
      (goto-char (point-min))
      (search-forward "All")
      (should (eq (get-text-property (1- (point)) 'face) 'org-stat-selected))
      (should (button-at (1- (point))))
      (should (string-search "Total  3:00 " text))
      (dolist (heading '("◷ Timeline" "◆ Tasks" "# Tags" "09:00 ━ 11:00" "Task A" "#work"))
        (should (string-search heading text)))
      ;; Sessions sit right under the bar, starting where it starts.
      (should (string-match-p "│\\(.*\\)│ +3:00\n *09:00" text))
      (goto-char (point-min))
      (search-forward "09:00 ━")
      (let ((column (- (current-column) 7)))
        (forward-line -1)
        (should (equal (char-before (+ (pos-bol) column)) ?│)))
      ;; A single day has no heatmap beside other widgets, only on its own tab.
      (should-not (string-match-p "▦ Heatmap +less" text))
      (org-stat-select-tab 2)
      (should (string-match-p "▦ Heatmap +less" (org-stat-test--text)))
      (org-stat-toggle-hints)
      (should (string-match-p "▦ Heatmap +\n" (org-stat-test--text)))
      (should-not (string-search "Task A" (org-stat-test--text))))))

(ert-deftest org-stat-dashboard-fits-window-width ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (dolist (width '(40 80 120))
      (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
        (dolist (unit '(day week month year))
          (org-stat--show (org-stat--period unit (org-stat-test--day 1 1 2026)))
          (dotimes (tab (length org-stat-tabs))
            (org-stat-select-tab (1+ tab))
            (goto-char (point-min))
            (while (not (eobp))
              (should (<= (string-width (buffer-substring (pos-bol) (pos-eol))) width))
              (forward-line))))))))

(ert-deftest org-stat-user-widgets-render-in-tab-order ()
  (org-stat-test--with-dashboard '((:name "Mine" :icon "*" :widgets (first broken tasks)))
    (org-stat-define-widget 'first
      :render (lambda (report)
                (insert "FIRST " (number-to-string (org-stat-report-total report)) "\n")))
    (org-stat-define-widget 'broken :render (lambda (_) (error "Boom")))
    (org-stat--render)
    (let ((text (org-stat-test--text)))
      (should (string-search "FIRST 180" text))
      (should (string-search "broken: Boom" text))
      (should (< (string-search "FIRST" text) (string-search "broken" text)
                 (string-search "Task A" text)))
      (should-not (string-search "Timeline" text)))))

(ert-deftest org-stat-dynamic-widgets-redraw-in-place ()
  (org-stat-test--with-dashboard '((:name "Live" :icon "*" :widgets (first live tasks)))
    (let ((ticks 0))
      (org-stat-define-widget 'first :dynamic t
        :render (lambda (_) (when (> ticks 0) (insert "FIRST\n"))))
      (org-stat-define-widget 'live :dynamic t
        :render (lambda (_) (insert (format "TICK %d\n" ticks))))
      (org-stat--render)
      (should (string-search "TICK 0" (org-stat-test--text)))
      (should (timerp org-stat--timer))
      (setq ticks 1)
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t)))
        (org-stat--tick (current-buffer))
        (org-stat--tick (current-buffer)))
      (let ((text (org-stat-test--text)))
        (should-not (string-search "TICK 0" text))
        (should (= 1 (how-many "^FIRST$" (point-min) (point-max))))
        (should (< (string-search "FIRST" text) (string-search "TICK 1" text)
                   (string-search "Task A" text))))
      (org-stat-quit)
      (should-not org-stat--timer))))

(ert-deftest org-stat-day-link-opens-a-tab-with-a-timeline ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (org-stat--select 'week)
    (org-stat-select-tab 2)
    (goto-char (point-min))
    (let ((button (text-property-search-forward 'day (org-stat-test--day 1 1 2026) #'eql)))
      (goto-char (prop-match-beginning button)))
    (push-button)
    (should (equal org-stat--view (org-stat--period 'day (org-stat-test--day 1 1 2026))))
    ;; The first tab with a timeline.
    (should (= org-stat--tab 1))
    (should (equal org-stat--back (cons 2 (org-stat--period 'week (org-stat-test--day 1 1 2026)))))))

(ert-deftest org-stat-reopen-keeps-tab-filter-and-kind-of-period ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (org-stat--show (org-stat--period 'week (org-stat-test--day 12 1 2025)))
    (org-stat-select-tab 4)
    (org-stat-filter-tag "home")
    (org-stat-quit)
    (org-stat)
    (should (equal org-stat--view (org-stat--period 'week (org-stat-test--day 1 1 2026))))
    (should (= org-stat--tab 4))
    (should (equal org-stat--filter "home"))
    (should-not org-stat--back)
    (let ((range (org-stat--range (org-stat-test--day 12 1 2025) (org-stat-test--day 12 3 2025))))
      (org-stat--show range)
      (org-stat)
      (should (equal org-stat--view range)))))

(ert-deftest org-stat-hints-follow-the-keymap ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (let ((org-stat-mode-map (copy-keymap org-stat-mode-map))
          (org-stat-daily-note-function nil))
      (keymap-set org-stat-mode-map "W" #'org-stat-show-week)
      (keymap-set org-stat-mode-map "w" nil)
      (cl-letf (((symbol-function 'org-clocking-p) #'ignore))
        (let ((hints (mapcar #'substring-no-properties (org-stat--hint-strings))))
          ;; The key replaces its letter in the label, or precedes a label without it.
          (let ((week (car (member "Week" (org-stat--hint-strings)))))
            (should (eq (get-text-property 0 'face week) 'org-stat-key))
            (should (eq (get-text-property 1 'face week) 'org-stat-muted)))
          (should (member "Week" hints))
          (should (member "[ prev" hints))
          (should (member "g refresh" hints))
          (should-not (member "week" hints))
          (dolist (hidden '("back" "clock" "note"))
            (should-not (member hidden hints))))
        (setq org-stat--back (cons 1 org-stat--view))
        (should (member "back" (mapcar #'substring-no-properties (org-stat--hint-strings))))))))

(ert-deftest org-stat-total-aligns-right ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 100)))
      (org-stat--render)
      (goto-char (point-min))
      (search-forward "Total  3:00 ")
      (should (= (current-column) (org-stat--right-edge-for-test))))))

(ert-deftest org-stat-header-slots-and-badges ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 100)))
      (org-stat-filter-tag "home")
      (goto-char (point-min))
      ;; The header comes first, above the tabs, in its own badge style.
      (search-forward " DAY")
      (should (eq (get-text-property (1- (point)) 'face) 'org-stat-badge-header))
      (should (< (point) (save-excursion (search-forward "◈ All"))))
      (let ((line (buffer-substring-no-properties (pos-bol) (pos-eol))))
        ;; The filter sits in the middle, between the period and the total.
        (should (string-match-p "DAY .*  #home  ×  x  .*Total  1:00 $" line)))
      ;; The dates beside the badge are bold, with no background of their own.
      (search-forward "Thursday")
      (should (equal (get-text-property (1- (point)) 'face) 'bold))
      (search-forward "#home")
      (should (eq (get-text-property (point) 'face) 'org-stat-badge-muted))
      (let ((filter (point)))
        ;; Padding after a badge never inherits its background.
        (search-forward "×  x ")
        (should-not (get-text-property (point) 'face))
        (let ((inhibit-read-only t) (org-stat-content-width 60))
          (goto-char (point-max))
          (org-stat-insert-heading 'note "detail")
          (re-search-backward "Note +detail")
          (search-forward "detail")
          (should-not (get-text-property (- (point) 7) 'face)))
        (push-button filter))
      (should-not org-stat--filter)
      ;; Widget headings are badges too.
      ;; Tasks and tags show their count beside the title and their detail at the right edge.
      (re-search-forward "◆ Tasks +2 +0:30 overlap counted once$")
      (should (eq (get-text-property (match-beginning 0) 'face) 'org-stat-badge))
      (should (= (current-column) (org-stat--right-edge-for-test)))
      ;; The count is a muted badge right against the title badge.
      (goto-char (pos-bol))
      (search-forward " 2 ")
      (should (eq (get-text-property (1- (point)) 'face) 'org-stat-badge-muted))
      (should (eq (get-text-property (- (point) 4) 'face) 'org-stat-badge))
      (re-search-forward "# Tags +2 \n")
      ;; Explanations live in tooltips, not in the heading line.
      (should (equal (get-text-property (match-beginning 0) 'help-echo) "Shared time counts once per tag"))
      ;; Left badges share one width, so the text after them starts in one column.
      (should (= (string-width (org-stat--left-badge "DAY"))
                 (string-width (org-stat--left-badge (org-stat--label 'tags)))))
      (let ((org-stat-badges nil)
            (org-stat-header-slots '(:left nil :middle nil :right (lambda (_) "RIGHT"))))
        (org-stat--render)
        (goto-char (point-min))
        (search-forward "RIGHT")
        (should (= (current-column) (org-stat--right-edge-for-test)))
        (should-not (string-search "DAY" (org-stat-test--text)))
        (should (equal (org-stat-badge "X") "X")))
      (cl-letf (((symbol-function 'org-clocking-p) (lambda () t)))
        (should (eq (get-text-property 1 'face (org-stat-badge "X" 'active)) 'org-stat-badge-active))))))

(ert-deftest org-stat-question-mark-toggles-hints ()
  (let ((org-stat-show-hints (default-value (quote org-stat-show-hints))))
    (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
      (should-not (string-search "quit" (org-stat-test--text)))
      (org-stat-toggle-hints)
      (should (string-search "quit" (org-stat-test--text)))
      (should (eq (keymap-lookup org-stat-mode-map "?") #'org-stat-toggle-hints)))))

(defun org-stat--right-edge-for-test ()
  "Return the right edge of the dashboard as laid out by the last render."
  (+ (length (cdr org-stat--layout)) (car org-stat--layout)))

(ert-deftest org-stat-task-timeline-shows-a-row-per-task-for-a-day ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (org-stat-select-tab 3)
    (goto-char (point-min))
    (search-forward "Task timeline")
    (dolist (title '("Task A" "Task B"))
      (search-forward title)
      (should (get-text-property (1- (point)) 'task))
      (should (string-search "━" (buffer-substring (point) (pos-eol)))))
    (org-stat--show (org-stat--period 'week (org-stat-test--day 1 1 2026)))
    (should-not (string-search "Task timeline" (org-stat-test--text)))))

(ert-deftest org-stat-note-shows-the-day-note ()
  (let* ((note (make-temp-file "org-stat-note" nil ".org"
                               ":PROPERTIES:\n:ID: x\n:END:\n#+TITLE: Day\n\n* Plan\nShip [[https://example.org][it]]\n- \n"))
         (days nil)
         (org-stat-daily-note-function (lambda (time) (push time days) note)))
    (unwind-protect
        (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
          (let ((text (org-stat-test--text)))
            (should (string-search "✎ Note" text))
            ;; Stars and empty list items are dropped; the heading face marks the heading.
            (should (string-match-p "^ *Plan\n *Ship it\n\n" text))
            ;; Lines keep Org faces: headings and links look as they do in the note.
            (goto-char (point-min))
            (search-forward "Plan")
            (should (memq 'org-level-1 (ensure-list (get-text-property (1- (point)) 'face))))
            (search-forward "Ship it")
            (should (memq 'org-link (ensure-list (get-text-property (1- (point)) 'face))))
            (should-not (string-search "#+TITLE" text))
            (should-not (string-search ":ID:" text)))
          (should (equal (car days) (* 60 (org-stat--midnight (org-stat-test--day 1 1 2026)))))
          (org-stat-daily-note)
          (should (equal buffer-file-name note))
          (kill-buffer))
      (delete-file note))))

(ert-deftest org-stat-daily-note-creates-a-missing-note ()
  (let* ((missing (expand-file-name "org-stat-missing-note.org" temporary-file-directory))
         (created nil)
         (org-stat-daily-note-function (lambda (_) nil))
         (org-stat-daily-note-create-function (lambda (time) (setq created time))))
    (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
      (org-stat-daily-note)
      (should (equal created (* 60 (org-stat--midnight (org-stat-test--day 1 1 2026)))))
      ;; A path that does not exist yet opens a new buffer without a create function.
      (let ((org-stat-daily-note-function (lambda (_) missing))
            (org-stat-daily-note-create-function nil))
        (org-stat-daily-note)
        (should (equal buffer-file-name missing))
        (should-not (file-exists-p missing))
        (kill-buffer))
      (let ((org-stat-daily-note-create-function nil))
        (should-error (org-stat-daily-note) :type 'user-error)))))

(ert-deftest org-stat-pomodoro-starts-on-task-at-point-or-stops ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (let ((active nil) calls)
      (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
                ((symbol-function 'org-pomodoro-active-p) (lambda () active))
                ((symbol-function 'org-pomodoro)
                 (lambda (&rest _)
                   (push (if (derived-mode-p 'org-mode)
                             (substring-no-properties (org-get-heading t t t t))
                           'stop)
                         calls))))
        (goto-char (point-min))
        (should-error (org-stat-pomodoro) :type 'user-error)
        (search-forward "Task B")
        (org-stat-pomodoro)
        (should (equal calls '("Task B")))
        (setq active t)
        (goto-char (point-min))
        (org-stat-pomodoro)
        (should (equal calls '(stop "Task B")))))))

(ert-deftest org-stat-clock-shows-its-key ()
  (let ((org-clock-heading "Running task")
        (org-clock-start-time (current-time)))
    (cl-letf (((symbol-function 'org-clocking-p) (lambda () t))
              ((symbol-function 'org-clock-goto) (lambda () (throw 'visited t))))
      (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
        (goto-char (point-min))
        (should (search-forward "[o] Running task" nil t))
        (should (catch 'visited (push-button (1- (point))) nil))))))

(ert-deftest org-stat-year-heatmap-shows-month-calendars ()
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (org-stat--show (org-stat--period 'year (org-stat-test--day 1 1 2026)))
    (org-stat-select-tab 2)
    (let ((text (org-stat-test--text)))
      (dolist (month '("January 2026" "June 2026" "December 2026"))
        (should (string-search month text)))
      (should (string-search "Mo Tu We Th Fr Sa Su" text)))
    (goto-char (point-min))
    (let ((today (text-property-search-forward 'day (org-stat-test--day 1 1 2026) #'eql))
          (clocked (text-property-search-forward 'day (org-stat-test--day 1 2 2026) #'eql)))
      (should (equal (buffer-substring-no-properties (prop-match-beginning today) (prop-match-end today))
                     " 1 "))
      (should (eq (get-text-property (prop-match-beginning today) 'face) 'org-stat-today))
      ;; A clocked day gets a heat background (inverse video without colors), unlike idle days.
      (should (consp (get-text-property (prop-match-beginning clocked) 'face)))))
  (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
    (let ((year (org-stat--period 'year (org-stat-test--day 1 1 2026))))
      (org-stat--show year)
      (org-stat-select-tab 2)
      (goto-char (point-min))
      (let ((title (text-property-search-forward 'month (org-stat-test--day 6 1 2026) #'eql)))
        (should (eq (get-text-property (prop-match-beginning title) 'mouse-face) 'org-stat-hover))
        (push-button (prop-match-beginning title)))
      (should (equal org-stat--view (org-stat--period 'month (org-stat-test--day 6 1 2026))))
      (should (= org-stat--tab 2))
      (org-stat-back)
      (should (equal org-stat--view year)))
    (goto-char (point-min))
    (let ((day (text-property-search-forward 'day nil (lambda (_ value) value))))
      (should (equal (get-text-property (prop-match-beginning day) 'mouse-face) '(org-stat-hover)))
      ;; Each day highlights alone, even when cells touch.
      (should-not (eq (get-text-property (prop-match-beginning day) 'mouse-face)
                      (get-text-property (prop-match-end day) 'mouse-face)))))
  (let ((org-stat-heatmap-style 'contributions))
    (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
      (org-stat--show (org-stat--period 'year (org-stat-test--day 1 1 2026)))
      (org-stat-select-tab 2)
      (should-not (string-search "January 2026" (org-stat-test--text))))))

(defconst org-stat-test--habits "\
* TODO Meditate
SCHEDULED: <2026-01-02 Fri .+1d>
:PROPERTIES:
:STYLE: habit
:EFFORT: 0:30
:END:
:LOGBOOK:
CLOCK: [2026-01-01 Thu 07:00]--[2026-01-01 Thu 07:10] =>  0:10
- State \"DONE\"       from \"TODO\"       [2025-12-31 Wed 18:00]
:END:
* TODO Words
SCHEDULED: <2026-01-01 Thu +1d>
:PROPERTIES:
:STYLE: habit
:HABIT_REPETITIONS: 3
:END:
:LOGBOOK:
- State \"DONE\"       from \"TODO\"       [2026-01-01 Thu 09:00]
- State \"DONE\"       from \"TODO\"       [2025-12-31 Wed 10:00]
- State \"DONE\"       from \"TODO\"       [2025-12-31 Wed 11:00]
- State \"DONE\"       from \"TODO\"       [2025-12-31 Wed 12:00]
:END:
* TODO Sport
SCHEDULED: <2026-01-02 Fri .+1d>
:PROPERTIES:
:STYLE: habit
:OWH_CONFIG: (:window-specs ((:duration (:days 1) :repetitions 1)) :only-days (:monday :wednesday :friday))
:END:
:LOGBOOK:
- State \"DONE\"       from \"TODO\"       [2025-12-31 Wed 18:00]
:END:
- CLOSING NOTE [2025-12-31 Wed 18:00]
- CLOSING NOTE [2025-12-29 Mon 18:00] \\\\
  Felt great
* Reading
:PROPERTIES:
:EFFORT: 1:00
:END:
"
  "Habits fixture: effort with partial clocks, three completions a day,
weekdays from OWH_CONFIG with a note, and a non-habit with an effort.")

(defmacro org-stat-test--with-habits (&rest body)
  "Open the Habits tab on 1 Jan 2026 over `org-stat-test--habits' and run BODY."
  (declare (indent 0) (debug t))
  `(let ((org-stat-test--agenda org-stat-test--habits))
     (org-stat-test--with-dashboard (default-value 'org-stat-tabs)
       (org-stat-select-tab (length org-stat-tabs))
       ,@body)))

(defun org-stat-test--habit-cell (title day)
  "Move to the cell of habit TITLE on absolute DAY and return its text."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (text-property-search-forward 'day day #'eql))
      (let ((habit (get-text-property (1- (point)) 'habit)))
        (when (and habit (equal (org-stat-habit-title habit) title))
          (setq found (button-at (1- (point)))))))
    (goto-char (button-start found))
    (string-trim (button-label found))))

(defun org-stat-test--file-text ()
  "Return the text of the agenda fixture buffer."
  (with-current-buffer (find-buffer-visiting (car org-agenda-files))
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest org-stat-habits-read-org-habits ()
  (let ((org-stat-test--agenda org-stat-test--habits))
    (org-stat-test--with-agenda
      (cl-letf (((symbol-function 'org-stat--today) (lambda () (org-stat-test--day 1 1 2026))))
        (let ((habits (org-stat--habits))
              (jan1 (org-stat-test--day 1 1 2026))
              (dec31 (org-stat-test--day 12 31 2025)))
          (pcase-let ((`(,meditate ,words ,sport) habits))
            ;; Only STYLE habit headings count; an effort alone does not make a habit.
            (should (equal (mapcar #'org-stat-habit-title habits) '("Meditate" "Words" "Sport")))
            (should (equal (mapcar #'org-stat-habit-repetitions habits) '(1 3 1)))
            (should (equal (mapcar #'org-stat-habit-effort habits) '(30 nil nil)))
            ;; Weekdays come from plain HABIT_DAYS, or OWH_CONFIG as a fallback.
            (should (equal (org-stat-habit-days sport) '(1 3 5)))
            (should (= (org-stat--habit-done words dec31) 3))
            ;; A state change and closing note with one timestamp are one completion.
            (should (= (org-stat--habit-done sport dec31) 1))
            ;; Clocked time is progress towards the effort, not a completion.
            (should (= (org-stat--habit-minutes meditate jan1) 10))
            (should (= (org-stat--habit-done meditate jan1) 0))
            (should (< 0.3 (org-stat--habit-progress meditate jan1) 0.4))
            (should (equal (org-stat--habit-stats meditate) "1 days  1 streak"))
            (should (equal (org-stat--habit-stats words) "1 days  1 streak"))
            ;; Days a habit is not due do not break its streak.
            (should (equal (org-stat--habit-stats sport) "2 days  2 streak"))))))))

(ert-deftest org-stat-habits-ignore-style-case ()
  (let ((org-stat-test--agenda
         (concat "* Apply for jobs\n:PROPERTIES:\n:STYLE: Habit\n:END:\n"
                 "* Read\n:PROPERTIES:\n:STYLE: HABIT\n:END:\n"
                 "* Other\n:PROPERTIES:\n:STYLE: habitual\n:END:\n")))
    (org-stat-test--with-agenda
      (with-current-buffer (org-get-agenda-file-buffer (car org-agenda-files))
        (let ((case-fold-search nil))
          (should (equal (mapcar #'org-stat-habit-title (org-stat--habits))
                         '("Apply for jobs" "Read"))))))))

(ert-deftest org-stat-habits-count-repeated-timestamps ()
  ;; Past completions logged from the dashboard all share noon as their time.
  (let ((org-stat-test--agenda
         (concat "* TODO Apply\n:PROPERTIES:\n:STYLE: habit\n:HABIT_REPETITIONS: 6\n:END:\n"
                 (apply #'concat (make-list 3 "- State \"DONE\"       from \"TODO\"       [2026-12-15 Tue 12:00]\n"))
                 "- CLOSING NOTE [2026-12-15 Tue 12:00]\n"
                 "- CLOSING NOTE [2026-12-15 Tue 15:23]\n")))
    (org-stat-test--with-agenda
      (should (= (org-stat--habit-done (car (org-stat--habits)) (org-stat-test--day 12 15 2026)) 4)))))

(ert-deftest org-stat-habits-plain-properties-win ()
  (let ((org-stat-test--agenda "* TODO Run\n:PROPERTIES:\n:STYLE: habit\n:HABIT_REPETITIONS: 2\n:HABIT_DAYS: Tue thu\n:OWH_CONFIG: (:window-specs ((:repetitions 5)) :only-days (:monday))\n:END:\n"))
    (org-stat-test--with-agenda
      (let ((habit (car (org-stat--habits))))
        (should (= (org-stat-habit-repetitions habit) 2))
        (should (equal (org-stat-habit-days habit) '(2 4)))))))

(ert-deftest org-stat-habits-grid-fits-and-colors-progress ()
  (org-stat-test--with-habits
    (let ((jan1 (org-stat-test--day 1 1 2026)))
      (should (string-match-p "✓ Habits +3" (org-stat-test--text)))
      (should (equal (org-stat-test--habit-cell "Words" jan1) "1/3"))
      (should (string-search "1/3 done" (get-text-property (point) 'help-echo)))
      (should (equal (org-stat-test--habit-cell "Meditate" jan1) "10"))
      (should (string-search "0:10/0:30 clocked" (get-text-property (point) 'help-echo)))
      (should (consp (get-text-property (point) 'face)))
      (should (equal (org-stat-test--habit-cell "Meditate" (org-stat-test--day 12 31 2025)) "✓"))
      ;; Thursday is not a Sport day: blank instead of an empty dot.
      (should (equal (org-stat-test--habit-cell "Sport" jan1) ""))
      (should (string-search "not due" (get-text-property (point) 'help-echo)))
      (dolist (width '(40 80 120))
        (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
          (org-stat--render)
          (goto-char (point-min))
          (while (not (eobp))
            (should (<= (string-width (buffer-substring (pos-bol) (pos-eol))) width))
            (forward-line)))))))

(ert-deftest org-stat-habits-cells-log-completions ()
  (org-stat-test--with-habits
    (let ((jan1 (org-stat-test--day 1 1 2026))
          (dec30 (org-stat-test--day 12 30 2025))
          todo)
      (cl-letf (((symbol-function 'org-todo)
                 (lambda (&rest args) (push (cons (org-get-heading t t t t) args) todo))))
        ;; Below today's goal, a click logs a completion the way Org does.
        (org-stat-test--habit-cell "Words" jan1)
        (push-button)
        (should (equal (org-stat-test--habit-cell "Words" jan1) "2/3"))
        (should-not todo)
        ;; The completion that reaches today's goal goes through org-todo.
        (push-button)
        (should (equal todo '(("Words" done))))
        ;; Past days get a state change line at noon.
        (org-stat-test--habit-cell "Meditate" dec30)
        (push-button)
        (should (string-match-p "- State \"DONE\" +from \"TODO\" +\\[2025-12-30 [^]]* 12:00\\]"
                                (org-stat-test--file-text)))
        (should (equal (org-stat-test--habit-cell "Meditate" dec30) "✓"))
        (should-not (buffer-modified-p (find-buffer-visiting (car org-agenda-files))))))))

(ert-deftest org-stat-habits-removing-asks-first ()
  (org-stat-test--with-habits
    (let ((dec31 (org-stat-test--day 12 31 2025))
          (dec29 (org-stat-test--day 12 29 2025))
          (answer nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) answer)))
        (org-stat-test--habit-cell "Words" dec31)
        (should-error (org-stat-habit-decrement) :type 'user-error)
        (should (equal (org-stat-test--habit-cell "Words" dec31) "3"))
        (setq answer t)
        (org-stat-habit-decrement)
        (should (equal (org-stat-test--habit-cell "Words" dec31) "2/3"))
        ;; A closing note goes with the note text after it.
        (org-stat-test--habit-cell "Sport" dec29)
        (org-stat-habit-decrement)
        (should-not (string-search "2025-12-29" (org-stat-test--file-text)))
        (should-not (string-search "Felt great" (org-stat-test--file-text)))
        (should (string-search "* Reading" (org-stat-test--file-text)))
        (org-stat-test--habit-cell "Sport" dec29)
        (should-error (org-stat-habit-decrement) :type 'user-error)))))

(defvar org-pomodoro-length)
(defvar org-pomodoro-short-break-length)
(defvar org-pomodoro-long-break-length)

(ert-deftest org-stat-pomodoro-phases ()
  (let ((org-pomodoro-length 20)
        (org-pomodoro-short-break-length 5)
        (org-pomodoro-long-break-length 15))
    (dolist (case '((:pomodoro 445.2 "FOCUS" "07:26 left" "12:34" "20:00" org-stat-active)
                    (:overtime -85.2 "OVERTIME" "+01:25" "21:25" "20:00" warning)
                    (:short-break 192 "SHORT BREAK" "03:12 left" "01:48" "05:00" org-stat-duration)
                    (:long-break 600 "LONG BREAK" "10:00 left" "05:00" "15:00" org-stat-duration)))
      (pcase-let ((`(,state ,seconds ,label ,time ,spent ,target ,face) case))
        (cl-letf (((symbol-function 'org-pomodoro-remaining-seconds) (lambda () seconds)))
          (pcase-let ((`(,top ,bar ,bottom) (org-stat--pomodoro (assq state org-stat--phases) 40)))
            (should (equal top (concat "◉ " label "   " time)))
            (should (eq (get-text-property 0 'face top) face))
            (should (= (string-width bar) 40))
            (should (equal bottom (concat spent " elapsed   ·   " target " target")))))))))

;;; org-stat-test.el ends here
