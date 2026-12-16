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
  (mapcar (lambda (task) (cons (org-stat--task-title task) (org-stat--task-minutes task)))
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
    (should (equal (mapcar #'org-stat--day-minutes days) '(60 60 0)))
    (should (equal (org-stat--day-spans (aref days 1))
                   (list (cons (org-stat--midnight (1+ day)) (org-stat-test--at (1+ day) 1 0)))))))

(ert-deftest org-stat-tag-totals-count-shared-time-once ()
  (let ((tasks (list (make-org-stat--task :tags '("work") :spans '((0 . 90)))
                     (make-org-stat--task :tags '("work" "home") :spans '((60 . 120)))
                     (make-org-stat--task :tags nil :spans '((200 . 210))))))
    (should (equal (org-stat--tag-totals tasks)
                   `(("work" . 120) ("home" . 60) (,org-stat--untagged . 10))))))

(ert-deftest org-stat-collect-clips-and-groups-clocks ()
  (org-stat-test--with-agenda
    (let ((tasks (org-stat--read-tasks (org-stat-test--day 1 1 2026) (org-stat-test--day 1 3 2026))))
      (should (equal (org-stat-test--titles tasks) '(("Task A" . 210) ("Task B" . 60))))
      (should (equal (org-stat--task-tags (cadr tasks)) '("work" "home")))
      (should (equal (org-stat--task-file (car tasks)) (file-name-nondirectory (car org-agenda-files)))))))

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
          (should (= (org-stat--report-total report) 240))
          (should (equal (mapcar #'org-stat--day-minutes (org-stat--report-days report)) '(180 60))))
        (setq org-stat--filter "home")
        (let ((report (org-stat--summarize)))
          (should (= (org-stat--report-total report) 60))
          (should (equal (org-stat-test--titles (org-stat--report-tasks report)) '(("Task B" . 60))))
          ;; Equal totals keep no particular order.
          (should (equal (sort (copy-sequence (org-stat--report-tags report))
                               (lambda (a b) (string< (car a) (car b))))
                         '(("home" . 60) ("work" . 60)))))))))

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
