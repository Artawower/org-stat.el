;;; org-stat.el --- Dashboards of clocked time across Org agenda files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Artur Yaroshenko

;; Author: Artur Yaroshenko <artawower@protonmail.com>
;; URL: https://github.com/artawower/org-stat.el
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.1.3
;; Keywords: calendar, outlines

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;; Browse clocked time from Org CLOCK entries as an ASCII dashboard: a
;; contribution heatmap, a per-day timeline of active periods and gaps, and
;; totals per task and tag for a day, week, month, year or custom range.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'calendar)
(require 'color)
(require 'org-clock)
(require 'org-element)

(defgroup org-stat nil
  "Activity reports from Org clocks."
  :group 'org)

(defcustom org-stat-directory nil
  "Limit agenda files to this directory and its subdirectories."
  :type '(choice (const nil) directory))

(defcustom org-stat-default-period 'day
  "Period containing today to open, or a number of days ending today."
  :type '(choice (const day) (const week) (const month) (const year) natnum))

(defcustom org-stat-default-tab 1
  "Number of the tab in `org-stat-tabs' to open in a new dashboard."
  :type 'natnum)

(defcustom org-stat-tabs
  '((:name "All"      :icon "◈" :widgets (clock heatmap timeline note tasks tags))
    (:name "Heatmap"  :icon "▦" :widgets (heatmap))
    (:name "Timeline" :icon "◷" :widgets (clock timeline task-timeline note))
    (:name "Tasks"    :icon "◆" :widgets (tasks))
    (:name "Tags"     :icon "#" :widgets (tags))
    (:name "Habits"   :icon "✓" :widgets (habits)))
  "Dashboard tabs in display order, each listing its widgets top to bottom.
Widgets are names registered with `org-stat-define-widget'."
  :type '(repeat (list (const :name) (string :tag "Name")
                       (const :icon) (string :tag "Icon")
                       (const :widgets) (repeat (symbol :tag "Widget")))))

(defcustom org-stat-heatmap-scale '((0 "·") (1 "░") (60 "▒") (180 "▓") (360 "█"))
  "Minimum minutes and single-column glyphs, ascending from zero.
Colors interpolate between the `org-stat-empty' and `org-stat-hot' faces."
  :type '(repeat (list (natnum :tag "Minutes") (string :tag "Glyph"))))

(defcustom org-stat-width 96
  "Maximum dashboard width in columns, or nil to use the whole window."
  :type '(choice (const :tag "Full width" nil) natnum))

(defcustom org-stat-padding 2
  "Minimum space on each side when the window is wide enough."
  :type 'natnum)

(defcustom org-stat-heatmap-columns nil
  "Maximum weekday column width, or nil to fill the dashboard."
  :type '(choice (const :tag "Automatic" nil) natnum))

(defcustom org-stat-local-tags-only nil
  "Ignore inherited tags instead of following `org-use-tag-inheritance'."
  :type 'boolean)

(defcustom org-stat-compact-after 31
  "Use a compact contribution grid for longer periods, in days."
  :type 'natnum)

(defcustom org-stat-weeks-per-row 53
  "Maximum weeks in each block of the compact calendar."
  :type 'natnum)

(defcustom org-stat-heatmap-style 'months
  "Heatmap layout for periods longer than `org-stat-compact-after' days."
  :type '(choice (const :tag "Month calendars" months)
                 (const :tag "Contribution graph" contributions)))

(defcustom org-stat-timeline-width nil
  "Maximum timeline width, or nil to fill the dashboard."
  :type '(choice (const :tag "Automatic" nil) natnum))

(defcustom org-stat-clock-width 54
  "Maximum width of the live clock widget, or nil to hide it."
  :type '(choice (const :tag "Hidden" nil) natnum))

(defcustom org-stat-timeline-glyphs '("━" "┄")
  "Single-column glyphs for clocked time and gaps."
  :type '(list (string :tag "Active") (string :tag "Gap")))

(defcustom org-stat-show-idle-days nil
  "Keep idle timeline rows even for periods longer than a week."
  :type 'boolean)

(defcustom org-stat-date-format "%d %b %Y"
  "Date format used in the dashboard title and day tooltips."
  :type 'string)

(defcustom org-stat-row-date-format "%d %b"
  "Short date format for calendar and timeline rows."
  :type 'string)

(defcustom org-stat-show-hints nil
  "Whether new dashboards show the keyboard hints; toggle them with ?."
  :type '(choice (const :tag "Show" t) (const :tag "Hide" nil)))

(defcustom org-stat-header-slots
  '(:left org-stat-header-period :middle org-stat-header-filter :right org-stat-header-total)
  "Functions that fill the header line, aligned left, centered and right.
Each receives the `org-stat-report' and returns a string, or nil to
leave its slot empty.  `org-stat-badge' formats boxed labels."
  :type '(list (const :left) (choice (const :tag "Empty" nil) function)
               (const :middle) (choice (const :tag "Empty" nil) function)
               (const :right) (choice (const :tag "Empty" nil) function)))

(defcustom org-stat-badges t
  "Draw header badges and widget headings as filled boxes, or bold text when nil."
  :type 'boolean)

(defcustom org-stat-task-label-width 24
  "Maximum width of task titles beside the task timeline."
  :type 'natnum)

(defcustom org-stat-daily-note-function nil
  "Function that returns the note file of a day, or nil.
It receives the time of local midnight starting the day.  Enables the
note widget and `org-stat-daily-note'."
  :type '(choice (const :tag "None" nil) function))

(defcustom org-stat-daily-note-create-function nil
  "Function that creates and visits the note of a day that has none.
It receives the time of local midnight starting the day.  Without it,
`org-stat-daily-note' only opens notes that already exist."
  :type '(choice (const :tag "None" nil) function))

(defcustom org-stat-save-habits t
  "Save the Org file after changing a habit from the dashboard."
  :type 'boolean)

(defcustom org-stat-note-lines 12
  "Maximum lines of the daily note shown for a single day."
  :type 'natnum)

(defface org-stat-selected '((t :inherit org-stat-badge))
  "Selected tab.")
(defface org-stat-tab '((t :inherit default))
  "Unselected tabs.")
(defface org-stat-label '((t :inherit org-stat-muted))
  "Weekdays and time axis labels.")
(defface org-stat-heading '((t :inherit font-lock-function-name-face :weight bold))
  "Section headings and date range.")
(defface org-stat-duration '((t :inherit default))
  "Time totals.")
(defface org-stat-muted '((t :inherit shadow))
  "Secondary labels, hints and timeline gaps.")
(defface org-stat-active '((t :inherit font-lock-string-face))
  "Active timeline segments.")
(defface org-stat-hot '((t :inherit org-stat-active))
  "High end of the heatmap.")
(defface org-stat-empty '((t :inherit org-stat-muted))
  "Empty days and the low end of the heatmap.")
(defface org-stat-task '((t :inherit default))
  "Task titles.")
(defface org-stat-tag '((t :inherit font-lock-keyword-face))
  "Clickable Org tags.")
(defface org-stat-month '((t :inherit org-stat-heading))
  "Month titles of the month calendars.")
(defface org-stat-weekdays '((t :inherit org-stat-label :underline t))
  "Weekday row of the month calendars.")
(defface org-stat-today '((t :inherit org-stat-selected))
  "Today in the month calendars.")
(defface org-stat-hover '((t :inherit highlight))
  "Days and months under the mouse.")
(defface org-stat-badge '((t :inherit org-stat-heading :inverse-video t))
  "Header badges in their default state.")
(defface org-stat-badge-active '((t :inherit org-stat-active :weight bold :inverse-video t))
  "Header badges while an Org clock runs.")
(defface org-stat-badge-muted '((t :inherit org-stat-muted :inverse-video t))
  "Header badges for secondary information.")
(defface org-stat-badge-header '((t :inherit default :weight bold :inverse-video t))
  "Badges of the dashboard header, set apart from widget headings.")
(defface org-stat-key '((t :inherit org-stat-heading))
  "Keys in the keyboard hints.")

(defconst org-stat--untagged "[untagged]"
  "Category of tasks without tags.")
(defconst org-stat--hints
  '((org-stat-show-day   . "day")      (org-stat-show-week  . "week")
    (org-stat-show-month . "month")    (org-stat-show-year  . "year")
    (org-stat-show-range . "range")    (org-stat-previous   . "prev")
    (org-stat-next       . "next")     (org-stat-filter-tag . "filter")
    (org-stat-goto-clock . "clock")    (org-stat-pomodoro   . "pomodoro")
    (org-stat-daily-note . "note")     (org-stat-refresh    . "refresh")
    (org-stat-back       . "back")     (org-stat-toggle-hints . "hide")
    (org-stat-quit       . "quit"))
  "Commands shown as keyboard hints under the tabs, with their labels.")
(defvar-local org-stat--live nil
  "Dynamic widgets on screen in buffer order, as (NAME START . END).")
(defvar-local org-stat--hints-shown t
  "Whether this dashboard shows its keyboard hints.")
(defvar-local org-stat--timer nil
  "Timer that redraws dynamic widgets.")
(defvar-local org-stat--layout nil
  "Last `org-stat-content-width' and `org-stat-margin', for redraws.")
(defvar-local org-stat--windows nil
  "Window configuration to restore on quit.")
(defvar-local org-stat--filter nil
  "Tag that limits the report, or nil.")
(defvar-local org-stat--all-tasks nil
  "Tasks of the current view before the tag filter.")
(defvar-local org-stat--window-width nil
  "Window width of the last render.")
(defvar org-stat-margin ""
  "Indentation that centers widgets in the window.")
(defvar org-stat-content-width nil
  "Columns available to widgets after `org-stat-margin'.")

(defvar org-stat--widgets nil
  "Registered widgets, as an alist of names and property lists.")

(defun org-stat-define-widget (name &rest properties)
  "Register widget NAME for use in `org-stat-tabs'.
PROPERTIES are :title and :icon for its heading, :help, a tooltip string
or function returning one, :render, a function that receives an
`org-stat-report' and inserts the widget at point, and :dynamic,
non-nil to redraw it every second while the dashboard is visible.
Render functions indent lines by `org-stat-margin', stay within
`org-stat-content-width' columns and may insert nothing to hide the widget."
  (declare (indent 1))
  (setf (alist-get name org-stat--widgets) properties)
  name)

(cl-defstruct org-stat-day date spans minutes)
(cl-defstruct org-stat-task marker minutes title file tags spans)
(cl-defstruct org-stat-report days tasks total tags)

(defvar-local org-stat--tab nil
  "Position of the selected tab in `org-stat-tabs', from 1.")
(defvar-local org-stat--report nil
  "Report shown in the dashboard.")
(defvar-local org-stat--view nil
  "Shown period as (UNIT START END) with absolute days, END exclusive.")
(defvar-local org-stat--back nil
  "Tab and view to return to from a day, or nil.")

(defun org-stat--today ()
  "Return today as an absolute day number."
  (calendar-absolute-from-gregorian (calendar-current-date)))

(defun org-stat--monday (day)
  "Return the Monday on or before absolute DAY."
  (- day (mod (1- day) 7)))

(defun org-stat--period (unit day)
  "Return (UNIT START END) containing DAY, with END exclusive."
  (pcase-let ((`(,month ,_ ,year) (calendar-gregorian-from-absolute day)))
    (pcase unit
      ('day (list unit day (1+ day)))
      ('week (let ((start (org-stat--monday day))) (list unit start (+ start 7))))
      ('month (let ((start (calendar-absolute-from-gregorian (list month 1 year))))
                (list unit start (+ start (calendar-last-day-of-month month year)))))
      ('year (list unit (calendar-absolute-from-gregorian (list 1 1 year))
                   (calendar-absolute-from-gregorian (list 1 1 (1+ year)))))
      ((pred integerp)
       (unless (> unit 0) (user-error "Period must be positive"))
       (org-stat--range (1+ (- day unit)) day)))))

(defun org-stat--range (start last)
  "Return a range view from START through LAST, both absolute days."
  (when (> start last) (user-error "End date precedes start date"))
  (list 'range start (1+ last)))

(defun org-stat--shift (view direction)
  "Move VIEW one period forward, or back when DIRECTION is negative."
  (pcase-let ((`(,unit ,start ,end) view))
    (if (eq unit 'range)
        (let ((delta (* direction (- end start))))
          (list unit (+ start delta) (+ end delta)))
      (org-stat--period unit (if (< direction 0) (1- start) end)))))

(defun org-stat--minutes (time)
  "Convert TIME to whole minutes since the epoch."
  (floor (time-convert time 'integer) 60))

(defun org-stat--midnight (day)
  "Return local midnight starting absolute DAY, in epoch minutes."
  (pcase-let ((`(,month ,date ,year) (calendar-gregorian-from-absolute day)))
    (org-stat--minutes (encode-time 0 0 0 date month year))))

(defun org-stat--date (day &optional format)
  "Format absolute DAY with FORMAT or `org-stat-date-format'."
  (format-time-string (or format org-stat-date-format) (* 60 (org-stat--midnight day))))

(defun org-stat--duration (minutes)
  "Format MINUTES as H:MM."
  (format "%d:%02d" (/ minutes 60) (% minutes 60)))

(defun org-stat--clock (start end now)
  "Clip the CLOCK at point to [START, END), in epoch minutes.
A running clock ends at NOW."
  (let* ((element (org-element-at-point))
         (stamp (and (eq (org-element-type element) 'clock)
                     (org-element-property :value element))))
    (when (and stamp (org-element-property :hour-start stamp))
      (let ((a (max start (org-stat--minutes (org-timestamp-to-time stamp))))
            (b (cond
                ((eq (org-element-property :type stamp) 'inactive-range)
                 (org-stat--minutes (org-timestamp-to-time stamp t)))
                ((and (eq (marker-buffer org-clock-marker) (current-buffer))
                      (<= (line-beginning-position) org-clock-marker (line-end-position)))
                 now))))
        (when (and b (< a (min b end))) (cons a (min b end)))))))

(defun org-stat--heading-marker ()
  "Return a marker at the heading owning point, or the file start."
  (save-excursion
    (if (org-before-first-heading-p) (goto-char (point-min))
      (org-back-to-heading t))
    (point-marker)))

(defun org-stat--scan (tasks start end now)
  "Add clocks of this buffer within START and END to TASKS.
Open clocks of the running task end at NOW."
  (org-with-wide-buffer
   (goto-char (point-min))
   (while (re-search-forward org-clock-line-re nil t)
     (when-let* ((span (org-stat--clock start end now)))
       (push span (gethash (org-stat--heading-marker) tasks))))))

(defun org-stat--files ()
  "Return the agenda files inside `org-stat-directory'."
  (seq-filter (lambda (file) (or (not org-stat-directory) (file-in-directory-p file org-stat-directory)))
              (org-agenda-files t)))

(defun org-stat--collect (start end)
  "Group clocks between epoch minutes START and END by their heading marker."
  (let ((tasks (make-hash-table :test #'equal))
        (now (org-stat--minutes (current-time))))
    (dolist (file (org-stat--files))
      (with-current-buffer (org-get-agenda-file-buffer file)
        (org-stat--scan tasks start end now)))
    tasks))

(defun org-stat--merge (spans)
  "Return the union of SPANS in chronological order."
  (let (merged)
    (dolist (span (sort spans #'car-less-than-car))
      (if (and merged (<= (car span) (cdar merged)))
          (setcdr (car merged) (max (cdr span) (cdar merged)))
        (push (cons (car span) (cdr span)) merged)))
    (nreverse merged)))

(defun org-stat--total (spans)
  "Sum the minutes of SPANS."
  (cl-loop for (a . b) in spans sum (- b a)))

(defun org-stat--daily (start end spans)
  "Split sorted, merged SPANS into days from absolute START to END."
  (let ((days (make-vector (- end start) nil))
        (from (org-stat--midnight start)))
    (dotimes (i (length days))
      (let* ((date (+ start i)) (to (org-stat--midnight (1+ date))) slices)
        (while (and spans (<= (cdar spans) to))
          (push (cons (max from (caar spans)) (cdar spans)) slices)
          (pop spans))
        (when (and spans (< (caar spans) to))
          (push (cons (max from (caar spans)) to) slices))
        (aset days i (make-org-stat-day :date date :minutes (org-stat--total slices)
                                        :spans (nreverse slices)))
        (setq from to)))
    days))

(defun org-stat--task (marker spans)
  "Build a task from the heading at MARKER with merged SPANS."
  (org-with-point-at marker
    (let ((heading (org-at-heading-p)))
      (make-org-stat-task
       :marker marker :minutes (org-stat--total spans) :spans spans
       :title (if heading (substring-no-properties (org-get-heading t t t t)) "(file)")
       :tags (mapcar #'substring-no-properties
                     (if heading (org-get-tags nil org-stat-local-tags-only)
                       (unless org-stat-local-tags-only org-file-tags)))
       :file (file-name-nondirectory buffer-file-name)))))

(defun org-stat--read-tasks (start end)
  "Return clocked tasks between absolute days START and END, longest first."
  (let (tasks)
    (maphash (lambda (marker clocks)
               (push (org-stat--task marker (org-stat--merge clocks)) tasks))
             (org-stat--collect (org-stat--midnight start) (org-stat--midnight end)))
    (cl-sort tasks #'> :key #'org-stat-task-minutes)))

(defun org-stat--categories (task)
  "Return the tags of TASK, or the untagged placeholder."
  (or (org-stat-task-tags task) (list org-stat--untagged)))

(defun org-stat--task-union (tasks)
  "Return the merged clock spans of all TASKS."
  (org-stat--merge (mapcan (lambda (task) (copy-sequence (org-stat-task-spans task))) tasks)))

(defun org-stat--tag-totals (tasks)
  "Total the time of TASKS per tag, counting shared clocks once."
  (let ((groups (make-hash-table :test #'equal)) totals)
    (dolist (task tasks)
      (dolist (tag (org-stat--categories task))
        (push task (gethash tag groups))))
    (maphash (lambda (tag group)
               (push (cons tag (org-stat--total (org-stat--task-union group))) totals))
             groups)
    (cl-sort totals #'> :key #'cdr)))

(defun org-stat--summarize ()
  "Build the report of the current view, applying the tag filter."
  (let* ((rows (if org-stat--filter
                   (seq-filter (lambda (task) (member org-stat--filter (org-stat--categories task)))
                               org-stat--all-tasks)
                 org-stat--all-tasks))
         (spans (org-stat--task-union rows)))
    (make-org-stat-report :total (org-stat--total spans) :tasks rows
                          :tags (org-stat--tag-totals rows)
                          :days (org-stat--daily (nth 1 org-stat--view) (nth 2 org-stat--view) spans))))

(defun org-stat--styled (text face)
  "Return TEXT with FACE."
  (propertize text 'face face))

(defun org-stat--muted (text)
  "Return TEXT in the muted face."
  (org-stat--styled text 'org-stat-muted))

(defun org-stat--center (text width)
  "Pad TEXT on both sides to WIDTH columns."
  (let* ((padding (max 0 (- width (string-width text))))
         (left (/ padding 2)))
    (concat (make-string left ?\s) text (make-string (- padding left) ?\s))))

(defun org-stat--row-date (date)
  "Format absolute DATE for row labels."
  (org-stat--date date org-stat-row-date-format))

(defun org-stat--label-width (days)
  "Return the widest row label among DAYS."
  (cl-loop for day across days maximize (string-width (org-stat--row-date (org-stat-day-date day)))))

(defun org-stat--right-edge ()
  "Return the last column available to widgets."
  (+ (length org-stat-margin) org-stat-content-width))

(defun org-stat--wrap-before (text &optional left)
  "Make room for TEXT on this line, or wrap to column LEFT."
  (let ((indent (or left (length org-stat-margin))))
    (when (> (current-column) indent)
      (insert (if (<= (+ (current-column) 2 (string-width text)) (org-stat--right-edge))
                  "  " "\n")))
    (org-stat--indent-to indent)))

(defun org-stat--indent-to (column &optional minimum)
  "Insert spaces up to COLUMN, at least MINIMUM, like `indent-to'.
The spaces carry no properties, so they never extend a badge or button."
  (insert (make-string (max (or minimum 0) (- column (current-column))) ?\s)))

(defun org-stat--insert-beside (separator text)
  "Insert TEXT after SEPARATOR, or on a new line when both do not fit."
  (insert (if (<= (+ (current-column) (string-width separator) (string-width text))
                  (org-stat--right-edge))
              separator
            (concat "\n" org-stat-margin))
          text))

(defun org-stat--label (widget)
  "Return the icon and title of WIDGET, or nil when it has no icon."
  (let ((properties (alist-get widget org-stat--widgets)))
    (when (plist-get properties :icon)
      (concat (plist-get properties :icon) " " (plist-get properties :title)))))

(defun org-stat--badge-width ()
  "Return the width shared by the left badges of the selected tab."
  (apply #'max (string-width "RANGE")
         (mapcar (lambda (widget) (string-width (or (org-stat--label widget) "")))
                 (org-stat--tab-widgets))))

(defun org-stat--left-badge (text &optional state)
  "Return TEXT as a badge in STATE as wide as the other left badges."
  (org-stat-badge (string-pad text (org-stat--badge-width)) state))

(defun org-stat-insert-heading (widget &optional detail count)
  "Insert the badge of WIDGET with COUNT beside it and DETAIL at the right edge."
  (let* ((help (plist-get (alist-get widget org-stat--widgets) :help))
         (badge (org-stat--left-badge (org-stat--label widget))))
    (when help
      (put-text-property 0 (length badge) 'help-echo (if (functionp help) (funcall help) help) badge))
    (insert "\n")
    ;; The count sits against the badge, as a quieter badge of its own.
    (org-stat--insert-line (concat badge (when count (concat (unless org-stat-badges " ")
                                                             (org-stat-badge (format "%s" count) 'muted))))
                           nil detail)
    (insert "\n")))

(defun org-stat--insert-line (left &optional middle right)
  "Insert LEFT, MIDDLE centered and RIGHT flush right on one line.
Parts that do not fit wrap to the next line.  Headings and the dashboard
header share this layout."
  (insert org-stat-margin (or left ""))
  (when middle
    (let ((column (+ (length org-stat-margin) (/ (- org-stat-content-width (string-width middle)) 2))))
      (if (< (+ (current-column) 2) column) (org-stat--indent-to column) (insert "\n" org-stat-margin))
      (insert middle)))
  (when right (org-stat--insert-right right))
  (insert "\n"))

(defun org-stat--tab-widgets (&optional tab)
  "Return the widget names of TAB, defaulting to the selected tab."
  (plist-get (nth (1- (or tab org-stat--tab)) org-stat-tabs) :widgets))

(defun org-stat--day-button (button)
  "Open the day of BUTTON, moving to a tab with a timeline if this one lacks it."
  (let ((timeline (cl-position-if (lambda (tab) (memq 'timeline (plist-get tab :widgets)))
                                  org-stat-tabs)))
    (org-stat--show (org-stat--period 'day (button-get button 'day))
                    (if (or (not timeline) (memq 'timeline (org-stat--tab-widgets)))
                        org-stat--tab
                      (1+ timeline)))))

(defun org-stat--day-text (day text face)
  "Return TEXT in FACE as a button that opens DAY."
  (let ((date (org-stat-day-date day)))
    ;; A fresh mouse-face per cell: Emacs highlights a run of `eq' values as one region.
    (make-text-button (copy-sequence text) nil 'face face 'day date 'action #'org-stat--day-button
                      'mouse-face (list 'org-stat-hover) 'help-echo (concat (org-stat--date date) "  "
                                                                            (org-stat--duration (org-stat-day-minutes day))))))

(defun org-stat--day-link (day text face)
  "Insert TEXT in FACE as a button that opens DAY."
  (insert (org-stat--day-text day text face)))

(defun org-stat--palette ()
  "Interpolate theme colors, retaining distinct glyphs on monochrome displays."
  (let* ((low (face-foreground 'org-stat-empty nil t))
         (high (face-foreground 'org-stat-hot nil t))
         (start (and low (color-name-to-rgb low)))
         (end (and high (color-name-to-rgb high)))
         (steps (max 0 (- (length org-stat-heatmap-scale) 2)))
         (colors (when (and start end) (color-gradient start end steps))))
    (append '(org-stat-empty)
            (if colors
                (mapcar (lambda (rgb) (list :foreground (apply #'color-rgb-to-hex (append rgb '(2))))) colors)
              (make-list steps 'org-stat-hot))
            '(org-stat-hot))))

(defun org-stat--heat-scale ()
  "Return heatmap thresholds paired with their styled glyphs."
  (unless (and (cdr org-stat-heatmap-scale)
               (cl-every (lambda (level) (= (string-width (cadr level)) 1)) org-stat-heatmap-scale)
               (equal (caar org-stat-heatmap-scale) 0)
               (apply #'< (mapcar #'car org-stat-heatmap-scale)))
    (user-error "Use single-column glyphs and at least two thresholds increasing from zero"))
  (cl-mapcar (lambda (level face) (cons (car level) (org-stat--styled (cadr level) face)))
             org-stat-heatmap-scale (org-stat--palette)))

(defun org-stat--heat-background (face)
  "Return a face that uses the color of FACE as background."
  (let* ((color (if (symbolp face) (face-foreground face nil t) (plist-get face :foreground)))
         (rgb (and color (color-name-to-rgb color))))
    (if rgb (list :background color :foreground (if (color-dark-p rgb) "white" "black"))
      (list :inherit face :inverse-video t))))

(defun org-stat--heat-glyph (scale minutes)
  "Return the styled glyph of SCALE for MINUTES."
  (cdr (cl-find-if (lambda (level) (<= (car level) minutes)) scale :from-end t)))

(defun org-stat--cell (days index scale width)
  "Insert day INDEX of DAYS as a cell of WIDTH columns colored by SCALE."
  (if (or (< index 0) (>= index (length days))) (insert (make-string width ?\s))
    (let* ((day (aref days index))
           (minutes (org-stat-day-minutes day))
           (glyph (org-stat--heat-glyph scale minutes))
           (face (get-text-property 0 'face glyph)))
      (if (or (zerop minutes) (< width 7))
          (org-stat--day-link day (org-stat--center glyph width) face)
        (let ((inner (- width 2)))
          (insert " ")
          (org-stat--day-link day (org-stat--center (org-stat--duration minutes) inner)
                              (org-stat--heat-background face))
          (insert " "))))))

(defun org-stat--weekday (index)
  "Return the abbreviated weekday name for INDEX, Monday first."
  (aref calendar-day-abbrev-array (mod (1+ index) 7)))

(defun org-stat--calendar (days offset scale)
  "Insert DAYS as week rows, OFFSET days after Monday, colored by SCALE."
  (let* ((label-width (max (string-width "Week of") (org-stat--label-width days)))
         (available (- org-stat-content-width label-width 1))
         (width (max 3 (min (or org-stat-heatmap-columns available) (/ available 7)))))
    (insert org-stat-margin (org-stat--muted (string-pad "Week of" label-width)) " ")
    (dotimes (i 7)
      (insert (org-stat--styled (org-stat--center (org-stat--weekday i) width) 'org-stat-label)))
    (cl-loop for index from (- offset) below (length days) by 7
             for date = (+ (org-stat-day-date (aref days 0)) index)
             for label = (string-pad (org-stat--row-date date) label-width)
             do (insert "\n" org-stat-margin label " ")
             (dotimes (i 7) (org-stat--cell days (+ index i) scale width)))
    (insert "\n")))

(defun org-stat--week-layout (week end count left)
  "Place COUNT weeks from WEEK until END at column LEFT.
Spare columns are shared between months."
  (let* ((labels (cl-loop for i below count
                          for day = (min (1- end) (+ week (* i 7) 6))
                          for month = (org-stat--date day "%b")
                          with previous = nil
                          collect (unless (equal previous month) (setq previous month))))
         (breaks (cl-count-if #'identity (cdr labels)))
         (extra (if (eq (car org-stat--view) 'year) (- (org-stat--right-edge) left count) 0))
         (group 0))
    (cl-loop for label in labels for i from 0
             when (and label (> i 0)) do (cl-incf group)
             collect (cons (+ left i (round (* group extra) (max 1 breaks))) label))))

(defun org-stat--months (layout)
  "Insert month labels at the columns of LAYOUT."
  (pcase-dolist (`(,column . ,label) layout)
    (when (and label (<= (current-column) column)
               (<= (+ column (string-width label)) (org-stat--right-edge)))
      (org-stat--indent-to column)
      (insert (org-stat--styled label 'org-stat-label))))
  (insert "\n"))

(defun org-stat--contributions (days offset scale)
  "Insert DAYS as a compact weekday grid, OFFSET days after Monday.
Cells are colored by SCALE."
  (let* ((start (org-stat-day-date (aref days 0)))
         (end (+ start (length days)))
         (left (+ (length org-stat-margin) 2 (seq-max (mapcar #'string-width calendar-day-abbrev-array))))
         (width (max 1 (min org-stat-weeks-per-row (- (org-stat--right-edge) left)))))
    (cl-loop for first from (- offset) below (length days) by (* 7 width)
             for count = (min width (ceiling (- (length days) first) 7))
             for layout = (org-stat--week-layout (+ start first) end count left)
             do (org-stat--months layout)
             (dotimes (i 7)
               (insert org-stat-margin (org-stat--styled (org-stat--weekday i) 'org-stat-label))
               (cl-loop for (column) in layout for index from (+ first i) by 7
                        do (org-stat--indent-to column) (org-stat--cell days index scale 1))
               (insert "\n")))))

(defun org-stat--heatmap (report)
  "Insert the heatmap of REPORT, unless it covers one day beside other widgets."
  (let ((days (org-stat-report-days report)))
    (when (or (> (length days) 1) (null (cdr (org-stat--tab-widgets))))
      (let* ((scale (org-stat--heat-scale))
             (start (org-stat-day-date (aref days 0)))
             (offset (- start (org-stat--monday start))))
        ;; The scale is a reading aid, so it follows the key hints.
        (org-stat-insert-heading 'heatmap (when org-stat--hints-shown
                                            (concat (org-stat--muted "less  ") (mapconcat #'cdr scale " ")
                                                    (org-stat--muted "  more"))))
        (cond ((<= (length days) org-stat-compact-after) (org-stat--calendar days offset scale))
              ((eq org-stat-heatmap-style 'months) (org-stat--months-grid days scale))
              (t (org-stat--contributions days offset scale)))))))

(defconst org-stat--month-width 21
  "Columns of one month calendar: seven days of three columns.")

(defconst org-stat--month-gap 3
  "Columns between month calendars.")

(defun org-stat--month-day (days date scale)
  "Return the cell of absolute DATE, colored by SCALE when DAYS include it."
  (let* ((index (- date (org-stat-day-date (aref days 0))))
         (day (and (< -1 index (length days)) (aref days index)))
         (text (format "%2d " (calendar-extract-day (calendar-gregorian-from-absolute date))))
         (weekend (> (mod (1- date) 7) 4)))
    (cond ((not day) (org-stat--styled text 'org-stat-empty))
          ((= date (org-stat--today)) (org-stat--day-text day text 'org-stat-today))
          ((> (org-stat-day-minutes day) 0)
           (let ((glyph (org-stat--heat-glyph scale (org-stat-day-minutes day))))
             (org-stat--day-text day text (org-stat--heat-background (get-text-property 0 'face glyph)))))
          (t (org-stat--day-text day text (if weekend 'org-stat-muted 'default))))))

(defun org-stat--month-button (button)
  "Open the month of BUTTON."
  (org-stat--show (org-stat--period 'month (button-get button 'month))))

(defun org-stat--month-title (first title)
  "Return TITLE as a button that opens the month starting on absolute day FIRST."
  (make-text-button (org-stat--center title org-stat--month-width) nil
                    'face 'org-stat-month 'mouse-face 'org-stat-hover 'month first
                    'action #'org-stat--month-button 'help-echo (concat "Open " title)))

(defun org-stat--month-lines (month year days scale)
  "Return the title, weekdays and six week lines of MONTH of YEAR.
Days are colored by SCALE when DAYS include them."
  (let* ((first (calendar-absolute-from-gregorian (list month 1 year)))
         (last (+ first (calendar-last-day-of-month month year) -1))
         (start (org-stat--monday first))
         (title (format "%s %d" (aref calendar-month-name-array (1- month)) year)))
    (append
     (list (org-stat--month-title first title)
           (org-stat--styled (mapconcat (lambda (i) (format "%2s " (truncate-string-to-width
                                                                    (org-stat--weekday i) 2)))
                                        (number-sequence 0 6) "")
                             'org-stat-weekdays))
     (cl-loop for week from start by 7 repeat 6
              collect (mapconcat (lambda (date)
                                   (if (<= first date last) (org-stat--month-day days date scale) "   "))
                                 (number-sequence week (+ week 6)) "")))))

(defun org-stat--months-grid (days scale)
  "Insert a calendar per month of DAYS, colored by SCALE, in centered rows."
  (let* ((step (+ org-stat--month-width org-stat--month-gap))
         (fit (/ (+ org-stat-content-width org-stat--month-gap) step))
         ;; Divisors of twelve keep the rows of a year even.
         (columns (or (seq-find (lambda (n) (<= n fit)) '(6 4 3 2)) 1))
         (indent (make-string (+ (length org-stat-margin)
                                 (max 0 (/ (- org-stat-content-width (- (* columns step) org-stat--month-gap)) 2)))
                              ?\s))
         (first (calendar-gregorian-from-absolute (org-stat-day-date (aref days 0))))
         (last (calendar-gregorian-from-absolute (org-stat-day-date (aref days (1- (length days))))))
         (months (cl-loop for index from (+ (* 12 (calendar-extract-year first)) (calendar-extract-month first) -1)
                          to (+ (* 12 (calendar-extract-year last)) (calendar-extract-month last) -1)
                          collect (org-stat--month-lines (1+ (% index 12)) (/ index 12) days scale))))
    (while months
      (let ((row (seq-take months columns)))
        (setq months (nthcdr columns months))
        (dotimes (line 8)
          (insert indent (mapconcat (lambda (month) (nth line month)) row
                                    (make-string org-stat--month-gap ?\s))
                  "\n"))
        (when months (insert "\n"))))))

(defun org-stat--time (minute midnight)
  "Format epoch MINUTE as HH:MM, showing MIDNIGHT as 24:00."
  (if (= minute midnight) "24:00" (format-time-string "%R" (* 60 minute))))

(defun org-stat--span-label (span midnight)
  "Format SPAN as a time range ending at most at MIDNIGHT."
  (string-join (list (org-stat--time (car span) midnight)
                     (org-stat--time (cdr span) midnight))
               (concat " " (car org-stat-timeline-glyphs) " ")))

(defun org-stat--wall-minute (minute midnight)
  "Return the minute of the day of epoch MINUTE, with MIDNIGHT as 1440."
  (if (= minute midnight) (* 24 60)
    (let ((time (decode-time (* minute 60))))
      (+ (* 60 (decoded-time-hour time)) (decoded-time-minute time)))))

(defun org-stat--line (day width)
  "Draw DAY on a wall-clock axis of WIDTH columns, keeping short clocks visible."
  (let ((end (org-stat--midnight (1+ (org-stat-day-date day))))
        (line (make-vector width (org-stat--muted (cadr org-stat-timeline-glyphs)))))
    (dolist (span (org-stat-day-spans day))
      (let ((left (/ (* width (org-stat--wall-minute (car span) end)) (* 24 60)))
            (right (ceiling (* width (org-stat--wall-minute (cdr span) end)) (* 24 60)))
            (glyph (propertize (car org-stat-timeline-glyphs) 'face 'org-stat-active
                               'help-echo (org-stat--span-label span end))))
        (cl-loop for i from left below (max (1+ left) right) do (aset line i glyph))))
    (mapconcat #'identity line "")))

(defun org-stat--axis (width label-width)
  "Insert hour labels over a timeline of WIDTH columns after LABEL-WIDTH."
  (org-stat--indent-to (+ (length org-stat-margin) label-width 3))
  (dotimes (i 4)
    (let ((size (- (/ (* (1+ i) width) 4) (/ (* i width) 4))))
      (insert (org-stat--styled (string-pad (format "%02d" (* i 6)) size) 'org-stat-label))))
  (insert (org-stat--styled "24" 'org-stat-label) "\n"))

(defun org-stat--timeline-width (label-width)
  "Return the timeline width that fits beside labels of LABEL-WIDTH."
  (let ((available (- org-stat-content-width label-width 11)))
    (max 12 (min (or org-stat-timeline-width available) available))))

(defun org-stat--timeline-bar (day width)
  "Insert DAY as a framed timeline of WIDTH columns followed by its duration."
  (let ((minutes (org-stat-day-minutes day)))
    (insert "  " (org-stat--muted "│") (org-stat--line day width) (org-stat--muted "│"))
    (when (> minutes 0)
      (insert (org-stat--styled (format "%7s" (org-stat--duration minutes)) 'org-stat-duration)))
    (insert "\n")))

(defun org-stat--timeline-row (day width label-width)
  "Insert DAY as a timeline of WIDTH columns after a LABEL-WIDTH date."
  (insert org-stat-margin)
  (org-stat--day-link day (string-pad (org-stat--row-date (org-stat-day-date day)) label-width) 'default)
  (org-stat--timeline-bar day width))

(defun org-stat--sessions (day column)
  "Insert the clocked periods of DAY as muted time ranges from COLUMN."
  (let ((end (org-stat--midnight (1+ (org-stat-day-date day))))
        (gap (concat "  " (cadr org-stat-timeline-glyphs) "  ")))
    (org-stat--indent-to column)
    (dolist (span (org-stat-day-spans day))
      (let ((label (org-stat--span-label span end)))
        (when (> (current-column) column)
          (if (< (+ (current-column) (string-width gap) (string-width label)) (org-stat--right-edge))
              (insert (org-stat--muted gap))
            (insert "\n")
            (org-stat--indent-to column)))
        (insert (org-stat--muted label))))
    (insert "\n")))

(defun org-stat--timeline (report)
  "Insert one timeline row per day of REPORT, hiding long idle periods."
  (let ((days (org-stat-report-days report)))
    (when (or (<= (length days) 7) (> (org-stat-report-total report) 0) org-stat-show-idle-days)
      (org-stat--timeline-rows days))))

(defun org-stat--timeline-rows (days)
  "Insert the timeline heading, axis and a row for each of DAYS."
  (unless (cl-every (lambda (glyph) (= (string-width glyph) 1)) org-stat-timeline-glyphs)
    (user-error "Timeline glyphs must each occupy one column"))
  (let* ((label-width (org-stat--label-width days))
         (width (org-stat--timeline-width label-width)))
    (org-stat-insert-heading 'timeline)
    (org-stat--axis width label-width)
    (cl-loop for day across days
             when (or org-stat-show-idle-days (<= (length days) 7) (org-stat-day-spans day))
             do (org-stat--timeline-row day width label-width))
    (when (and (= (length days) 1) (org-stat-day-spans (aref days 0)))
      (org-stat--sessions (aref days 0) (+ (length org-stat-margin) label-width 3)))))

(defun org-stat--task-timeline (report)
  "Insert a timeline row per task of REPORT when it covers a single day."
  (let ((days (org-stat-report-days report))
        (tasks (org-stat-report-tasks report)))
    (when (and tasks (= (length days) 1))
      (let* ((date (org-stat-day-date (aref days 0)))
             (titles (mapcar #'org-stat--title tasks))
             (label-width (min org-stat-task-label-width
                               (apply #'max (mapcar #'string-width titles))
                               (max 6 (- org-stat-content-width 23))))
             (width (org-stat--timeline-width label-width)))
        (org-stat-insert-heading 'task-timeline)
        (org-stat--axis width label-width)
        (cl-loop for task in tasks for title in titles
                 do (insert org-stat-margin)
                 (org-stat--task-button task (truncate-string-to-width title label-width nil ?\s "…"))
                 (org-stat--timeline-bar (make-org-stat-day :date date :spans (org-stat-task-spans task)
                                                            :minutes (org-stat-task-minutes task))
                                         width))))))

(defun org-stat--note-file (day)
  "Return the note file of absolute DAY from `org-stat-daily-note-function'."
  (when org-stat-daily-note-function
    (funcall org-stat-daily-note-function (* 60 (org-stat--midnight day)))))

(defun org-stat--visible-line ()
  "Return the current line without text that Org hides, such as link targets."
  (let ((pos (pos-bol)) (end (pos-eol)) parts)
    (while (< pos end)
      (let ((next (next-single-char-property-change pos 'invisible nil end)))
        (unless (invisible-p pos) (push (buffer-substring pos next) parts))
        (setq pos next)))
    (string-trim-right (apply #'concat (nreverse parts)))))

(defun org-stat--note-lines (file)
  "Return the first `org-stat-note-lines' lines of FILE with content.
Lines keep the faces Org gives them, without the user's mode hooks."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((org-startup-folded nil)) (delay-mode-hooks (org-mode)))
    (font-lock-ensure)
    (let (lines)
      (while (and (not (eobp)) (< (length lines) org-stat-note-lines))
        (let ((line (org-stat--visible-line)))
          ;; Skip metadata and empty list items; heading faces make the stars redundant.
          (unless (or (string-match-p "\\`[ \t]*\\([-+]\\|[0-9]+[.)]\\)?[ \t]*\\'" line)
                      (string-match-p "\\`\\(#\\+\\|:[[:alnum:]_-]+:\\)" line))
            (push (replace-regexp-in-string "\\`\\*+ +" "" line) lines)))
        (forward-line))
      (nreverse lines))))

(defun org-stat--note (report)
  "Insert the beginning of the daily note when REPORT covers a single day."
  (let* ((days (org-stat-report-days report))
         (file (and (= (length days) 1) (org-stat--note-file (org-stat-day-date (aref days 0)))))
         (lines (and file (file-readable-p file) (org-stat--note-lines file))))
    (when lines
      (org-stat-insert-heading 'note (org-stat--muted (file-name-nondirectory file)))
      (dolist (line lines)
        (insert org-stat-margin (truncate-string-to-width line org-stat-content-width nil nil "…") "\n")))))

(defun org-stat--visit (button)
  "Visit the task of BUTTON."
  (let ((marker (button-get button 'task)))
    (unless (marker-buffer marker) (user-error "Source closed; refresh with g"))
    (org-goto-marker-or-bmk marker)
    (org-fold-show-context 'agenda)))

(defun org-stat-filter-tag (tag)
  "Filter the entire dashboard by TAG, or clear the filter with nil."
  (interactive
   (let* ((tags (delete-dups (mapcan (lambda (task) (copy-sequence (org-stat--categories task)))
                                     org-stat--all-tasks)))
          (choice (completing-read "Tag (empty clears): " tags nil t)))
     (list (unless (string-empty-p choice) choice))))
  (setq org-stat--filter tag
        org-stat--report (org-stat--summarize))
  (org-stat--render))

(defun org-stat-clear-tag ()
  "Remove the active tag filter without rescanning the agenda."
  (interactive)
  (when org-stat--filter (org-stat-filter-tag nil)))

(defun org-stat--tag-button (button)
  "Toggle the tag filter of BUTTON."
  (let ((tag (button-get button 'org-stat-tag)))
    (org-stat-filter-tag (unless (equal tag org-stat--filter) tag))))

(defun org-stat--tag-text (tag)
  "Return TAG as a button that toggles the tag filter."
  (let ((active (equal tag org-stat--filter)))
    (make-text-button (concat "#" tag) nil 'org-stat-tag tag 'action #'org-stat--tag-button
                      'face (if active 'org-stat-selected 'org-stat-tag) 'mouse-face 'org-stat-hover
                      'help-echo (if active "Clear tag filter" "Filter dashboard by tag"))))

(defun org-stat--tag-link (tag)
  "Insert TAG as a button that toggles the tag filter."
  (insert (org-stat--tag-text tag)))

(defun org-stat--duration-column (minutes)
  "Insert MINUTES as the leading duration column of a row."
  (insert org-stat-margin
          (org-stat--styled (format "%6s" (org-stat--duration minutes)) 'org-stat-duration)
          "    "))

(defun org-stat--progress (elapsed total width face)
  "Return a bar of WIDTH columns filled by ELAPSED out of TOTAL in FACE."
  (let ((filled (min width (round (* width elapsed) (max 1 total)))))
    (concat (org-stat--styled (make-string filled (string-to-char (car org-stat-timeline-glyphs))) face)
            (org-stat--muted (make-string (- width filled) (string-to-char (cadr org-stat-timeline-glyphs)))))))

(defun org-stat--tag-bar (minutes total)
  "Insert a bar and percentage for MINUTES out of TOTAL."
  (let* ((share (format "%6d%%" (round (* minutes 100) total)))
         (width (max 0 (- (org-stat--right-edge) (current-column) (length share)))))
    (insert (org-stat--progress minutes total width 'org-stat-active)
            (org-stat--styled share 'org-stat-label) "\n")))

(defun org-stat--tags (report)
  "Insert time per tag of REPORT with its share of the total."
  (when (org-stat-report-tasks report)
    (org-stat--tag-rows (org-stat-report-tags report) (org-stat-report-total report))))

(defun org-stat--tag-rows (totals total)
  "Insert the tags heading and a bar for each tag of TOTALS out of TOTAL."
  (org-stat-insert-heading 'tags nil (length totals))
  (let ((longest (cl-loop for (tag . _) in totals maximize (string-width tag))))
    (pcase-dolist (`(,tag . ,minutes) totals)
      (org-stat--duration-column minutes)
      (let ((bar-start (+ (current-column) longest 3)))
        (org-stat--tag-link tag)
        (org-stat--indent-to bar-start)
        (org-stat--tag-bar minutes total)))))

(defun org-stat--title (task)
  "Return the title of TASK on a single line."
  (replace-regexp-in-string "[\t\n]+" " " (org-stat-task-title task)))

(defun org-stat--task-button (task text)
  "Insert TEXT as a button that visits TASK."
  (insert-text-button text 'face 'org-stat-task 'help-echo (org-stat--title task)
                      'task (org-stat-task-marker task) 'action #'org-stat--visit))

(defun org-stat--task-row (task)
  "Insert TASK with its duration, tags and file."
  (org-stat--duration-column (org-stat-task-minutes task))
  (let* ((left (current-column))
         (end (org-stat--right-edge))
         (file (truncate-string-to-width (org-stat-task-file task) (max 2 (- end left 5)) nil nil "…"))
         (right (- end (string-width file) 2))
         (title (org-stat--title task))
         (tags (org-stat-task-tags task))
         (tag-width (cl-loop for tag in tags sum (+ 2 (string-width tag))))
         (inline (<= (+ left (string-width title) tag-width 1) right)))
    (org-stat--task-button task (truncate-string-to-width title (max 2 (- right left)) nil nil "…"))
    (when inline
      (dolist (tag tags) (insert " ") (org-stat--tag-link tag)))
    (org-stat--indent-to (- end (string-width file)) 1)
    (insert (propertize file 'face 'org-stat-muted 'help-echo (org-stat-task-file task)) "\n")
    (when (and tags (not inline))
      (dolist (tag tags)
        (org-stat--wrap-before (concat "#" tag) left)
        (org-stat--tag-link tag))
      (insert "\n"))))

(defun org-stat--tasks (report)
  "Insert the clocked tasks of REPORT, longest first."
  (when-let* ((rows (org-stat-report-tasks report)))
    (let ((overlap (- (cl-loop for row in rows sum (org-stat-task-minutes row))
                      (org-stat-report-total report))))
      (org-stat-insert-heading 'tasks (when (> overlap 0)
                                        (org-stat--muted (format "%s overlap counted once"
                                                                 (org-stat--duration overlap))))
                               (length rows)))
    (dolist (row rows) (org-stat--task-row row))))

(cl-defstruct org-stat-habit marker title repetitions effort days done minutes)

(defconst org-stat--done-re
  "^[ \t]*- \\(?:State \"DONE\"\\|CLOSING NOTE\\)[^[<\n]*\\([[<]\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^]>\n]*[]>]\\)"
  "Org log line of a completed repeating task: its timestamp and date.")

(defconst org-stat--weekdays '("sun" "mon" "tue" "wed" "thu" "fri" "sat")
  "Weekday names of HABIT_DAYS, indexed like `calendar-day-of-week'.")

(defconst org-stat--habit-cell 4
  "Columns of one day in the habits grid.")

(defun org-stat--day-of (minute)
  "Return the absolute day containing epoch MINUTE."
  (let ((time (decode-time (* 60 minute))))
    (calendar-absolute-from-gregorian
     (list (decoded-time-month time) (decoded-time-day time) (decoded-time-year time)))))

(defun org-stat--entry-end ()
  "Return the end of the entry at point, before its first child."
  (save-excursion (outline-next-heading) (point)))

(defun org-stat--habit-repetitions ()
  "Return the completions per day of the habit at point, plain property first."
  (max 1 (string-to-number
          (or (org-entry-get nil "HABIT_REPETITIONS")
              (when-let* ((config (org-entry-get nil "OWH_CONFIG")))
                (and (string-match ":repetitions +\\([0-9]+\\)" config) (match-string 1 config)))
              "1"))))

(defun org-stat--habit-days ()
  "Return the weekdays the habit at point is due, or nil for every day."
  (let ((names (or (org-entry-get nil "HABIT_DAYS")
                   (when-let* ((config (org-entry-get nil "OWH_CONFIG")))
                     (and (string-match ":only-days +(\\([^)]*\\))" config)
                          (replace-regexp-in-string ":" "" (match-string 1 config)))))))
    (delq nil (mapcar (lambda (name) (cl-position (substring (downcase name) 0 (min 3 (length name)))
                                                  org-stat--weekdays :test #'equal))
                      (split-string (or names ""))))))

(defun org-stat--habit-logs (now)
  "Return tables of completions and clocked minutes per day of this entry.
A running clock ends at NOW."
  (let ((done (make-hash-table)) (minutes (make-hash-table))
        (limit (org-stat--entry-end)) states notes)
    (save-excursion
      (while (re-search-forward org-clock-line-re limit t)
        (pcase-let ((`(,a . ,b) (or (org-stat--clock 0 most-positive-fixnum now) '(0 . 0))))
          (while (< a b)
            (let* ((day (org-stat--day-of a))
                   (next (min b (org-stat--midnight (1+ day)))))
              (cl-incf (gethash day minutes 0) (- next a))
              (setq a next))))))
    (save-excursion
      (while (re-search-forward org-stat--done-re limit t)
        (let ((log (cons (match-string 1) (match-string 2))))
          (if (string-search "CLOSING NOTE" (match-string 0)) (push log notes) (push log states)))))
    ;; Every state change counts, even with equal timestamps; a closing note
    ;; counts only when no state change shares its timestamp.
    (dolist (log (append states (cl-remove-if (lambda (note) (assoc (car note) states)) notes)))
      (cl-incf (gethash (org-time-string-to-absolute (cdr log)) done 0)))
    (list done minutes)))

(defun org-stat--habit-at-point (now)
  "Return the Org habit (STYLE habit) of the heading at point, or nil.
A running clock ends at NOW."
  (when (string-equal-ignore-case (or (org-entry-get nil "STYLE") "") "habit")
    (pcase-let ((`(,done ,minutes) (org-stat--habit-logs now))
                (effort (org-entry-get nil "EFFORT")))
      (make-org-stat-habit
       :marker (point-marker) :title (substring-no-properties (org-get-heading t t t t))
       :repetitions (org-stat--habit-repetitions) :days (org-stat--habit-days)
       :effort (and effort (> (org-duration-to-minutes effort) 0) (round (org-duration-to-minutes effort)))
       :done done :minutes minutes))))

(defun org-stat--habits ()
  "Return the Org habits of the agenda files."
  (let ((now (org-stat--minutes (current-time))) habits)
    (dolist (file (org-stat--files))
      (with-current-buffer (org-get-agenda-file-buffer file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (while (let ((case-fold-search t))
                  (re-search-forward "^[ \t]*:STYLE:[ \t]+habit" nil t))
           (unless (org-before-first-heading-p)
             (org-back-to-heading t)
             (when-let* ((habit (org-stat--habit-at-point now)))
               (push habit habits))
             (goto-char (org-stat--entry-end)))))))
    (nreverse habits)))

(defun org-stat--habit-done (habit day)
  "Return the completions of HABIT on absolute DAY."
  (gethash day (org-stat-habit-done habit) 0))

(defun org-stat--habit-minutes (habit day)
  "Return the minutes clocked on HABIT on absolute DAY."
  (gethash day (org-stat-habit-minutes habit) 0))

(defun org-stat--habit-met-p (habit day)
  "Return non-nil if HABIT was completed often enough on absolute DAY."
  (>= (org-stat--habit-done habit day) (org-stat-habit-repetitions habit)))

(defun org-stat--habit-due-p (habit day)
  "Return non-nil if HABIT is due on absolute DAY."
  (or (null (org-stat-habit-days habit))
      (memq (calendar-day-of-week (calendar-gregorian-from-absolute day)) (org-stat-habit-days habit))))

(defun org-stat--habit-progress (habit day)
  "Return the share of HABIT done on DAY, from completions or clocked time."
  (let ((goal (org-stat-habit-repetitions habit)) (effort (org-stat-habit-effort habit)))
    (min 1.0 (max (/ (float (org-stat--habit-done habit day)) goal)
                  (if effort (/ (float (org-stat--habit-minutes habit day)) (* effort goal)) 0)))))

(defun org-stat--habit-stats (habit)
  "Return the days HABIT was completed and its streak, as text.
Days it is not due and an unfinished today do not break the streak."
  (let ((day (org-stat--today)) (streak 0)
        (first (apply #'min (org-stat--today) (hash-table-keys (org-stat-habit-done habit)))))
    (unless (org-stat--habit-met-p habit day) (cl-decf day))
    (while (and (>= day first)
                (or (org-stat--habit-met-p habit day) (not (org-stat--habit-due-p habit day))))
      (when (org-stat--habit-met-p habit day) (cl-incf streak))
      (cl-decf day))
    (format "%d days  %d streak"
            (cl-loop for count being the hash-values of (org-stat-habit-done habit)
                     count (>= count (org-stat-habit-repetitions habit)))
            streak)))

(defun org-stat--habit-summary (habit day)
  "Describe the progress of HABIT on absolute DAY."
  (let ((goal (org-stat-habit-repetitions habit)) (effort (org-stat-habit-effort habit)))
    (concat (format "%d/%d done" (org-stat--habit-done habit day) goal)
            (when effort (format ", %s/%s clocked" (org-stat--duration (org-stat--habit-minutes habit day))
                                 (org-stat--duration (* effort goal))))
            (unless (org-stat--habit-due-p habit day) ", not due"))))

(defun org-stat--habit-cell (habit day palette)
  "Return the cell of HABIT on absolute DAY, colored from PALETTE by progress."
  (let* ((done (org-stat--habit-done habit day))
         (goal (org-stat-habit-repetitions habit))
         (progress (org-stat--habit-progress habit day))
         (top (1- (length palette)))
         (text (cond ((org-stat--habit-met-p habit day) (if (= goal 1) "✓" (number-to-string done)))
                     ((> done 0) (format "%d/%d" done goal))
                     ((> progress 0) (number-to-string (min 999 (org-stat--habit-minutes habit day))))
                     ((org-stat--habit-due-p habit day) "·")
                     (t " "))))
    (make-text-button
     (org-stat--center text org-stat--habit-cell) nil
     'face (if (zerop progress) 'org-stat-empty
             (org-stat--heat-background (nth (min top (max 1 (ceiling (* top progress)))) palette)))
     ;; A fresh mouse-face per cell: Emacs highlights a run of `eq' values as one region.
     'mouse-face (list 'org-stat-hover) 'habit habit 'day day 'action #'org-stat--habit-button
     'help-echo (concat (org-stat--date day) "  " (org-stat--habit-summary habit day)))))

(defun org-stat--habit-range (report)
  "Return the days of habit cells: the period of REPORT, at least a week."
  (let* ((days (org-stat-report-days report))
         (last (org-stat-day-date (aref days (1- (length days))))))
    (number-sequence (- last (max 7 (length days)) -1) last)))

(defun org-stat--habit-goal (habit)
  "Describe what completes HABIT on a day."
  (let ((goal (org-stat-habit-repetitions habit)) (effort (org-stat-habit-effort habit)))
    (concat (format "%d× a day" goal)
            (when effort (format ", %s each" (org-stat--duration effort)))
            (when-let* ((days (org-stat-habit-days habit)))
              (concat ", " (mapconcat (lambda (day) (nth day org-stat--weekdays)) days " "))))))

(defun org-stat--habits-widget (report)
  "Insert a row of day cells per Org habit, ending with the period of REPORT."
  (when-let* ((habits (org-stat--habits)))
    (let* ((stats (mapcar #'org-stat--habit-stats habits))
           (palette (org-stat--palette))
           (stats-width (apply #'max (mapcar #'string-width stats)))
           (fit (max 1 (/ (- org-stat-content-width 12 2 stats-width) org-stat--habit-cell)))
           (days (last (org-stat--habit-range report) fit))
           (label-width (- org-stat-content-width (* org-stat--habit-cell (length days)) 2 stats-width)))
      (org-stat-insert-heading 'habits nil (length habits))
      (dolist (format '("%a" "%d"))
        (insert org-stat-margin (make-string label-width ?\s))
        (dolist (day days)
          (insert (org-stat--styled (org-stat--center (truncate-string-to-width (org-stat--date day format) 2)
                                                      org-stat--habit-cell)
                                    (if (= day (org-stat--today)) 'org-stat-heading 'org-stat-label))))
        (insert "\n"))
      (cl-loop for habit in habits for stat in stats
               do (insert org-stat-margin)
               (insert-text-button (truncate-string-to-width (org-stat-habit-title habit) (1- label-width)
                                                             nil nil "…")
                                   'face 'org-stat-task 'task (org-stat-habit-marker habit)
                                   'action #'org-stat--visit 'help-echo (org-stat--habit-goal habit))
               (org-stat--indent-to (+ (length org-stat-margin) label-width))
               (dolist (day days) (insert (org-stat--habit-cell habit day palette)))
               (insert "  " (org-stat--muted (string-pad stat stats-width nil t)) "\n")))))

(defun org-stat--log-done (day)
  "Log a completion on absolute DAY in the entry at point, as Org does."
  (let ((time (* 60 (+ (org-stat--midnight day)
                       (if (= day (org-stat--today))
                           (let ((now (decode-time))) (+ (* 60 (decoded-time-hour now)) (decoded-time-minute now)))
                         ;; shortcut: past completions are logged at noon; ask for a time if order matters.
                         (* 12 60))))))
    (save-excursion
      (goto-char (org-log-beginning t))
      (insert (format "- State %-12s from %-12s %s\n" "\"DONE\"" "\"TODO\""
                      (format-time-string (org-time-stamp-format t t) time))))))

(defun org-stat--unlog-done (day)
  "Remove the first completion logged on absolute DAY in the entry at point.
Return non-nil if one was removed."
  (save-excursion
    (let ((limit (org-stat--entry-end)) (date (org-stat--date day "%Y-%m-%d")) found)
      (while (and (not found) (re-search-forward org-stat--done-re limit t))
        (when (equal (match-string 2) date)
          (setq found t)
          (beginning-of-line)
          ;; A note continues on the following lines while each ends with \\.
          (let ((start (point)))
            (while (progn (end-of-line) (prog1 (looking-back "\\\\\\\\" (pos-bol)) (forward-line))))
            (delete-region start (point)))))
      found)))

(defun org-stat-habit-change (habit day delta)
  "Log a completion of HABIT on DAY, or remove one when DELTA is negative.
The completion that reaches today's goal goes through `org-todo', so the
repeater and other habit tools see it.  Save and refresh afterwards."
  (let ((marker (org-stat-habit-marker habit)))
    (unless (marker-buffer marker) (user-error "Source closed; refresh with g"))
    (when (and (< delta 0)
               (not (y-or-n-p (format "Remove a completion of %s on %s? "
                                      (org-stat-habit-title habit) (org-stat--date day)))))
      (user-error "Nothing removed"))
    (with-current-buffer (marker-buffer marker)
      (org-with-wide-buffer
       (goto-char marker)
       (cond ((< delta 0)
              (unless (org-stat--unlog-done day) (user-error "No completion logged on that day")))
             ((and (= day (org-stat--today))
                   (= (1+ (org-stat--habit-done habit day)) (org-stat-habit-repetitions habit)))
              (org-todo 'done))
             (t (org-stat--log-done day))))
      (when (and org-stat-save-habits buffer-file-name) (save-buffer))))
  (org-stat-refresh))

(defun org-stat--habit-button (button)
  "Log a completion for the habit cell of BUTTON; remove one with a prefix."
  (org-stat-habit-change (button-get button 'habit) (button-get button 'day)
                         (if current-prefix-arg -1 1)))

(defun org-stat-habit-decrement ()
  "Remove a completion from the habit cell at point."
  (interactive)
  (let ((button (button-at (point))))
    (unless (and button (button-get button 'habit)) (user-error "Move to a habit cell"))
    (org-stat-habit-change (button-get button 'habit) (button-get button 'day) -1)))

(defvar org-pomodoro-state)
(declare-function org-pomodoro-remaining-seconds "ext:org-pomodoro")

(defconst org-stat--phases
  '((:pomodoro "FOCUS" org-stat-active org-pomodoro-length)
    (:overtime "OVERTIME" warning org-pomodoro-length)
    (:short-break "SHORT BREAK" org-stat-duration org-pomodoro-short-break-length)
    (:long-break "LONG BREAK" org-stat-duration org-pomodoro-long-break-length))
  "Pomodoro states with their label, face and duration variable in minutes.")

(defun org-stat--pomodoro (phase width)
  "Return lines for Pomodoro PHASE with a bar of WIDTH columns."
  (pcase-let* ((`(,state ,label ,face ,duration) phase)
               (target (* 60 (symbol-value duration)))
               (left (ceiling (org-pomodoro-remaining-seconds)))
               (elapsed (max 0 (- target left)))
               (time (if (eq state :overtime)
                         (format-seconds "+%02m:%02s" (max 0 (- left)))
                       (format-seconds "%02m:%02s left" (max 0 left)))))
    (list (org-stat--styled (concat "◉ " label "   " time) face)
          (org-stat--progress elapsed target width face)
          (org-stat--muted (concat (format-seconds "%02m:%02s elapsed" elapsed)
                                   "   ·   " (format-seconds "%02m:%02s target" target))))))

(defvar org-stat-mode-map)

(defun org-stat--key (command)
  "Return the key bound to COMMAND in `org-stat-mode-map', or nil."
  (when-let* ((key (where-is-internal command (list org-stat-mode-map) t)))
    (key-description key)))

(defun org-stat-goto-clock ()
  "Visit the task that is being clocked."
  (interactive)
  (unless (org-clocking-p) (user-error "No active Org clock"))
  (org-clock-goto))

(defun org-stat--clock-lines (width)
  "Return lines for the running Pomodoro or clock, WIDTH columns wide."
  (let* ((phase (and (fboundp 'org-pomodoro-remaining-seconds)
                     (assq (bound-and-true-p org-pomodoro-state) org-stat--phases)))
         (running (org-clocking-p))
         (lines (cond (phase (org-stat--pomodoro phase width))
                      (running
                       (let ((elapsed (max 0 (floor (float-time (time-since org-clock-start-time))))))
                         (list (org-stat--styled (format-seconds "◉ CLOCK   %02h:%02m:%02s elapsed" elapsed)
                                                 'org-stat-tag)))))))
    (when (and running org-clock-heading)
      (push (concat (when-let* ((key (org-stat--key #'org-stat-goto-clock)))
                      (concat "[" (org-stat--styled key 'org-stat-key) "] "))
                    (buttonize (substring-no-properties org-clock-heading)
                               (lambda (_) (org-stat-goto-clock))))
            lines))
    lines))

(defun org-stat--clock-text ()
  "Center the live session independently of the historical report."
  (if-let* ((width (and org-stat-clock-width (min org-stat-clock-width org-stat--window-width)))
            (lines (org-stat--clock-lines width)))
      (concat "\n" (mapconcat
                    (lambda (line)
                      (let* ((text (truncate-string-to-width line width nil nil "…"))
                             (indent (/ (- org-stat--window-width (string-width text)) 2)))
                        (concat (make-string indent ?\s) text "\n")))
                    lines ""))
    ""))

(defun org-stat--live-clock (_report)
  "Insert the running Pomodoro or Org clock, centered in the window."
  (insert (org-stat--clock-text)))

(defun org-stat--stop-timer ()
  "Stop redrawing dynamic widgets."
  (when org-stat--timer
    (cancel-timer org-stat--timer)
    (setq org-stat--timer nil)))

(defun org-stat--insert-widget (name)
  "Insert widget NAME, showing an error line instead if it fails."
  (condition-case-unless-debug err
      (funcall (or (plist-get (alist-get name org-stat--widgets) :render)
                   (user-error "Unknown widget %s" name))
               org-stat--report)
    (error (insert "\n" org-stat-margin
                   (org-stat--styled (format "%s: %s" name (error-message-string err)) 'error)
                   "\n"))))

(defun org-stat--redraw (name start end)
  "Replace widget NAME between START and END, keeping point; return the new end.
Unchanged text stays in place, so the mouse highlight does not flicker."
  (let ((offset (and (<= start (point) end) (- (point) start))))
    (save-excursion
      (goto-char end)
      (org-stat--insert-widget name)
      (let ((size (- (point) end)))
        (if (equal-including-properties (buffer-substring end (point)) (buffer-substring start end))
            (progn (delete-region end (point)) (setq offset nil))
          (delete-region start end)
          (setq end (+ start size)))))
    (when offset (goto-char (min (+ start offset) end)))
    end))

(defun org-stat--tick (buffer)
  "Redraw the dynamic widgets of BUFFER while it is visible."
  (with-current-buffer buffer
    (if (not (get-buffer-window buffer 'visible)) (org-stat--stop-timer)
      (let ((org-stat-content-width (car org-stat--layout))
            (org-stat-margin (cdr org-stat--layout))
            (inhibit-read-only t))
        (let ((shift 0))
          ;; Later widgets move by the change in length of the ones redrawn before them.
          (dolist (live org-stat--live)
            (pcase-let* ((`(,name ,start . ,end) live)
                         (from (+ start shift))
                         (to (org-stat--redraw name from (+ end shift))))
              (setq shift (+ shift (- to from) (- start end)))
              (setcdr live (cons from to)))))))))

(defun org-stat--sync-timer (&optional _window)
  "Run the redraw timer only while dynamic widgets are visible."
  (if (and org-stat--live (get-buffer-window (current-buffer) 'visible))
      (unless org-stat--timer
        (setq org-stat--timer (run-at-time 1 1 #'org-stat--tick (current-buffer))))
    (org-stat--stop-timer)))

(defun org-stat--switch-tab (tab)
  "Select TAB, a position in `org-stat-tabs', and redraw."
  (setq org-stat--tab tab)
  (org-stat--render))

(defun org-stat-select-tab (number)
  "Switch to tab NUMBER without rescanning agenda files."
  (interactive (list (if (and (integerp last-command-event) (<= ?1 last-command-event ?9))
                         (- last-command-event ?0)
                       (read-number "Tab number: "))))
  (unless (and (integerp number) (<= 1 number (length org-stat-tabs)))
    (user-error "Unknown tab: %s" number))
  (org-stat--switch-tab number))

(defun org-stat--tab-button (button)
  "Select the tab of BUTTON."
  (org-stat--switch-tab (button-get button 'tab)))

(defun org-stat--tabs ()
  "Insert the numbered tab bar."
  (insert "\n")
  (cl-loop for tab in org-stat-tabs for i from 1
           for selected = (eql i org-stat--tab)
           ;; Tab numbers are key hints, so they follow `org-stat-toggle-hints'.
           for text = (if org-stat--hints-shown
                          (format " %d %s %s " i (plist-get tab :icon) (plist-get tab :name))
                        (format " %s %s " (plist-get tab :icon) (plist-get tab :name)))
           do (org-stat--wrap-before text)
           ;; `make-text-button' returns a propertized copy of a string.
           (setq text (make-text-button text nil 'tab i 'action #'org-stat--tab-button
                                        'face (if selected 'org-stat-selected 'org-stat-tab)))
           ;; Muted numbers read as keys and let the names stand out.
           (unless (or selected (not org-stat--hints-shown))
             (add-face-text-property 1 2 'org-stat-label nil text))
           (insert text))
  (insert "\n"))

(defun org-stat--hint-visible-p (command)
  "Return non-nil if COMMAND can act in the current dashboard."
  (pcase command
    ('org-stat-back org-stat--back)
    ('org-stat-goto-clock (org-clocking-p))
    ('org-stat-pomodoro (fboundp 'org-pomodoro))
    ('org-stat-daily-note (or org-stat-daily-note-function org-stat-daily-note-create-function))
    (_ t)))

(defun org-stat--hint (key label)
  "Return LABEL with KEY highlighted in place of its letter, or before LABEL."
  (let ((index (and (= (length key) 1) (cl-search (downcase key) (downcase label)))))
    (if index
        (concat (org-stat--muted (substring label 0 index))
                (org-stat--styled key 'org-stat-key)
                (org-stat--muted (substring label (1+ index))))
      (concat (org-stat--styled key 'org-stat-key) " " (org-stat--muted label)))))

(defun org-stat--hint-strings ()
  "Return a hint for each usable command of `org-stat--hints' with a key."
  (cl-loop for (command . label) in org-stat--hints
           for key = (org-stat--key command)
           when (and key (org-stat--hint-visible-p command))
           collect (org-stat--hint key label)))

(defun org-stat-toggle-hints ()
  "Show or hide the keyboard hints."
  (interactive)
  (setq org-stat--hints-shown (not org-stat--hints-shown))
  (org-stat--render))

(defun org-stat--insert-hints ()
  "Insert the keyboard hints, wrapped to the dashboard width."
  (dolist (hint (org-stat--hint-strings))
    (org-stat--wrap-before hint)
    (insert hint))
  (insert "\n"))

(defun org-stat--insert-right (text)
  "Insert TEXT flush with the right edge, on a new line when it does not fit."
  (let ((column (- (org-stat--right-edge) (string-width text))))
    (when (> (+ (current-column) 2) column) (insert "\n"))
    (org-stat--indent-to (max column (length org-stat-margin)))
    (insert text)))

(defun org-stat-badge (text &optional state)
  "Return TEXT as a header badge in STATE.
STATE is nil, `active', `muted', `header' or a face.  Badges are boxes
unless `org-stat-badges' is nil."
  (let ((face (pcase state
                ('nil 'org-stat-badge) ('active 'org-stat-badge-active)
                ('muted 'org-stat-badge-muted) ('header 'org-stat-badge-header) (_ state))))
    (if org-stat-badges
        (org-stat--styled (concat " " text " ") face)
      (org-stat--styled text (list :inherit face :inverse-video nil :weight 'bold)))))

(defun org-stat-header-period (_report)
  "Return the shown period as a badge followed by its dates."
  (pcase-let ((`(,unit ,start ,end) org-stat--view))
    (let* ((label (upcase (symbol-name unit)))
           (dates (concat " " (when (eq unit 'day) (org-stat--date start "%A ")) (org-stat--date start)
                          (when (> (- end start) 1)
                            (concat (org-stat--muted "  →  ") (org-stat--date (1- end))))))
           (aligned (progn (add-face-text-property 0 (length dates) 'bold t dates)
                           (concat (org-stat--left-badge label 'header) dates))))
      ;; Narrow windows drop the alignment rather than overflow.
      (if (<= (string-width aligned) org-stat-content-width) aligned
        (concat (org-stat-badge label 'header) dates)))))

(defun org-stat-header-filter (_report)
  "Return the active tag filter as a badge that clears it, or nil."
  (when org-stat--filter
    (let ((badge (org-stat-badge (format "#%s  ×  %s" org-stat--filter
                                         (or (org-stat--key #'org-stat-clear-tag) "RET"))
                                 'muted)))
      (make-text-button badge nil 'face (get-text-property 0 'face badge)
                        'action (lambda (_) (org-stat-clear-tag))
                        'mouse-face 'org-stat-hover 'help-echo "Clear tag filter"))))

(defun org-stat-header-total (report)
  "Return the total of REPORT as a badge, active while an Org clock runs."
  (concat (org-stat--muted "Total ")
          (org-stat-badge (org-stat--duration (org-stat-report-total report))
                          (if (org-clocking-p) 'active 'header))))

(defun org-stat--slot (name report)
  "Return the text of header slot NAME for REPORT, or nil."
  (when-let* ((fn (plist-get org-stat-header-slots name))) (funcall fn report)))

(defun org-stat--header (report)
  "Insert the header slots for REPORT on one line, wrapping what does not fit."
  (org-stat--insert-line (org-stat--slot :left report) (org-stat--slot :middle report)
                         (org-stat--slot :right report)))

(defun org-stat--resize (window)
  "Redraw for the new width of WINDOW, staying on the same line."
  (when (and org-stat--report (/= org-stat--window-width (window-body-width window)))
    (let ((line (line-number-at-pos)))
      (org-stat--render window)
      (forward-line (1- line)))))

(defun org-stat--insert-tracked (name)
  "Insert widget NAME, remembering its region when it is dynamic."
  (let ((start (point)))
    (org-stat--insert-widget name)
    (when (plist-get (alist-get name org-stat--widgets) :dynamic)
      (setq org-stat--live (append org-stat--live (list (cons name (cons start (point)))))))))

(defun org-stat--render (&optional window)
  "Redraw the dashboard to fit WINDOW."
  (setq org-stat--window-width (window-body-width window))
  (let* ((space (max 0 (- org-stat--window-width (string-width (string-join (org-stat--hint-strings) "  ")))))
         (available (- org-stat--window-width (min space (* 2 org-stat-padding))))
         (org-stat-content-width (min available (or org-stat-width available)))
         (org-stat-margin (make-string (/ (- org-stat--window-width org-stat-content-width) 2) ?\s))
         (inhibit-read-only t))
    (setq org-stat--layout (cons org-stat-content-width org-stat-margin)
          org-stat--live nil)
    (erase-buffer)
    ;; The header names the whole dashboard, so it comes first, above the tabs.
    (insert "\n")
    (org-stat--insert-tracked 'header)
    (org-stat--tabs)
    (when org-stat--hints-shown (org-stat--insert-hints))
    (when (zerop (org-stat-report-total org-stat--report))
      (insert "\n" org-stat-margin (org-stat--muted "No clocks in this period.\n")))
    (mapc #'org-stat--insert-tracked (org-stat--tab-widgets))
    (org-stat--sync-timer)
    (goto-char (point-min))))

(defun org-stat--show (view &optional tab)
  "Scan the agenda for VIEW and display it on TAB, by default the current one."
  (setq org-stat--all-tasks (org-stat--read-tasks (nth 1 view) (nth 2 view)))
  ;; Remember where a drill-down into a shorter period started; moving within it keeps that.
  (unless (eq (car view) (car org-stat--view))
    (setq org-stat--back (and org-stat--view
                              (<= (nth 1 org-stat--view) (nth 1 view))
                              (<= (nth 2 view) (nth 2 org-stat--view))
                              (not (equal view org-stat--view))
                              (cons org-stat--tab org-stat--view))))
  (setq org-stat--view view
        org-stat--report (org-stat--summarize))
  (org-stat--switch-tab (or tab org-stat--tab)))

(defun org-stat--select (unit)
  "Show the period UNIT, a relative shift, a refresh or the previous view."
  (org-stat--show
   (pcase unit
     ('day (org-stat--period 'day (org-time-string-to-absolute (org-read-date))))
     ('range (org-stat--range
              (org-time-string-to-absolute (org-read-date nil nil nil "Start date"))
              (org-time-string-to-absolute (org-read-date nil nil nil "End date (inclusive)"))))
     ('back (or (cdr org-stat--back) (user-error "No previous report")))
     ('refresh org-stat--view)
     ((pred integerp) (org-stat--shift org-stat--view unit))
     (_ (org-stat--period unit (org-stat--today))))
   (when (eq unit 'back) (car org-stat--back))))

(defun org-stat-quit ()
  "Leave the dashboard and restore the layout from before it opened."
  (interactive)
  (let ((windows org-stat--windows))
    (setq org-stat--windows nil)
    (org-stat--stop-timer)
    (quit-window)
    (when (and windows (eq (selected-frame) (window-configuration-frame windows)))
      (set-window-configuration windows))))

(defun org-stat-show-day ()
  "Pick a day and show it."
  (interactive)
  (org-stat--select 'day))

(defun org-stat-show-week ()
  "Show the current week."
  (interactive)
  (org-stat--select 'week))

(defun org-stat-show-month ()
  "Show the current month."
  (interactive)
  (org-stat--select 'month))

(defun org-stat-show-year ()
  "Show the current year."
  (interactive)
  (org-stat--select 'year))

(defun org-stat-show-range ()
  "Pick an inclusive range of days and show it."
  (interactive)
  (org-stat--select 'range))

(defun org-stat-previous ()
  "Show the previous period of the same length."
  (interactive)
  (org-stat--select -1))

(defun org-stat-next ()
  "Show the next period of the same length."
  (interactive)
  (org-stat--select 1))

(defun org-stat-back ()
  "Return from a day to the period it was opened from."
  (interactive)
  (org-stat--select 'back))

(defun org-stat-refresh ()
  "Rescan agenda files, staying on the same line."
  (interactive)
  (let ((line (line-number-at-pos)))
    (org-stat--select 'refresh)
    (forward-line (1- line))))

(declare-function org-pomodoro "ext:org-pomodoro" (&optional arg))
(declare-function org-pomodoro-active-p "ext:org-pomodoro")

(defun org-stat--task-at-point ()
  "Return the marker of the task on the current line, or nil."
  (when-let* ((pos (text-property-not-all (pos-bol) (pos-eol) 'task nil)))
    (get-text-property pos 'task)))

(defun org-stat-pomodoro ()
  "Start a Pomodoro on the task at point, or stop the running one."
  (interactive)
  (unless (require 'org-pomodoro nil t) (user-error "Install org-pomodoro first"))
  (let ((marker (org-stat--task-at-point)))
    (cond ((org-pomodoro-active-p) (org-pomodoro))
          ((not marker) (user-error "Move to a task to start a Pomodoro"))
          ((not (marker-buffer marker)) (user-error "Source closed; refresh first"))
          (t (org-with-point-at marker (org-pomodoro)))))
  (org-stat-refresh))

(defun org-stat-daily-note ()
  "Open the note of the shown day, or of today for longer periods.
Create it with `org-stat-daily-note-create-function' when it is missing."
  (interactive)
  (unless (or org-stat-daily-note-function org-stat-daily-note-create-function)
    (user-error "Set `org-stat-daily-note-function' first"))
  (let* ((day (if (eq (car org-stat--view) 'day) (nth 1 org-stat--view) (org-stat--today)))
         (file (org-stat--note-file day)))
    (cond ((and file (or (file-exists-p file) (not org-stat-daily-note-create-function)))
           (find-file file))
          (org-stat-daily-note-create-function
           (funcall org-stat-daily-note-create-function (* 60 (org-stat--midnight day))))
          (t (user-error "No note for %s" (org-stat--date day))))))

(org-stat-define-widget 'clock
  :title "Clock" :icon "◉" :render #'org-stat--live-clock :dynamic t)
(org-stat-define-widget 'heatmap
  :title "Heatmap" :icon "▦" :render #'org-stat--heatmap)
(org-stat-define-widget 'timeline
  :title "Timeline" :icon "◷" :render #'org-stat--timeline
  :help (lambda () (format "%s active   %s gap" (car org-stat-timeline-glyphs) (cadr org-stat-timeline-glyphs))))
(org-stat-define-widget 'task-timeline
  :title "Task timeline" :icon "◷" :render #'org-stat--task-timeline)
(org-stat-define-widget 'note
  :title "Note" :icon "✎" :render #'org-stat--note)
(org-stat-define-widget 'tasks
  :title "Tasks" :icon "◆" :render #'org-stat--tasks)
(org-stat-define-widget 'habits
  :title "Habits" :icon "✓" :render #'org-stat--habits-widget
  :help "RET or click: log a completion; C-u RET or -: remove one")
(org-stat-define-widget 'tags
  :title "Tags" :icon "#" :render #'org-stat--tags
  :help "Shared time counts once per tag")
(org-stat-define-widget 'header
  :title "Header" :render #'org-stat--header :dynamic t)

(defvar-keymap org-stat-mode-map
  :parent special-mode-map
  "TAB" #'forward-button "<backtab>" #'backward-button
  "d" #'org-stat-show-day   "w" #'org-stat-show-week
  "m" #'org-stat-show-month "y" #'org-stat-show-year
  "r" #'org-stat-show-range "[" #'org-stat-previous
  "]" #'org-stat-next       "b" #'org-stat-back
  "g" #'org-stat-refresh    "f" #'org-stat-filter-tag
  "x" #'org-stat-clear-tag  "o" #'org-stat-goto-clock
  "p" #'org-stat-pomodoro   "n" #'org-stat-daily-note
  "-" #'org-stat-habit-decrement
  "?" #'org-stat-toggle-hints "q" #'org-stat-quit)

(dotimes (i 9)
  (keymap-set org-stat-mode-map (number-to-string (1+ i)) #'org-stat-select-tab))

(define-derived-mode org-stat-mode special-mode "Org Stat"
  "Browse clocked time across agenda files."
  (setq org-stat--tab (if (<= 1 org-stat-default-tab (length org-stat-tabs)) org-stat-default-tab 1)
        org-stat--hints-shown org-stat-show-hints)
  (add-hook 'kill-buffer-hook #'org-stat--stop-timer nil t)
  (add-hook 'change-major-mode-hook #'org-stat--stop-timer nil t)
  (add-hook 'window-buffer-change-functions #'org-stat--sync-timer nil t)
  (add-hook 'window-size-change-functions #'org-stat--resize nil t)
  (setq-local indent-tabs-mode nil)
  (setq-local truncate-lines t))

;;;###autoload
(defun org-stat ()
  "Open the clock dashboard for `org-stat-default-period'.
Reopening keeps the tab, tag filter and kind of period, moved to today;
a custom range keeps its dates."
  (interactive)
  (let* ((windows (if (derived-mode-p 'org-stat-mode) org-stat--windows
                    (current-window-configuration)))
         (buffer (get-buffer "*Org Stat*"))
         (view (and buffer (eq (buffer-local-value 'major-mode buffer) 'org-stat-mode)
                    (buffer-local-value 'org-stat--view buffer))))
    (pop-to-buffer "*Org Stat*" '(display-buffer-full-frame))
    (unless view (org-stat-mode))
    (unless (<= 1 org-stat--tab (length org-stat-tabs)) (setq org-stat--tab 1))
    (setq org-stat--windows windows
          org-stat--back nil)
    (org-stat--show (if (eq (car view) 'range) view
                      (org-stat--period (or (car view) org-stat-default-period) (org-stat--today))))))

(provide 'org-stat)
;;; org-stat.el ends here
