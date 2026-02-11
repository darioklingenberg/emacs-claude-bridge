;;; ecb-undo-narration.el --- Narrate undo history for Claude Code context  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dario Klingenberg

;; Author: Dario Klingenberg <dario@ellamind.com>
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Traverse `buffer-undo-list' (or undo-tree if available) to produce a
;; human-readable narrative of recent editing activity:
;;
;; - What regions were modified and how many times
;; - Where "hotspots" are (regions edited repeatedly, indicating iteration)
;; - Relative timestamps of changes
;;
;; - `ecb-undo-narration-collect' gathers a timeline of changes.
;; - `ecb-undo-narration-as-string' formats a human-readable narrative.
;; - `ecb-undo-narration-send-to-claude' sends the narration to Claude Code.
;;
;; Soft dependencies: undo-tree (used if available), claude-code-ide.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function claude-code-ide-send-prompt "claude-code-ide")
(declare-function undo-tree-current "undo-tree")
(declare-function undo-tree-node-previous "undo-tree")
(declare-function undo-tree-node-undo "undo-tree")
(declare-function undo-tree-node-timestamp "undo-tree")

(defgroup ecb-undo-narration nil
  "Narrate undo history for Claude Code context."
  :group 'emacs-claude-bridge
  :prefix "ecb-undo-narration-")

(defcustom ecb-undo-narration-time-window 600
  "Time window in seconds for collecting undo entries.
Only entries within this many seconds from now are included."
  :type 'integer
  :group 'ecb-undo-narration)

(defcustom ecb-undo-narration-min-edit-count 2
  "Minimum number of edits in a region to report it as a hotspot."
  :type 'integer
  :group 'ecb-undo-narration)

(defcustom ecb-undo-narration-max-length 3000
  "Maximum character length of the generated narrative."
  :type 'integer
  :group 'ecb-undo-narration)

(defcustom ecb-undo-narration-bucket-lines 5
  "Number of lines to group together when identifying hotspot regions."
  :type 'integer
  :group 'ecb-undo-narration)

(defcustom ecb-undo-narration-claude-prompt-prefix
  "Here is a narrative of my recent editing activity in the current buffer. This shows where I have been iterating and may indicate areas where I am struggling or focusing:\n\n"
  "Prefix text prepended to the narration when sending to Claude."
  :type 'string
  :group 'ecb-undo-narration)

;;; Internal data structures

(cl-defstruct (ecb-undo-entry
               (:constructor ecb-undo-entry-create)
               (:copier nil))
  "A single undo event with position and timing info."
  type       ;; 'insert, 'delete, or 'property-change
  beg        ;; beginning position
  end        ;; end position
  text       ;; deleted text (for deletions) or nil
  timestamp  ;; time value or nil
  line-beg   ;; beginning line number
  line-end)  ;; ending line number

(cl-defstruct (ecb-undo-hotspot
               (:constructor ecb-undo-hotspot-create)
               (:copier nil))
  "A region that was edited repeatedly."
  line-start
  line-end
  edit-count
  types       ;; list of edit types
  first-time  ;; earliest timestamp
  last-time)  ;; most recent timestamp

;;; Internal helpers

(defun ecb-undo-narration--current-time-float ()
  "Return the current time as a float."
  (float-time))

(defun ecb-undo-narration--timestamp-from-undo-entry (entry)
  "Extract a timestamp from an undo list ENTRY, if present.
Returns a float time or nil."
  ;; In buffer-undo-list, timestamps appear as (t . TIME-VALUE) entries
  (when (and (consp entry) (eq (car entry) t))
    (let ((time-val (cdr entry)))
      (cond
       ((numberp time-val) time-val)
       ((consp time-val) (float-time time-val))
       (t nil)))))

(defun ecb-undo-narration--parse-undo-list (undo-list time-window)
  "Parse UNDO-LIST entries within TIME-WINDOW seconds from now.
Returns a list of `ecb-undo-entry' structs."
  (let ((_now (ecb-undo-narration--current-time-float))
        (cutoff (- (ecb-undo-narration--current-time-float) time-window))
        (current-timestamp nil)
        (entries nil))
    (dolist (elt undo-list)
      (cond
       ;; nil separates undo boundaries
       ((null elt) nil)
       ;; (t . TIME) -- timestamp marker
       ((and (consp elt) (eq (car elt) t))
        (let ((ts (ecb-undo-narration--timestamp-from-undo-entry elt)))
          (when ts
            (setq current-timestamp ts))
          ;; Stop if we have gone past the time window
          (when (and ts (< ts cutoff))
            (cl-return-from ecb-undo-narration--parse-undo-list
              (nreverse entries)))))
       ;; (BEG . END) -- insertion (undo means delete this range)
       ((and (consp elt)
             (integerp (car elt))
             (integerp (cdr elt)))
        (let* ((beg (min (car elt) (cdr elt)))
               (end (max (car elt) (cdr elt)))
               (line-beg (save-excursion
                           (goto-char (min beg (point-max)))
                           (line-number-at-pos)))
               (line-end (save-excursion
                           (goto-char (min end (point-max)))
                           (line-number-at-pos))))
          (push (ecb-undo-entry-create
                 :type 'insert
                 :beg beg :end end
                 :text nil
                 :timestamp current-timestamp
                 :line-beg line-beg :line-end line-end)
                entries)))
       ;; (TEXT . POS) -- deletion (undo means insert TEXT at POS)
       ((and (consp elt)
             (stringp (car elt))
             (integerp (cdr elt)))
        (let* ((text (car elt))
               (pos (abs (cdr elt)))
               (len (length text))
               (line-beg (save-excursion
                           (goto-char (min pos (point-max)))
                           (line-number-at-pos)))
               (line-end (save-excursion
                           (goto-char (min (+ pos len) (point-max)))
                           (line-number-at-pos))))
          (push (ecb-undo-entry-create
                 :type 'delete
                 :beg pos :end (+ pos len)
                 :text text
                 :timestamp current-timestamp
                 :line-beg line-beg :line-end line-end)
                entries)))
       ;; (apply FUNC . ARGS) or (PROP POS VAL BEG END) -- skip complex entries
       (t nil)))
    (nreverse entries)))

(defun ecb-undo-narration--bucket-key (line)
  "Return the bucket key for LINE based on `ecb-undo-narration-bucket-lines'."
  (* ecb-undo-narration-bucket-lines
     (/ line ecb-undo-narration-bucket-lines)))

(defun ecb-undo-narration--find-hotspots (entries)
  "Identify hotspot regions from ENTRIES.
Returns a list of `ecb-undo-hotspot' structs, sorted by edit count descending."
  (let ((buckets (make-hash-table :test 'equal)))
    ;; Group entries by line bucket
    (dolist (entry entries)
      (let* ((line-beg (ecb-undo-entry-line-beg entry))
             (line-end (ecb-undo-entry-line-end entry))
             (key (ecb-undo-narration--bucket-key line-beg)))
        ;; An entry may span multiple buckets
        (while (<= key (ecb-undo-narration--bucket-key line-end))
          (push entry (gethash key buckets))
          (setq key (+ key ecb-undo-narration-bucket-lines)))))
    ;; Convert buckets to hotspots
    (let ((hotspots nil))
      (maphash
       (lambda (_bucket-start bucket-entries)
         (when (>= (length bucket-entries) ecb-undo-narration-min-edit-count)
           (let ((line-min most-positive-fixnum)
                 (line-max 0)
                 (types nil)
                 (earliest nil)
                 (latest nil))
             (dolist (e bucket-entries)
               (setq line-min (min line-min (ecb-undo-entry-line-beg e)))
               (setq line-max (max line-max (ecb-undo-entry-line-end e)))
               (cl-pushnew (ecb-undo-entry-type e) types)
               (when-let ((ts (ecb-undo-entry-timestamp e)))
                 (when (or (null earliest) (< ts earliest))
                   (setq earliest ts))
                 (when (or (null latest) (> ts latest))
                   (setq latest ts))))
             (push (ecb-undo-hotspot-create
                    :line-start line-min
                    :line-end line-max
                    :edit-count (length bucket-entries)
                    :types types
                    :first-time earliest
                    :last-time latest)
                   hotspots))))
       buckets)
      ;; Sort by edit count descending
      (sort hotspots
            (lambda (a b)
              (> (ecb-undo-hotspot-edit-count a)
                 (ecb-undo-hotspot-edit-count b)))))))

(defun ecb-undo-narration--format-time-ago (timestamp)
  "Format TIMESTAMP as a human-readable relative time string."
  (if (null timestamp)
      "unknown time"
    (let* ((now (ecb-undo-narration--current-time-float))
           (diff (- now timestamp)))
      (cond
       ((< diff 10) "just now")
       ((< diff 60) (format "%d seconds ago" (round diff)))
       ((< diff 3600) (format "%d minutes ago" (round (/ diff 60))))
       (t (format "%.1f hours ago" (/ diff 3600.0)))))))

(defun ecb-undo-narration--format-duration (start-time end-time)
  "Format the duration between START-TIME and END-TIME."
  (if (or (null start-time) (null end-time))
      ""
    (let ((diff (- end-time start-time)))
      (cond
       ((< diff 10) "within seconds")
       ((< diff 60) (format "over %d seconds" (round diff)))
       ((< diff 3600) (format "over %d minutes" (round (/ diff 60))))
       (t (format "over %.1f hours" (/ diff 3600.0)))))))

;;; Public API

;;;###autoload
(defun ecb-undo-narration-collect ()
  "Collect undo history for the current buffer.
Returns a plist with :entries (list of `ecb-undo-entry') and
:hotspots (list of `ecb-undo-hotspot')."
  (unless (listp buffer-undo-list)
    (user-error "Undo information is not available for this buffer"))
  (let* ((entries (ecb-undo-narration--parse-undo-list
                   buffer-undo-list
                   ecb-undo-narration-time-window))
         (hotspots (ecb-undo-narration--find-hotspots entries)))
    (list :entries entries :hotspots hotspots)))

;;;###autoload
(defun ecb-undo-narration-as-string ()
  "Format a human-readable narrative of recent undo activity.
Returns a string."
  (let* ((data (ecb-undo-narration-collect))
         (entries (plist-get data :entries))
         (hotspots (plist-get data :hotspots))
         (parts nil))
    (if (null entries)
        (format "No recorded edits in the last %d seconds in %s."
                ecb-undo-narration-time-window (buffer-name))
      ;; Summary line
      (push (format "Buffer: %s (%s)\nTotal edits recorded: %d in the last %d seconds.\n"
                     (buffer-name)
                     (or buffer-file-name "no file")
                     (length entries)
                     ecb-undo-narration-time-window)
            parts)
      ;; Hotspots
      (if (null hotspots)
          (push "No hotspot regions detected (edits are spread out).\n" parts)
        (push (format "Hotspot regions (%d detected):\n" (length hotspots)) parts)
        (dolist (hs hotspots)
          (let* ((line-range (if (= (ecb-undo-hotspot-line-start hs)
                                    (ecb-undo-hotspot-line-end hs))
                                (format "line %d" (ecb-undo-hotspot-line-start hs))
                              (format "lines %d-%d"
                                      (ecb-undo-hotspot-line-start hs)
                                      (ecb-undo-hotspot-line-end hs))))
                 (type-desc (mapconcat
                             (lambda (type)
                               (pcase type
                                 ('insert "insertions")
                                 ('delete "deletions")
                                 (_ "changes")))
                             (ecb-undo-hotspot-types hs)
                             " and "))
                 (duration (ecb-undo-narration--format-duration
                            (ecb-undo-hotspot-first-time hs)
                            (ecb-undo-hotspot-last-time hs)))
                 (recency (ecb-undo-narration--format-time-ago
                           (ecb-undo-hotspot-last-time hs))))
            (push (format "  - %s: modified %d times (%s) %s, most recent %s"
                          line-range
                          (ecb-undo-hotspot-edit-count hs)
                          type-desc
                          duration
                          recency)
                  parts))))
      ;; Edit timeline summary
      (let* ((insert-count (cl-count 'insert entries :key #'ecb-undo-entry-type))
             (delete-count (cl-count 'delete entries :key #'ecb-undo-entry-type)))
        (push (format "\nEdit breakdown: %d insertions, %d deletions."
                      insert-count delete-count)
              parts))
      ;; Truncate if needed
      (let ((result (mapconcat #'identity (nreverse parts) "\n")))
        (if (> (length result) ecb-undo-narration-max-length)
            (concat (substring result 0 (- ecb-undo-narration-max-length 20))
                    "\n... [truncated]")
          result)))))

;;;###autoload
(defun ecb-undo-narration-send-to-claude ()
  "Send the undo narration for the current buffer to Claude Code."
  (interactive)
  (unless (fboundp 'claude-code-ide-send-prompt)
    (user-error "claude-code-ide is not available"))
  (let ((narration (ecb-undo-narration-as-string)))
    (claude-code-ide-send-prompt
     (concat ecb-undo-narration-claude-prompt-prefix narration))
    (message "ecb-undo-narration: Sent narration to Claude Code (%d chars)"
             (length narration))))

;;;###autoload
(defun ecb-undo-narration-show ()
  "Display the undo narration in a temporary buffer."
  (interactive)
  (let ((narration (ecb-undo-narration-as-string)))
    (with-current-buffer (get-buffer-create "*ecb-undo-narration*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert narration))
      (goto-char (point-min))
      (special-mode)
      (pop-to-buffer (current-buffer)))))

(provide 'ecb-undo-narration)
;;; ecb-undo-narration.el ends here
