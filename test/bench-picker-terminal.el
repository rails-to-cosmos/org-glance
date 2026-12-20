;;; bench-picker-terminal.el --- Terminal picker probes -*- lexical-binding: t; -*-

;;; Commentary:
;; Observe the real Transient and Vertico commands in a disposable terminal.

;;; Code:

(require 'bench-graph)

(defvar vertico--candidates-ov)
(defvar vertico--total)
(defvar vertico--input)
(declare-function vertico-mode "vertico")

(defconst org-glance-terminal-bench--commands
  '((org-glance-open . "open") (org-glance-overview . "overview")
    (org-glance-materialize . "materialize")))

(defvar org-glance-terminal-bench--start nil)
(defvar org-glance-terminal-bench--command nil)
(defvar org-glance-terminal-bench--displayed nil)
(defvar org-glance-terminal-bench--phases nil)
(defvar org-glance-terminal-bench--collection nil)
(defvar org-glance-terminal-bench--matches nil)
(defvar org-glance-terminal-bench--outcome nil)
(defvar org-glance-terminal-bench--decodes 0)

(defun org-glance-terminal-bench--signal (stage)
  "Send STAGE to the PTY after preceding terminal output."
  (send-string-to-terminal (format "\e]777;org-glance;%s\a" stage)))

(defun org-glance-terminal-bench--clock ()
  "Read elapsed time and GC counters."
  (list (float-time) gcs-done gc-elapsed))

(defun org-glance-terminal-bench--mark (stage)
  "Record time and GC since the start of the active sample at STAGE."
  (let ((clock (org-glance-terminal-bench--clock)))
    (cl-destructuring-bind (seconds gcs gc-seconds)
        (cl-mapcar #'- clock org-glance-terminal-bench--start)
      (push (cons stage (list :ms (* 1000 seconds) :gcs gcs
                              :gc-ms (* 1000 gc-seconds)))
            org-glance-terminal-bench--phases))))

(defun org-glance-terminal-bench--pre-command ()
  "Start a sample or mark dispatch before an actual picker command."
  (cond
   ((eq this-command 'org-glance-transient)
    (setq org-glance-terminal-bench--start (org-glance-terminal-bench--clock)
          org-glance-terminal-bench--phases nil
          org-glance-terminal-bench--command nil
          org-glance-terminal-bench--displayed nil
          org-glance-terminal-bench--collection nil
          org-glance-terminal-bench--matches nil
          org-glance-terminal-bench--outcome nil
          org-glance-terminal-bench--decodes 0))
   ((and org-glance-terminal-bench--start
         (assq this-command org-glance-terminal-bench--commands))
    (setq org-glance-terminal-bench--command
          (alist-get this-command org-glance-terminal-bench--commands))
    (org-glance-terminal-bench--mark :dispatch))))

(defun org-glance-terminal-bench--read (read prompt collection &rest args)
  "Call READ on PROMPT, COLLECTION and ARGS, observing entry and unwind."
  (if (not org-glance-terminal-bench--command)
      (apply read prompt collection args)
    (org-glance-terminal-bench--mark :prompt)
    (setq org-glance-terminal-bench--collection collection)
    (condition-case err
        (prog1 (apply read prompt collection args)
          (setq org-glance-terminal-bench--outcome "return"))
      (quit
       (setq org-glance-terminal-bench--outcome "quit")
       (run-at-time 0 nil #'org-glance-terminal-bench--finish-sample)
       (signal (car err) (cdr err))))))

(defun org-glance-terminal-bench--display (&rest _)
  "Observe the empty prompt and the refreshed input in an active Vertico session."
  (when (and org-glance-terminal-bench--start
             (assq :prompt org-glance-terminal-bench--phases)
             (minibufferp) (overlayp vertico--candidates-ov))
    (let ((input (minibuffer-contents-no-properties)))
      (cond
       ((and (equal input "") (> vertico--total 0)
             (overlay-get vertico--candidates-ov 'before-string)
             (not (assq :display org-glance-terminal-bench--phases)))
        (redisplay t)
        (org-glance-terminal-bench--mark :display)
        (setq org-glance-terminal-bench--displayed vertico--total)
        (org-glance-terminal-bench--signal "display"))
       ((and (equal input "z") (equal (car-safe vertico--input) input)
             (not (assq :input org-glance-terminal-bench--phases)))
        (redisplay t)
        (org-glance-terminal-bench--mark :input)
        (setq org-glance-terminal-bench--matches vertico--total)
        (run-with-idle-timer 0 nil #'org-glance-terminal-bench--signal "input"))))))

(defun org-glance-terminal-bench--post-command ()
  "Observe redisplay of the displayed Transient menu."
  (when (and (eq this-command 'org-glance-transient)
             (get-buffer-window transient--buffer-name))
    (redisplay t)
    (org-glance-terminal-bench--mark :menu)
    (org-glance-terminal-bench--signal "menu")))

(defun org-glance-terminal-bench--finish-sample ()
  "Record cancellation after control returns to the outer command loop."
  (unless (active-minibuffer-window)
    (redisplay t)
    (org-glance-terminal-bench--mark :exit)
    (org-glance-terminal-bench--signal "exit")
    (let* ((collection org-glance-terminal-bench--collection)
           (values (mapcar (lambda (entry)
                             (if (consp entry)
                                 (cons (car entry) (org-glance-headline-metadata:id (cdr entry)))
                               entry))
                           collection))
           (record (list :phases (cl-mapcan (lambda (phase) (list (car phase) (cdr phase)))
                                          (reverse org-glance-terminal-bench--phases))
                         :command org-glance-terminal-bench--command
                         :displayed org-glance-terminal-bench--displayed
                         :outcome org-glance-terminal-bench--outcome
                         :matches org-glance-terminal-bench--matches
                         :candidates (length collection)
                         :fingerprint (org-glance-bench:fingerprint values)
                         :deserializations org-glance-terminal-bench--decodes)))
      (setq org-glance-terminal-bench--start nil
            org-glance-terminal-bench--command nil
            org-glance-terminal-bench--collection nil)
      (write-region (concat (json-serialize record) "\n") nil
                    (getenv "OG_TERMINAL_RECORDS") t 'silent))
    (org-glance-terminal-bench--signal "record")))

(defun org-glance-terminal-bench:seed ()
  "Publish the synthetic fixture in the disposable graph."
  (org-glance-bench:build (org-glance-graph (getenv "OG_TERMINAL_GRAPH"))
                         (org-glance-bench:positive-integer (getenv "OG_TERMINAL_SIZE"))))

(defun org-glance-terminal-bench:edit ()
  "Publish one linked Zebra headline from a peer process."
  (org-glance-graph:add
   (org-glance-graph (getenv "OG_TERMINAL_GRAPH"))
   (org-glance-test:headline "bench-zebra" "* TODO Zebra :zebra:"
                              "A [[https://example.com][link]].")))

(defun org-glance-terminal-bench:run ()
  "Install terminal probes and signal that the key driver can start."
  (require 'vertico)
  (setq org-glance-plugins nil
        org-glance-filter-spec nil
        completion-styles '(substring))
  (org-glance-init (getenv "OG_TERMINAL_GRAPH"))
  (vertico-mode 1)
  (keymap-global-set "C-x j" #'org-glance-transient)
  (advice-add 'completing-read :around #'org-glance-terminal-bench--read)
  (advice-add 'vertico--exhibit :after #'org-glance-terminal-bench--display)
  (advice-add 'org-glance-headline-metadata:deserialize :before
              (lambda (&rest _) (cl-incf org-glance-terminal-bench--decodes)))
  (add-hook 'pre-command-hook #'org-glance-terminal-bench--pre-command -90)
  (add-hook 'post-command-hook #'org-glance-terminal-bench--post-command 90)
  (org-glance-terminal-bench--signal "ready"))

(provide 'bench-picker-terminal)
;;; bench-picker-terminal.el ends here
