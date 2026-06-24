;;; tsort-tab.el --- A frequency-sorted buffer switcher for tab-bar-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Shanyou Li

;; Author: Shanyou Li <shanyouli6@gmail.com>
;; Maintainer: Shanyou Li <shanyouli6@gmail.com>
;; Version: 4.9
;; Keywords: convenience, tabs, frames
;; URL: https://github.com/shanyouli/tsort-tab
;; Package-Requires: ((emacs "27.1") (cl-lib "0.5"))

;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;; Version: 5.0

;; 2026-06-09:
;;       fix: keep project scope switch advice synchronized with runtime command list changes and late-loaded commands
;;       fix: support projectile-switch-project and Doom +workspace-switch without treating workspace names as project roots
;;       fix: avoid probing remote project roots with project-current during project scope normalization
;;       test: expand ERT coverage for project scope, buffer lifecycle, kill commands, auto-width, and mode cleanup
;;       fix: silence tsort-tab-stress byte-compile warnings with explicit cross-file declarations
;;       change: move ERT and stress runner files under tests/
;;
;; 2026-06-06:
;;       fix: prevent killed buffers and deleted frame state from being retained indefinitely
;;       fix: bound auto-width memoization cache to avoid unbounded growth with dynamic tab names
;;
;; 2026-06-01:
;;       breaking: rename tsort-tab-kill-non-project-buffers to tsort-tab-kill-other-project-buffers
;;       fix: make project kill commands fall back to default-directory matching outside projects
;;       fix: apply tsort-tab-kill-include-unmanaged-non-hidden-buffers consistently in project-scoped kills
;;       fix: restore original tab state for frames created while tsort-tab-mode is active
;;       change: only reward idle buffers relative to the currently focused frame
;;       fix: remove stale hide predicate caching for dynamic buffer visibility rules
;;
;; 2026-04-24:
;;       fix: prevent crash in auto-width logic when encountering non-string tab data
;;       refactor: conform to standard Emacs plugin format and add MIT License
;;       feature: add tsort-tab-select-tab for fuzzy matching buffer selection
;;       refactor: optimize sync-buffers-h by separating kill/switch paths
;;       fix: highlight new active buffer correctly after killing current buffer
;;       fix: make buffer predicates safe for killed buffers to prevent sync crashes
;;       feature: add interactive functions for batch buffer management (extension, other, project)
;;
;; 2026-05-31:
;;       fix: update project scope from the switch target dir so frame tabs refresh after project-switch-project
;;       fix: filter project-scoped non-file buffers by default-directory
;;       fix: resolve string project scopes through project.el before treating them as roots
;;       fix: remove killed buffers from every frame's tab data
;;       fix: avoid killing current buffer when project commands run outside a project
;;       fix: use the correct frame cache key for auto-width reuse
;;       fix: remove killed buffer tabs by buffer identity instead of duplicate names
;;       fix: restore pre-existing tab-bar-mode and auto-width state on disable
;;       fix: keep killed-buffer cleanup compatible with older tab data
;;       fix: restore original frame tabs when tsort-tab-mode is disabled
;;       fix: close-tab advice prefers tab's buffer identity when available
;;       fix: make repeated tsort-tab-mode enable calls idempotent
;;       fix: sync selected window buffer with the clicked tab buffer
;;       fix: move tsort-tab per-frame caches out of frame-parameters to avoid kill-buffer scope corruption

;; 2026-04-22:
;;       optimize: further simplify sync-buffers-h logic (redundant checks removal)
;;       optimize: simplify "Fast Switch" conditions by removing redundant Magit check
;;       optimize: refine "Fast Switch" conditions in sync-buffers-h (ensure both buffers existed)
;;       optimize: implement "Fast Switch" in sync-buffers-h to avoid full tab regeneration
;;       optimize: refactor update-frame-tabs to accept an explicit active-buffer argument
;;       fix: restore full reordering in tsort-tab-refresh-list using stable sort
;;       optimize: implement global hash-based incremental updates for auto-width
;;       optimize: eliminate temporary list allocation in drop logic
;;       optimize: deep performance refactor for auto-width logic (reduce traversals, pre-classify tabs)
;;       optimize: modularize tsort-tab--advice-auto-width for better maintainability
;;       optimize: implement lazy calculation and efficient local reordering
;;       optimize: refine auto-width logic with selective compression and precise drop sequence
;;       optimize: add buffer filtering cache and reduce pixel width calls

;; 2026-04-21:
;;       fix: tab-bar not displaying
;; 2026-04-17:
;;       this package now customizes frame-parameter tabs
;;       layout, face depends entirely on tab-bar-* params
;; 2026-04-16:
;;       remove unnecessary features
;; 2026-04-15:
;;       optimize refresh performance
;;       remove obsolete code
;; 2.1: fix Frame drift in reorder
;; 2.0: no longer customize tab-bar-tabs-function, update frame-parameter 'tabs
;;      update tab-bar-mode data
;; 1.9.1: convert tsort-tab--last-buffer, tsort-tab--dirty to frame-parameter
;; 1.9: manage tabs via frame-parameter
;; 1.8: fix magit breaking emacs
;; 1.7: fix tab not auto-switching
;; 1.6: basic functionality

;;; Commentary:

;; `tsort-tab` provides a highly optimized, frequency-sorted buffer switcher
;; that integrates seamlessly with the built-in `tab-bar-mode`.
;;
;; Key features:
;; - Frequency-based sorting (Stay time, Idle rewards, Lazy decay).
;; - High-performance UI rendering using frame-parameters.
;; - Anti-wrapping logic with pixel-perfect width calculation.
;; - Incremental updates for minimal GC pressure.
;; - Integration with `project.el`.

;;; Code:

(require 'tab-bar)
(require 'cl-lib)
(require 'project)
(require 'seq)

(declare-function tab-bar--tab-index-by-mouse "tab-bar" (event))

(defgroup tsort-tab nil
  "Frequency-sorted tab-bar manager."
  :group 'convenience
  :prefix "tsort-tab-")

;;; --- Customization ---

(defcustom tsort-tab-hide-buffer-functions nil
  "Functions to check if a buffer should be hidden.
Each function receives a buffer as argument and should return non-nil to hide."
  :type '(repeat function))

(defcustom tsort-tab-hide-buffers nil
  "Buffers that should not be displayed on `tsort-tab'.
When nil, no extra buffers are hidden this way.
When a list, hide buffers whose names are members of the list.
When a function, call it with a buffer; hide the buffer when it returns non-nil.
Matched buffers are hidden like Magit buffers, so they are not temporarily shown
on `tsort-tab' even when selected."
  :type '(choice (const :tag "Disabled" nil)
                 (repeat :tag "Buffer names" string)
                 function))

(defcustom tsort-tab-stay-increment 1
  "Frequency increment per stay interval."
  :type 'integer)

(defcustom tsort-tab-stay-interval 5
  "Interval in seconds for stay-time frequency increment."
  :type 'integer)

(defcustom tsort-tab-idle-reward 2
  "Frequency reward given after a buffer remains active for a threshold."
  :type 'integer)

(defcustom tsort-tab-idle-threshold 60
  "Idle duration in seconds before giving an idle reward."
  :type 'integer)

(defcustom tsort-tab-enable-decay t
  "Whether to enable frequency decay for inactive buffers."
  :type 'boolean)

(defcustom tsort-tab-idle-decay-interval 30
  "Interval in seconds for frequency decay calculation."
  :type 'integer)

(defcustom tsort-tab-idle-decay 1
  "Amount of frequency to decay per interval."
  :type 'integer)

(defcustom tsort-tab-max-stat-time 3600
  "Maximum stay duration (in seconds) used for frequency calculation."
  :type 'integer)

(defcustom tsort-tab-kill-include-unmanaged-non-hidden-buffers nil
  "Whether kill commands should include unmanaged non-hidden buffers.
When non-nil, `tsort-tab-kill-other-buffers',
`tsort-tab-kill-other-project-buffers', and
`tsort-tab-kill-project-buffers' also evaluate buffers that are not in
`tsort-tab-visible-buffers' but whose names do not start with a space.
`tsort-tab-kill-same-extension-buffers' is intentionally excluded."
  :type 'boolean)

(defcustom tsort-tab-auto-width-cache-limit 4096
  "Maximum entries kept in `tab-bar--auto-width-hash'.
The cache is cleared when it grows beyond this limit.  Set to nil to disable
this limit."
  :type '(choice (const :tag "Unlimited" nil)
                 natnum))

(defcustom tsort-tab-project-scope-on-switch nil
  "Whether project switch commands should scope `tsort-tab' to that project.
When non-nil, commands in `tsort-tab-project-scope-commands' set a frame-local
project scope after they successfully return.  While scoped, buffers with
`buffer-file-name' outside the scoped project are hidden from that frame's
project tab list like ordinary special buffers, while
`tsort-tab-visible-buffers' remains the global list.  The currently selected
out-of-scope buffer is still shown temporarily unless
`tsort-tab-project-scope-hide-active-outside-project' is non-nil."
  :type 'boolean)

(defcustom tsort-tab-project-scope-hide-active-outside-project nil
  "Whether project scope should hide even the active out-of-project buffer.
When nil, an active buffer outside the scoped project is displayed temporarily
so the selected buffer remains visible in the tab bar.  When non-nil, project
scope strictly displays only in-project buffers."
  :type 'boolean)

(defcustom tsort-tab-project-scope-commands '(project-switch-project)
  "Commands that should update the frame-local project scope after success.
Each command is advised after it returns.  Commands that do not leave point in a
buffer whose `default-directory' belongs to the target project can instead call
`tsort-tab-set-project-scope' directly."
  :type '(repeat function))

(defface tsort-tab-border-face '((t nil))
  "Face used for the tab-bar separator."
  :group 'tsort-tab)

;;; --- Internal Variables ---

(defvar tsort-tab-visible-buffers nil
  "Compatibility snapshot of visible buffers, sorted by frequency.")
(defvar tsort-tab-mode nil
  "Non-nil if `tsort-tab-mode' is enabled.")
(defvar tsort-tab-mode-map
  (let ((km (make-sparse-keymap)))
    km)
  "Keymap to use in tsort-tab mode.")

(defvar tsort-tab--idle-reward-timer nil)
(defvar tsort-tab--project-scope-advised-commands nil)
(defvar tsort-tab--project-scope-advice-functions nil)
(defvar tsort-tab--project-scope-option-watcher-active nil)
(defvar tsort-tab--project-scope-commands-watcher-active nil)
(defvar tsort-tab--project-scope-after-load-hook-active nil)
(defvar tsort-tab--project-scope-option-applied :tsort-tab--unset)
(defvar tsort-tab--frame-state-table (make-hash-table :test #'eql))
(defvar tsort-tab--buffer-state-table (make-hash-table :test #'eql))
(defvar tsort-tab--visible-buffer-ids nil)
(defvar tsort-tab--next-buffer-id 0)
(defvar tsort-tab--next-frame-id 0)
(defvar tsort-tab--buffers-being-killed nil)

(defvar tsort-tab--orig-separator nil)
(defvar tsort-tab--orig-new-button nil)
(defvar tsort-tab--orig-auto-width nil)
(defvar tsort-tab--orig-tab-bar-mode nil)
(defvar tsort-tab--enabled nil)
(defvar tsort-tab--auto-width-cache-order nil)
(defvar tsort-tab--auto-width-hash-test-defined nil)
(defvar tsort-tab--buffer-resolution-cache nil)
(defvar tsort-tab--project-scope-filter-cache nil)
(defvar-local tsort-tab--buffer-id nil)
;;; --- Macros & Utilities ---

(defmacro tsort-tab-with-buffer (buffer &rest body)
  "Execute BODY in BUFFER's context if it is live."
  (declare (indent 1) (debug t))
  (let ((buf-var (make-symbol "buf")))
    `(let ((,buf-var ,buffer))
       (when (buffer-live-p ,buf-var)
         (with-current-buffer ,buf-var
           ,@body)))))

(defun tsort-tab--get-active-buffer (&optional frame)
  "Get the active buffer of FRAME robustly."
  (let* ((f (or frame (selected-frame)))
         (win (frame-selected-window f))
         (target (if (window-minibuffer-p win)
                     (or (minibuffer-selected-window) win)
                   win)))
    (if (window-live-p target)
        (window-buffer target)
      (current-buffer))))

(defun tsort-tab--tab-bar-new-button-show ()
  "Return `tab-bar-new-button-show' without byte-compiler obsolete warnings."
  (when (boundp 'tab-bar-new-button-show)
    (symbol-value 'tab-bar-new-button-show)))

(defun tsort-tab--frame-id (&optional frame)
  "Return stable internal id for FRAME."
  (let ((target-frame (or frame (selected-frame))))
    (or (frame-parameter target-frame 'tsort-tab--frame-id)
        (let ((id (cl-incf tsort-tab--next-frame-id)))
          (set-frame-parameter target-frame 'tsort-tab--frame-id id)
          id))))

(defun tsort-tab--frame-id-existing (&optional frame)
  "Return FRAME's internal id without creating one."
  (condition-case nil
      (frame-parameter (or frame (selected-frame)) 'tsort-tab--frame-id)
    (error nil)))

(defun tsort-tab--frame-state-get (&optional frame key)
  "Return KEY from FRAME's internal tsort-tab state."
  (plist-get (gethash (tsort-tab--frame-id frame) tsort-tab--frame-state-table) key))

(defun tsort-tab--frame-state-put (frame key value)
  "Store VALUE under KEY in FRAME's internal tsort-tab state."
  (let* ((frame-id (tsort-tab--frame-id frame))
         (state (gethash frame-id tsort-tab--frame-state-table)))
    (puthash frame-id (plist-put state key value) tsort-tab--frame-state-table)
    value))

(defun tsort-tab--frame-state-clear (&optional frame)
  "Clear FRAME's internal tsort-tab state."
  (when-let ((frame-id (tsort-tab--frame-id-existing frame)))
    (remhash frame-id tsort-tab--frame-state-table)))

(defun tsort-tab--forget-frame-state (frame)
  "Remove tsort-tab state for deleted FRAME."
  (tsort-tab--frame-state-clear frame)
  (tsort-tab--prune-dead-frame-state))

(defun tsort-tab--prune-dead-frame-state ()
  "Drop internal state for frames no longer present in `frame-list'."
  (let ((live-frame-ids (make-hash-table :test #'eql))
        stale-frame-ids)
    (dolist (frame (frame-list))
      (when-let ((frame-id (tsort-tab--frame-id-existing frame)))
        (puthash frame-id t live-frame-ids)))
    (maphash
     (lambda (frame-id _state)
       (unless (gethash frame-id live-frame-ids)
         (push frame-id stale-frame-ids)))
     tsort-tab--frame-state-table)
    (dolist (frame-id stale-frame-ids)
      (remhash frame-id tsort-tab--frame-state-table))))

(defun tsort-tab--prune-dead-frame-buffer-refs ()
  "Drop dead buffer references from frame-local tsort-tab state."
  (maphash
   (lambda (frame-id state)
     (let ((last-buffer (plist-get state :last-buffer)))
       (when (and last-buffer
                  (not (buffer-live-p last-buffer)))
         (puthash frame-id
                  (plist-put state :last-buffer nil)
                  tsort-tab--frame-state-table))))
   tsort-tab--frame-state-table))

(defun tsort-tab--save-frame-tabs-state (frame)
  "Save FRAME's original tabs once per mode activation."
  (unless (tsort-tab--frame-state-get frame :orig-tabs-saved)
    (tsort-tab--frame-state-put frame :orig-tabs (copy-tree (frame-parameter frame 'tabs)))
    (tsort-tab--frame-state-put frame :orig-tabs-saved t)))

(defun tsort-tab--focused-frame ()
  "Return the currently focused live frame, or `selected-frame' as fallback."
  (or (cl-find-if (lambda (frame)
                    (and (frame-live-p frame)
                         (frame-focus-state frame)))
                  (frame-list))
      (selected-frame)))

(defun tsort-tab--on-frame-created (frame)
  "Initialize FRAME state when `tsort-tab-mode' is enabled."
  (when tsort-tab-mode
    (tsort-tab--save-frame-tabs-state frame)
    (tsort-tab--refresh-frame frame)))

(defun tsort-tab--buffer-being-killed-p (buf)
  "Return non-nil when BUF is in the middle of `kill-buffer'."
  (memq buf tsort-tab--buffers-being-killed))

(defun tsort-tab--buffer-id-existing (buf)
  "Return BUF's internal tsort-tab id without creating one."
  (and (buffer-live-p buf)
       (buffer-local-value 'tsort-tab--buffer-id buf)))

(defun tsort-tab--buffer-id (buf)
  "Return stable internal id for BUF."
  (when (buffer-live-p buf)
    (or (tsort-tab--buffer-id-existing buf)
        (let ((id (cl-incf tsort-tab--next-buffer-id)))
          (with-current-buffer buf
            (setq tsort-tab--buffer-id id))
          id))))

(defun tsort-tab--buffer-from-id (id)
  "Return the live buffer associated with ID, or nil."
  (if (hash-table-p tsort-tab--buffer-resolution-cache)
      (gethash id tsort-tab--buffer-resolution-cache)
    (cl-find-if (lambda (buf)
                  (eql (tsort-tab--buffer-id-existing buf) id))
                (buffer-list))))

(defun tsort-tab--make-buffer-resolution-cache ()
  "Return a temporary id-to-buffer table for live buffers."
  (let ((cache (make-hash-table :test #'eql)))
    (dolist (buf (buffer-list))
      (when-let ((id (tsort-tab--buffer-id-existing buf)))
        (puthash id buf cache)))
    cache))

(defun tsort-tab--resolve-buffer-ids (ids)
  "Resolve IDS to live buffers."
  (let ((tsort-tab--buffer-resolution-cache
         (or tsort-tab--buffer-resolution-cache
             (tsort-tab--make-buffer-resolution-cache))))
    (delq nil (mapcar #'tsort-tab--buffer-from-id ids))))

(defun tsort-tab--sync-visible-buffers-var ()
  "Refresh `tsort-tab-visible-buffers' from internal ids."
  (setq tsort-tab-visible-buffers
        (tsort-tab--resolve-buffer-ids tsort-tab--visible-buffer-ids)))

(defun tsort-tab--prune-dead-buffers ()
  "Drop dead buffers from internal tsort-tab state."
  (setq tsort-tab--buffers-being-killed
        (cl-remove-if-not #'buffer-live-p tsort-tab--buffers-being-killed))
  (tsort-tab--prune-dead-frame-buffer-refs)
  (let (live-ids stale-ids)
    (dolist (buf (buffer-list))
      (when-let ((id (tsort-tab--buffer-id-existing buf)))
        (push id live-ids)))
    (maphash
     (lambda (id _state)
       (unless (memq id live-ids)
         (push id stale-ids)))
     tsort-tab--buffer-state-table)
    (setq tsort-tab--visible-buffer-ids
          (cl-remove-if (lambda (id) (memq id stale-ids))
                        tsort-tab--visible-buffer-ids))
    (dolist (id stale-ids)
      (remhash id tsort-tab--buffer-state-table)))
  (tsort-tab--sync-visible-buffers-var))

(defun tsort-tab--buffer-state (buf)
  "Return BUF's tsort-tab state plist."
  (when-let ((id (tsort-tab--buffer-id buf)))
    (or (gethash id tsort-tab--buffer-state-table)
           (let ((state (list :freq 0 :last-enter nil :last-idle nil :last-leave nil)))
             (puthash id state tsort-tab--buffer-state-table)
             state))))

(defun tsort-tab--buffer-state-get (buf key)
  "Return KEY from BUF's tsort-tab state."
  (plist-get (tsort-tab--buffer-state buf) key))

(defun tsort-tab--buffer-state-put (buf key value)
  "Store VALUE under KEY in BUF's tsort-tab state."
  (when-let* ((id (tsort-tab--buffer-id buf))
              (state (tsort-tab--buffer-state buf)))
    (puthash id (plist-put state key value) tsort-tab--buffer-state-table)
    value))

(defun tsort-tab--set-tab-bar-new-button-show (value)
  "Set `tab-bar-new-button-show' to VALUE when the variable exists."
  (when (boundp 'tab-bar-new-button-show)
    (set 'tab-bar-new-button-show value)))

(defun tsort-tab--advice-add-once (symbol where function)
  "Add FUNCTION advice to SYMBOL at WHERE unless it is already present."
  (unless (advice-member-p function symbol)
    (advice-add symbol where function)))

(defun tsort-tab--positive-number (value fallback)
  "Return VALUE when it is a positive number, otherwise FALLBACK."
  (if (and (numberp value) (> value 0))
      value
    fallback))

(defun tsort-tab--elapsed-seconds (since now)
  "Return elapsed seconds from SINCE to NOW, clamped at zero."
  (max 0 (- now since)))

(defun tsort-tab--normalize-path (path &optional directory)
  "Return normalized PATH, avoiding remote truename probes.
When DIRECTORY is non-nil, return the result as a directory name."
  (condition-case nil
      (let* ((expanded (expand-file-name path))
             (normalized (if (file-remote-p expanded)
                             expanded
                           (file-truename expanded))))
        (if directory
            (file-name-as-directory normalized)
          normalized))
    (error nil)))

(defun tsort-tab--path-in-directory-p (path root)
  "Return non-nil when PATH is under ROOT without probing remote paths."
  (let ((normalized-path (or (tsort-tab--normalize-path path)
                             (expand-file-name path)))
        (normalized-root (or (tsort-tab--normalize-path root t)
                             (file-name-as-directory (expand-file-name root)))))
    (condition-case nil
        (if (or (file-remote-p normalized-path)
                (file-remote-p normalized-root))
            (string-prefix-p normalized-root normalized-path)
          (file-in-directory-p normalized-path normalized-root))
      (error nil))))

;;; --- Frequency System ---

(defun tsort-tab--on-enter ()
  "Apply decay and update enter timestamp."
  (unless (minibufferp)
    (let* ((buf (current-buffer))
           (now (truncate (float-time)))
           (last-leave (tsort-tab--buffer-state-get buf :last-leave))
           (freq (or (tsort-tab--buffer-state-get buf :freq) 0)))
      (when (and tsort-tab-enable-decay
                 last-leave
                 (> freq 0))
        (let* ((dt (tsort-tab--elapsed-seconds last-leave now))
               (decay (* (/ dt (tsort-tab--positive-number
                                tsort-tab-idle-decay-interval
                                1))
                         tsort-tab-idle-decay)))
          (tsort-tab--buffer-state-put buf :freq (max 0 (- freq decay)))))
      (tsort-tab--buffer-state-put buf :last-enter now))))

(defun tsort-tab--on-leave (buf)
  "Settle stay and idle frequency rewards for BUF."
  (when (buffer-live-p buf)
    (let* ((now (truncate (float-time)))
           (last-enter (tsort-tab--buffer-state-get buf :last-enter))
           (freq (or (tsort-tab--buffer-state-get buf :freq) 0)))
      (when last-enter
        (let* ((dt (min (tsort-tab--elapsed-seconds last-enter now)
                        tsort-tab-max-stat-time)))
          (setq freq (+ freq (* (/ dt (tsort-tab--positive-number
                                        tsort-tab-stay-interval
                                        1))
                                tsort-tab-stay-increment)))
          (when (> dt tsort-tab-idle-threshold)
            (setq freq (+ freq tsort-tab-idle-reward))))
        (tsort-tab--buffer-state-put buf :freq freq)
        (tsort-tab--buffer-state-put buf :last-enter nil)
        (tsort-tab--buffer-state-put buf :last-idle nil)
        (tsort-tab--buffer-state-put buf :last-leave now)))))

(defun tsort-tab-get-freq (buf)
  "Get current frequency of BUF, including uncommitted stay time."
  (if (buffer-live-p buf)
      (let* ((base (or (tsort-tab--buffer-state-get buf :freq) 0))
             (last-enter (tsort-tab--buffer-state-get buf :last-enter)))
        (if last-enter
            (+ base (* (/ (tsort-tab--elapsed-seconds
                           last-enter
                           (truncate (float-time)))
                          (tsort-tab--positive-number
                           tsort-tab-stay-interval
                           1))
                       tsort-tab-stay-increment))
          base))
    0))

(defun tsort-tab--idle-reward-tick ()
  "Timer callback for giving idle rewards to background buffers."
  (tsort-tab--prune-dead-buffers)
  (tsort-tab--prune-dead-frame-state)
  (let ((now (truncate (float-time))))
    (let ((active (tsort-tab--get-active-buffer (tsort-tab--focused-frame))))
      (dolist (buf tsort-tab-visible-buffers)
        (unless (eq buf active)
          (let ((last-enter (tsort-tab--buffer-state-get buf :last-enter))
                (last-idle (tsort-tab--buffer-state-get buf :last-idle))
                (freq (or (tsort-tab--buffer-state-get buf :freq) 0)))
            (when (and last-enter
                       (null last-idle)
                       (> (tsort-tab--elapsed-seconds last-enter now)
                          tsort-tab-idle-threshold))
              (tsort-tab--buffer-state-put buf :freq (+ freq tsort-tab-idle-reward))
              (tsort-tab--buffer-state-put buf :last-idle now))))))))

;;; --- Buffer Filtering ---

(defun tsort-tab-is-magit-p (buf)
  "Return non-nil if BUF is a Magit buffer."
  (tsort-tab-with-buffer buf
    (or (derived-mode-p 'magit-status-mode
                        'magit-process-mode
                        'magit-diff-mode
                        'magit-log-mode)
        (string-prefix-p "COMMIT_EDITMSG" (buffer-name buf)))))

(defun tsort-tab--hide-buffer-p (buf)
  "Return non-nil if BUF matches `tsort-tab-hide-buffers'."
  (when (buffer-live-p buf)
    (cond
     ((functionp tsort-tab-hide-buffers)
      (funcall tsort-tab-hide-buffers buf))
     ((listp tsort-tab-hide-buffers)
      (member (buffer-name buf) tsort-tab-hide-buffers)))))

(defun tsort-tab--no-tab-buffer-p (buf)
  "Return non-nil if BUF should be hidden without a temporary tab."
  (or (tsort-tab-is-magit-p buf)
      (tsort-tab--hide-buffer-p buf)))

(defun tsort-tab--hidden-buffer-name-p (name)
  "Return non-nil when NAME should be hidden by built-in name rules."
  (and (stringp name)
       (> (length name) 0)
       (or (cl-some (lambda (prefix) (string-prefix-p prefix name))
                    '(" *" "*" "► Doom"))
           (eq (aref name 0) ?\s))))

(defun tsort-tab--project-root (project)
  "Return normalized root directory for PROJECT."
  (tsort-tab--normalize-path (project-root project) t))

(defun tsort-tab--normalize-directory-root (path)
  "Return normalized root directory for PATH."
  (tsort-tab--normalize-path path t))

(defun tsort-tab--normalize-project-root (project-or-root)
  "Return normalized root directory for PROJECT-OR-ROOT."
  (cond
   ((stringp project-or-root)
    (let ((expanded (expand-file-name project-or-root)))
      (if (file-remote-p expanded)
          (tsort-tab--normalize-directory-root expanded)
        (if-let ((project (ignore-errors (project-current nil expanded))))
            (or (tsort-tab--project-root-from-object project)
                (tsort-tab--normalize-directory-root expanded))
          (tsort-tab--normalize-directory-root expanded)))))
   (project-or-root
    (tsort-tab--project-root project-or-root))))

(defun tsort-tab--project-root-from-object (project)
  "Return normalized project root for PROJECT, or nil."
  (when project
    (condition-case nil
        (tsort-tab--project-root project)
      (error nil))))

(defun tsort-tab--directory-root (path)
  "Return normalized root for PATH when PATH names a directory."
  (when (stringp path)
    (let ((expanded (expand-file-name path)))
      (when (or (file-remote-p expanded)
                (file-directory-p expanded))
        (tsort-tab--normalize-directory-root expanded)))))

(defun tsort-tab--project-scope-root-candidate (value)
  "Return normalized project scope root for VALUE when it is plausible."
  (cond
   ((stringp value)
    (tsort-tab--directory-root value))
   (value
    (tsort-tab--project-root-from-object value))))

(defun tsort-tab--project-scope-root-from-args (args)
  "Return the first plausible project root found in ARGS."
  (cl-some #'tsort-tab--project-scope-root-candidate args))

(defun tsort-tab--project-scope-doom-workspace-root ()
  "Return Doom workspace project root when available."
  (when (and (fboundp '+workspace-current)
             (fboundp 'persp-parameter))
    (tsort-tab--project-scope-root-candidate
     (ignore-errors
       (funcall 'persp-parameter
                '+workspace-project
                (funcall '+workspace-current))))))

(defun tsort-tab--project-scope-workspace-name-args-p (args)
  "Return non-nil when ARGS look like a workspace switch by name."
  (cl-some (lambda (arg)
             (and (stringp arg)
                  (not (tsort-tab--directory-root arg))))
           args))

(defun tsort-tab--project-scope-current-project-root (&optional prefer-workspace)
  "Return the best project root for the current post-switch context."
  (or (and prefer-workspace
           (tsort-tab--project-scope-doom-workspace-root))
      (tsort-tab--project-root-from-object (ignore-errors (project-current nil)))
      (when (fboundp 'projectile-project-root)
        (tsort-tab--directory-root
         (ignore-errors (funcall 'projectile-project-root))))
      (tsort-tab--project-scope-doom-workspace-root)))

(defun tsort-tab--project-scope-workspace-command-p (command)
  "Return non-nil when COMMAND should prefer workspace project metadata."
  (memq command '(+workspace-switch)))

(defun tsort-tab--project-scope-prefer-workspace-p (command args)
  "Return non-nil when COMMAND and ARGS indicate a workspace switch."
  (or (tsort-tab--project-scope-workspace-command-p command)
      (tsort-tab--project-scope-workspace-name-args-p args)))

(defun tsort-tab--frame-project-root (&optional frame)
  "Return project scope root for FRAME."
  (tsort-tab--frame-state-get frame :project-root))

(defun tsort-tab--project-scope-active-p (&optional frame)
  "Return non-nil when FRAME has an active project scope."
  (and tsort-tab-project-scope-on-switch
       (tsort-tab--frame-project-root frame)))

(defun tsort-tab--out-of-project-scope-p (buf &optional frame)
  "Return non-nil if BUF belongs outside FRAME's project scope."
  (when-let ((root (and tsort-tab-project-scope-on-switch
                        (tsort-tab--frame-project-root frame))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when-let ((path (or buffer-file-name default-directory)))
          (let* ((id (tsort-tab--buffer-id-existing buf))
                 (key (list root id buffer-file-name default-directory))
                 (cache tsort-tab--project-scope-filter-cache)
                 (cached (and (hash-table-p cache)
                              (gethash key cache :tsort-tab--missing))))
            (if (and (hash-table-p cache)
                     (not (eq cached :tsort-tab--missing)))
                cached
              (let ((result
                     (condition-case nil
                         (not (tsort-tab--path-in-directory-p path root))
                       (error nil))))
                (when (hash-table-p cache)
                  (puthash key result cache))
                result))))))))

(defun tsort-tab-hide-p (buf)
  "Return non-nil if BUF should be hidden."
  (if (not (buffer-live-p buf))
      t
    (with-current-buffer buf
      (let ((name (buffer-name buf)))
        (or (tsort-tab--hidden-buffer-name-p name)
            (tsort-tab--no-tab-buffer-p buf)
            (cl-some (lambda (f) (funcall f buf))
                     tsort-tab-hide-buffer-functions))))))

(defun tsort-tab--non-hidden-buffer-p (buf)
  "Return non-nil when BUF name does not start with a space."
  (and (buffer-live-p buf)
       (not (tsort-tab--hidden-buffer-name-p (buffer-name buf)))))

(defun tsort-tab--extra-non-hidden-buffers ()
  "Return non-hidden buffers not managed by `tsort-tab-visible-buffers'."
  (cl-remove-if
   (lambda (b)
     (or (memq (tsort-tab--buffer-id-existing b) tsort-tab--visible-buffer-ids)
         (not (tsort-tab--non-hidden-buffer-p b))
         (tsort-tab-hide-p b)))
   (buffer-list)))

(defun tsort-tab--kill-scope-buffers ()
  "Return buffers to be evaluated by kill commands."
  (tsort-tab--prune-dead-buffers)
  (let ((managed (copy-sequence (tsort-tab--display-buffers))))
    (if tsort-tab-kill-include-unmanaged-non-hidden-buffers
        (delete-dups
         (append managed
                 (tsort-tab--extra-non-hidden-buffers)))
      managed)))

(defun tsort-tab--buffer-in-project-root-p (buf root)
  "Return non-nil when BUF's `default-directory' is under ROOT."
  (tsort-tab-with-buffer buf
    (let ((dir default-directory))
      (and (stringp dir)
           (condition-case nil
               (tsort-tab--path-in-directory-p dir root)
             (error nil))))))

(defun tsort-tab--buffer-default-directory (buf)
  "Return BUF's normalized `default-directory', or nil if unavailable."
  (tsort-tab-with-buffer buf
    (let ((dir default-directory))
      (and (stringp dir)
           (tsort-tab--normalize-path dir t)))))

(defun tsort-tab--same-default-directory-p (buf dir)
  "Return non-nil when BUF's `default-directory' equals DIR."
  (let ((buf-dir (tsort-tab--buffer-default-directory buf)))
    (and buf-dir dir
         (string= buf-dir dir))))

;;; --- Core Logic ---

(defun tsort-tab--reorder-visible-list (&optional buf)
  "Move BUF forward in `tsort-tab-visible-buffers` based on frequency.
Uses stable reordering: only move forward if frequency is strictly higher."
  (when-let* ((target (or buf (tsort-tab--get-active-buffer)))
              (target-id (tsort-tab--buffer-id-existing target))
              (tail (memq target-id tsort-tab--visible-buffer-ids)))
    (let* ((freq (tsort-tab-get-freq target))
             (prefix (cl-ldiff tsort-tab--visible-buffer-ids tail))
             (suffix (cdr tail))
             (rev-prefix (nreverse prefix))
             (stay-behind nil))
        (while (and rev-prefix
                    (let ((prev-buf (tsort-tab--buffer-from-id (car rev-prefix))))
                      (and prev-buf
                           (< (tsort-tab-get-freq prev-buf) freq))))
          (push (pop rev-prefix) stay-behind))
      (when stay-behind
        (setq tsort-tab--visible-buffer-ids
              (nconc (nreverse rev-prefix)
                     (cons target-id (nconc stay-behind suffix))))
        (tsort-tab--sync-visible-buffers-var)))))

(defun tsort-tab--ensure-global-visible-buffer (buf)
  "Ensure BUF is present in the global visible buffer list when appropriate."
  (when (and (buffer-live-p buf)
             (not (tsort-tab--buffer-being-killed-p buf))
             (not (tsort-tab-hide-p buf)))
    (let ((id (tsort-tab--buffer-id buf)))
      (if (memq id tsort-tab--visible-buffer-ids)
        (tsort-tab--reorder-visible-list buf)
        (setq tsort-tab--visible-buffer-ids
              (append tsort-tab--visible-buffer-ids (list id)))
        (tsort-tab--sync-visible-buffers-var)))))

(defun tsort-tab--display-buffers (&optional frame)
  "Return buffers to display for FRAME."
  (let ((target-frame (or frame (selected-frame))))
    (let ((tsort-tab--project-scope-filter-cache
           (and (tsort-tab--project-scope-active-p target-frame)
                (or tsort-tab--project-scope-filter-cache
                    (make-hash-table :test #'equal)))))
      (cl-remove-if
       (lambda (buf)
         (or (not (buffer-live-p buf))
             (tsort-tab-hide-p buf)
             (tsort-tab--out-of-project-scope-p buf target-frame)))
       (tsort-tab--resolve-buffer-ids tsort-tab--visible-buffer-ids)))))

(defun tsort-tab--display-hide-p (buf &optional frame)
  "Return non-nil if BUF should be temporarily displayed for FRAME."
  (or (tsort-tab-hide-p buf)
      (tsort-tab--out-of-project-scope-p buf frame)))

(defun tsort-tab--suppress-active-tab-p (buf &optional frame)
  "Return non-nil if hidden active BUF should not be shown temporarily."
  (or (tsort-tab--no-tab-buffer-p buf)
      (and tsort-tab-project-scope-hide-active-outside-project
           (tsort-tab--out-of-project-scope-p buf frame))))

(defun tsort-tab--refresh-frame (frame)
  "Refresh tabs for FRAME without changing the global visible list."
  (when (frame-live-p frame)
    (let* ((active (tsort-tab--get-active-buffer frame))
           (hide-p (tsort-tab--display-hide-p active frame))
           (no-tab (and hide-p (tsort-tab--suppress-active-tab-p active frame))))
      (tsort-tab--refresh-tabs frame active no-tab)
      (force-mode-line-update))))

(defun tsort-tab--refresh-selected-frame ()
  "Refresh `tsort-tab' state for the selected frame."
  (tsort-tab--refresh-frame (selected-frame)))

(defun tsort-tab--sync-buffers (&optional frame)
  "Hook for updating visible buffers and frame tabs."
  (tsort-tab--prune-dead-buffers)
  (unless (minibufferp)
    (let* ((f (or frame (selected-frame)))
           (curr (tsort-tab--get-active-buffer f))
           (prev (tsort-tab--frame-state-get f :last-buffer)))
      (when (and (not (tsort-tab--buffer-being-killed-p curr))
                 (not (eq curr prev)))
        (tsort-tab--frame-state-put f :last-buffer curr)
        (let* ((project-scoped (tsort-tab--project-scope-active-p f))
               (hide-p (tsort-tab-hide-p curr))
               ;; project scope 下，作用域外的 buffer 视同 hide buffer：
               ;; 仅在激活时由 refresh-frame 临时显示，绝不并入全局可见列表，
               ;; 也不参与频率统计，避免污染其它 frame 与清除 scope 后泄漏。
               (out-of-scope (and project-scoped
                                  (not hide-p)
                                  (tsort-tab--out-of-project-scope-p curr f)))
               (c-vis (and (not hide-p) (not out-of-scope)))
               (c-no-tab (and hide-p (tsort-tab--suppress-active-tab-p curr f)))
               (c-hid (and hide-p (not c-no-tab)))
               (p-alive (and prev (buffer-live-p prev)))
               (prev-id (and p-alive (tsort-tab--buffer-id-existing prev)))
               (curr-id (and (buffer-live-p curr) (tsort-tab--buffer-id curr)))
               (tabs (frame-parameter f 'tabs)))
          (when (and p-alive prev-id (memq prev-id tsort-tab--visible-buffer-ids))
            (tsort-tab--on-leave prev))
          (when c-vis
            (tsort-tab-with-buffer curr (tsort-tab--on-enter)))
          (when p-alive
            (let* ((p-hide (tsort-tab-hide-p prev))
                   (p-vis (not p-hide))
                   (p-hid (and p-hide (not (tsort-tab--no-tab-buffer-p prev)))))
              (when (and (not project-scoped) (or p-vis p-hid))
                (if p-vis
                    (dolist (tab tabs)
                      (when (string= (cdr (assq 'name (cdr tab)))
                                     (buffer-name prev))
                        (setcar tab 'tab)))
                  (setq tabs (cl-delete-if
                              (lambda (tab) (string= (cdr (assq 'name (cdr tab)))
                                                (buffer-name prev)))
                         tabs))))))
          (if project-scoped
              (progn
                (when (and c-vis curr-id (not (memq curr-id tsort-tab--visible-buffer-ids)))
                  (setq tsort-tab--visible-buffer-ids
                        (append tsort-tab--visible-buffer-ids (list curr-id)))
                  (tsort-tab--sync-visible-buffers-var))
                (when c-vis
                  (tsort-tab--reorder-visible-list curr))
                (tsort-tab--refresh-frame f))
            (cond
             (c-vis
              (if (not (memq curr-id tsort-tab--visible-buffer-ids))
                  (progn
                    (setq tsort-tab--visible-buffer-ids
                          (append tsort-tab--visible-buffer-ids (list curr-id)))
                    (tsort-tab--sync-visible-buffers-var)
                    (set-frame-parameter f 'tabs (append tabs (list (tsort-tab--make-tab curr t)))))
                (tsort-tab--reorder-visible-list curr)
                (tsort-tab--refresh-tabs f curr nil)))
             (c-hid
              (set-frame-parameter f 'tabs (cons (tsort-tab--make-tab curr t) tabs)))
             (c-no-tab
              (set-frame-parameter f 'tabs tabs))))
          (force-mode-line-update))))))

(defun tsort-tab--on-kill-buffer ()
  "Cleanup killed buffer from all management lists."
  (let ((buf (current-buffer)))
    (when tsort-tab-mode
      (let ((name (buffer-name buf)))
        (push buf tsort-tab--buffers-being-killed)
        (tsort-tab--on-leave buf)
        (when-let ((id (tsort-tab--buffer-id-existing buf)))
          (setq tsort-tab--visible-buffer-ids
                (delq id tsort-tab--visible-buffer-ids))
          (remhash id tsort-tab--buffer-state-table))
        (tsort-tab--sync-visible-buffers-var)
        (dolist (frame (frame-list))
          (when (eq (tsort-tab--frame-state-get frame :last-buffer) buf)
            (tsort-tab--frame-state-put frame :last-buffer nil))
          (let ((active (tsort-tab--get-active-buffer frame)))
            (set-frame-parameter
             frame
             'tabs
             (cl-delete-if
              (lambda (tab)
                (let ((tab-buffer (cdr (assq 'tsort-tab-buffer (cdr tab)))))
                  (if tab-buffer
                      (eq tab-buffer buf)
                    (string= (cdr (assq 'name (cdr tab))) name))))
              (copy-sequence (frame-parameter frame 'tabs))))
            (unless (eq active buf)
              (tsort-tab--refresh-frame frame))))))))

;;; --- UI Rendering ---

(defun tsort-tab--make-tab (buffer active)
  "Create a tab-bar tab object for BUFFER."
  `(,(if active 'current-tab 'tab)
    (name . ,(buffer-name buffer)) (tsort-tab-buffer . ,buffer) (explicit-name)))

(defun tsort-tab--refresh-tabs (frame active magit)
  "Regenerate all tab objects for FRAME."
  (when (frame-live-p frame)
    (let* ((hide (and (not magit) (tsort-tab--display-hide-p active frame)))
           (display-buffers (tsort-tab--display-buffers frame))
           (render (if hide
                       (cons active display-buffers)
                     display-buffers))
           (items (mapcar (lambda (b) (tsort-tab--make-tab b (eq b active))) render)))
      (set-frame-parameter frame 'tabs items))))

(defun tsort-tab--auto-width-info (items cache)
  "Calculate widths for ITEMS and store in CACHE."
  (let ((comp nil)
        (uncomp nil)
        (non-w 0)
        (full-w 0)
        (with-p nil)
        (last nil))
    (dolist (item items)
      (let* ((data (nth 2 item))
             (face (and (stringp data) (get-text-property 0 'face data)))
             (is-tab
              (and (eq (nth 1 item) 'menu-item)
                   (stringp data)
                   (or (eq face 'tab-bar-tab)
                       (eq face 'tab-bar-tab-inactive)
                       (memq face tab-bar-auto-width-faces)))))
        (if is-tab
            (let ((w (string-pixel-width data)))
              (puthash item w cache)
              (if (memq face tab-bar-auto-width-faces)
                  (push item comp)
                (push item uncomp))
              (push (cons item last) with-p)
              (cl-incf full-w w))
          (unless (eq (nth 0 item) 'align-right)
            (let* ((lbl (cond
                         ((stringp item) item)
                         ((and (listp item) (stringp (nth 2 item)))
                          (nth 2 item))
                         (t "")))
                   (w (string-pixel-width lbl)))
              (puthash item w cache)
              (cl-incf non-w w))))
        (setq last item)))
    (list comp uncomp non-w full-w with-p)))

(defun tsort-tab--auto-width-compress (comp uncomp fw non-w cache)
  "Compress COMP tabs based on available space."
  (let* ((frame (selected-frame))
         (uw (cl-loop for i in uncomp sum (gethash i cache 0)))
         (cnt (length comp))
         (avail (- fw non-w uw))
         (w (if (> cnt 0) (/ avail cnt) 0))
         (total-w 0))
    (when tab-bar-auto-width-min
      (setq w (max w (if (window-system)
                         (tab-bar-auto-width-1 (car tab-bar-auto-width-min))
                       (nth 1 tab-bar-auto-width-min)))))
    (when tab-bar-auto-width-max
      (setq w (min w (if (window-system)
                         (tab-bar-auto-width-1 (car tab-bar-auto-width-max))
                       (nth 1 tab-bar-auto-width-max)))))
    (setq w (max 0 w))
    (dolist (i comp)
      (setf (nth 2 i)
            (let ((key (tsort-tab--auto-width-cache-key frame w (nth 2 i))))
              (or (tsort-tab--auto-width-cache-get key)
                  (tsort-tab--auto-width-cache-put
                   key
                   (let* ((n (nth 2 i))
                          (l (length n))
                          (c (get-text-property (1- l) 'close-tab n))
                          (pw (string-pixel-width n)))
                     (when (> pw w)
                       (let ((d1 (if c -2 -1))
                             (d2 (if c -1 nil)))
                         (while (and (> (string-pixel-width n) w)
                                     (> (length n) 0))
                           (if (<= (length n) (if c 2 1))
                               (setq n "")
                             (setq n (concat (substring n 0 d1)
                                             (and d2 (substring n d2))))))
                         (add-face-text-property (max 0 (- (length n) (if c 3 2)))
                                                 (max 0 (- (length n) (if c 1 0)))
                                                 'shadow
                                                 nil n)))
                     n)))))
      (let ((nw (string-pixel-width (nth 2 i))))
        (puthash i nw cache)
        (cl-incf total-w nw)))
    (+ total-w uw)))

(defun tsort-tab--prune-auto-width-cache ()
  "Prune the auto-width memoization table to its configured limit."
  (let ((limit tsort-tab-auto-width-cache-limit))
    (cond
     ((not (hash-table-p tab-bar--auto-width-hash))
      (setq tsort-tab--auto-width-cache-order nil))
     ((not (natnump limit))
      nil)
     (t
      (setq tsort-tab--auto-width-cache-order
            (cl-remove-if-not
             (lambda (key)
               (not (eq (gethash key tab-bar--auto-width-hash
                                  :tsort-tab--missing)
                        :tsort-tab--missing)))
             tsort-tab--auto-width-cache-order))
      (while (> (hash-table-count tab-bar--auto-width-hash) limit)
        (let ((oldest (car (last tsort-tab--auto-width-cache-order))))
          (if (not oldest)
              ;; Recover safely if external code or a stale .elc left the cache
              ;; table out of sync with our LRU order.
              (progn
                (clrhash tab-bar--auto-width-hash)
                (setq tsort-tab--auto-width-cache-order nil))
            (setq tsort-tab--auto-width-cache-order
                  (nbutlast tsort-tab--auto-width-cache-order))
            (remhash oldest tab-bar--auto-width-hash))))))))

(defun tsort-tab--auto-width-cache-count ()
  "Return current auto-width memoization entry count."
  (if (hash-table-p tab-bar--auto-width-hash)
      (hash-table-count tab-bar--auto-width-hash)
    0))

(defun tsort-tab--project-scope-watcher-count ()
  "Return installed `tsort-tab-project-scope-on-switch' watcher count."
  (cl-count #'tsort-tab--project-scope-option-watcher
            (get-variable-watchers 'tsort-tab-project-scope-on-switch)))

(defun tsort-tab--equal-including-properties (a b)
  "Return non-nil when A and B are equal, including text properties when possible."
  (if (fboundp 'equal-including-properties)
      (funcall (symbol-function 'equal-including-properties) a b)
    (equal a b)))

(defun tsort-tab--sxhash-equal-including-properties (object)
  "Return a hash compatible with `tsort-tab--equal-including-properties'."
  (cond
   ((fboundp 'sxhash-equal-including-properties)
    (funcall (symbol-function 'sxhash-equal-including-properties) object))
   ((fboundp 'sxhash-equal)
    (funcall (symbol-function 'sxhash-equal) object))
   (t
    (sxhash object))))

(defun tsort-tab--ensure-auto-width-hash ()
  "Ensure `tab-bar--auto-width-hash' is usable by tsort-tab."
  (unless tsort-tab--auto-width-hash-test-defined
    (define-hash-table-test
     'tsort-hash-test
     #'tsort-tab--equal-including-properties
     #'tsort-tab--sxhash-equal-including-properties)
    (setq tsort-tab--auto-width-hash-test-defined t))
  (unless (hash-table-p tab-bar--auto-width-hash)
    (setq tab-bar--auto-width-hash (make-hash-table :test 'tsort-hash-test))))

(defun tsort-tab--auto-width-cache-touch (key)
  "Mark KEY as the most recently used auto-width cache entry."
  (unless (and tsort-tab--auto-width-cache-order
               (tsort-tab--equal-including-properties
                key
                (car tsort-tab--auto-width-cache-order)))
    (setq tsort-tab--auto-width-cache-order
          (cons key
                (cl-delete key
                           tsort-tab--auto-width-cache-order
                           :test #'tsort-tab--equal-including-properties)))))

(defun tsort-tab--auto-width-cache-get (key)
  "Return cached auto-width value for KEY."
  (when (hash-table-p tab-bar--auto-width-hash)
    (let ((value (gethash key tab-bar--auto-width-hash :tsort-tab--missing)))
      (unless (eq value :tsort-tab--missing)
        (tsort-tab--auto-width-cache-touch key)
        value))))

(defun tsort-tab--auto-width-cache-put (key value)
  "Store VALUE in the auto-width cache for KEY and return VALUE."
  (tsort-tab--ensure-auto-width-hash)
  (puthash key value tab-bar--auto-width-hash)
  (tsort-tab--auto-width-cache-touch key)
  (tsort-tab--prune-auto-width-cache)
  value)

(defun tsort-tab--auto-width-cache-key (frame width label)
  "Build a stable memoization key for FRAME, WIDTH and LABEL.
The key avoids retaining frame objects and copies LABEL so it does not retain
the original tab object.  The cache is bounded by
`tsort-tab-auto-width-cache-limit'."
  (list (tsort-tab--frame-id frame)
        width
        (copy-sequence label)))

(defun tsort-tab-clear-caches ()
  "Clear `tsort-tab' runtime caches and dead references."
  (interactive)
  (tsort-tab--prune-dead-buffers)
  (tsort-tab--prune-dead-frame-state)
  (when (hash-table-p tab-bar--auto-width-hash)
    (clrhash tab-bar--auto-width-hash))
  (setq tsort-tab--auto-width-cache-order nil
        tsort-tab--buffer-resolution-cache nil
        tsort-tab--project-scope-filter-cache nil)
  (when (called-interactively-p 'interactive)
    (message "tsort-tab caches cleared")))

(defun tsort-tab-memory-report ()
  "Report the current `tsort-tab' memory-related state."
  (interactive)
  (tsort-tab--prune-dead-buffers)
  (tsort-tab--prune-dead-frame-state)
  (let ((frame-states 0)
        (scoped-frames 0))
    (maphash
     (lambda (_frame-id state)
       (cl-incf frame-states)
       (when (plist-get state :project-root)
         (cl-incf scoped-frames)))
     tsort-tab--frame-state-table)
    (message
     (concat
      "tsort-tab buffers=%d buffer-states=%d killing=%d frame-states=%d scoped-frames=%d "
      "auto-width-cache=%d auto-width-order=%d project-watchers=%d project-advice=%d emacs=%s")
     (length tsort-tab--visible-buffer-ids)
     (hash-table-count tsort-tab--buffer-state-table)
     (length tsort-tab--buffers-being-killed)
     frame-states
     scoped-frames
     (tsort-tab--auto-width-cache-count)
     (length tsort-tab--auto-width-cache-order)
     (tsort-tab--project-scope-watcher-count)
     (length tsort-tab--project-scope-advised-commands)
     (emacs-uptime))))

(defun tsort-tab-memory-stats ()
  "Return `tsort-tab' memory-related state as a plist."
  (tsort-tab--prune-dead-buffers)
  (tsort-tab--prune-dead-frame-state)
  (let ((frame-states 0)
        (scoped-frames 0))
    (maphash
     (lambda (_frame-id state)
       (cl-incf frame-states)
       (when (plist-get state :project-root)
         (cl-incf scoped-frames)))
     tsort-tab--frame-state-table)
    (list
     :visible-buffers (length tsort-tab--visible-buffer-ids)
     :buffer-states (hash-table-count tsort-tab--buffer-state-table)
     :buffers-being-killed (length tsort-tab--buffers-being-killed)
     :frame-states frame-states
     :scoped-frames scoped-frames
     :auto-width-cache (tsort-tab--auto-width-cache-count)
     :auto-width-cache-order (length tsort-tab--auto-width-cache-order)
     :project-scope-watchers (tsort-tab--project-scope-watcher-count)
     :project-scope-advice (length tsort-tab--project-scope-advised-commands)
     :uptime (emacs-uptime))))

(defun tsort-tab--advice-auto-width (_orig items)
  "Optimized auto-width engine with hash caching."
  (tsort-tab--ensure-auto-width-hash)
  (tsort-tab--prune-auto-width-cache)
  (let* ((w (frame-inner-width (selected-frame)))
         (cache (make-hash-table :test 'eq))
         (fw (- w 4))
         (info (tsort-tab--auto-width-info items cache))
         (comp (nth 0 info))
         (uncomp (nth 1 info))
         (non-w (nth 2 info))
         (full-w (nth 3 info))
         (with-p (nth 4 info))
         (res items)
         (tw (+ full-w non-w)))
    (when (> tw fw)
      (let ((cw (tsort-tab--auto-width-compress comp uncomp fw non-w cache)))
        (setq tw (+ cw non-w))
        (dolist (p with-p)
          (let* ((it (car p))
                 (prev (cdr p))
                 (data (nth 2 it))
                 (act
                  (and (stringp data)
                       (eq (get-text-property 0 'face data) 'tab-bar-tab))))
            (when (and (> tw fw) (not act))
              (cl-decf tw (gethash it cache 0))
              (setq res (delq it res))
              (when (and prev
                         (not (or (memq prev comp) (memq prev uncomp))))
                (cl-decf tw (gethash prev cache 0))
                (setq res (delq prev res))))))))
    (if (>= tw fw)
        res
      (let* ((fill (- fw tw))
             (item
              `(filler
                menu-item
                ,(propertize " "
                             'face
                             'tab-bar
                             'display
                             `(space :width (,fill)))
                ignore)))
        (if-let ((al (cl-find 'align-right res :key #'car)))
            (let (nl)
              (dolist (i res)
                (when (eq (car i) 'align-right)
                  (push item nl))
                (push i nl))
              (nreverse nl))
          (append res (list item)))))))

;;; --- Mode Definition ---

(defun tsort-tab-apply-theme (&rest _)
  "Update separator style based on theme."
  (when tsort-tab-mode
    (let ((fg (face-attribute 'tsort-tab-border-face :foreground nil t)))
      (setq tab-bar-separator
            (propertize "|"
                        'display '(space :width (1)) 'face
                        `(:background
                          ,(if (or (not fg) (eq fg 'unspecified))
                               (face-foreground 'shadow nil t)
                             fg)))))))

(defun tsort-tab--advice-close (orig &optional arg)
  "Intercept close and kill buffer."
  (interactive "P")
  (let* ((tabs (funcall tab-bar-tabs-function))
         (idx
          (cond
           ((integerp arg)
            (1- arg))
           ((and (null arg) (mouse-event-p last-nonmenu-event))
            (tab-bar--tab-index-by-mouse last-nonmenu-event))
           (t
            (tab-bar--tab-index arg))))
         (name
          (when-let ((tab (and idx (nth idx tabs))))
            (cdr (assq 'name tab))))
         (buf (or (when-let ((tab (and idx (nth idx tabs))))
                    (cdr (assq 'tsort-tab-buffer tab)))
                  (and name (get-buffer name)))))
    (funcall orig arg)
    (when (buffer-live-p buf)
      (kill-buffer buf))))

(defun tsort-tab--select-tab-buffer (tab)
  "Switch the selected window to TAB's associated buffer."
  (when-let ((buf (or (cdr (assq 'tsort-tab-buffer tab))
                      (when-let ((name (alist-get 'name tab)))
                        (get-buffer name)))))
    (when (and (buffer-live-p buf)
               (not (eq buf (window-buffer (selected-window))))
               (not (minibufferp)))
      (switch-to-buffer buf))))

(defun tsort-tab--select-tab-target (&optional tab-number)
  "Return the tab object targeted by TAB-NUMBER."
  (let* ((tabs (funcall tab-bar-tabs-function))
         (target-number
          (cond
           ((integerp tab-number) tab-number)
           ((and (null tab-number) (mouse-event-p last-nonmenu-event))
            (1+ (tab-bar--tab-index-by-mouse last-nonmenu-event)))
           (t
            tab-number)))
         (idx
          (cond
           ((integerp target-number)
            (if (< target-number 0)
                (+ (length tabs) target-number)
              (1- target-number)))
           ((null target-number)
            (tab-bar--current-tab-index tabs)))))
    (when (and idx (<= 0 idx) (< idx (length tabs)))
      (nth idx tabs))))

(defun tsort-tab--advice-select-tab (orig &optional tab-number)
  "Switch current window to the selected `tsort-tab' buffer."
  (let ((target (tsort-tab--select-tab-target tab-number)))
    (prog1 (funcall orig tab-number)
      (when target
        (tsort-tab--select-tab-buffer target)))))

(defun tsort-tab--apply-project-scope-after-switch (command args)
  "Update project scope after COMMAND returns with ARGS."
  (when (and tsort-tab-mode tsort-tab-project-scope-on-switch)
    (if-let ((root (or (tsort-tab--project-scope-root-from-args args)
                       (tsort-tab--project-scope-current-project-root
                        (tsort-tab--project-scope-prefer-workspace-p
                         command
                         args)))))
        (tsort-tab-set-project-scope root)
      (tsort-tab-clear-project-scope))))

(defun tsort-tab--advice-project-switch (&rest args)
  "Update project scope after a project switch command."
  (tsort-tab--apply-project-scope-after-switch nil args))

(defun tsort-tab--project-scope-advice-function (command)
  "Return the after-advice function installed for COMMAND."
  (or (cdr (assq command tsort-tab--project-scope-advice-functions))
      (let ((fn (lambda (&rest args)
                  (tsort-tab--apply-project-scope-after-switch command args))))
        (push (cons command fn) tsort-tab--project-scope-advice-functions)
        fn)))

(defun tsort-tab--project-scope-advice-installed-p (command)
  "Return non-nil when COMMAND still has its `tsort-tab' advice."
  (when-let ((fn (cdr (assq command tsort-tab--project-scope-advice-functions))))
    (advice-member-p fn command)))

(defun tsort-tab--project-scope-effective-commands (&optional commands)
  "Return project scope commands including known low-level switch helpers."
  (let (effective)
    (dolist (command (or commands tsort-tab-project-scope-commands))
      (when (symbolp command)
        (if (eq command 'projectile-switch-project)
            (push 'projectile-switch-project-by-name effective)
          (push command effective))))
    (delete-dups (nreverse effective))))

(defun tsort-tab--remove-project-scope-advice ()
  "Remove project scope advice from configured commands."
  (dolist (command tsort-tab--project-scope-advised-commands)
    (when-let ((fn (cdr (assq command tsort-tab--project-scope-advice-functions))))
      (advice-remove command fn)))
  (setq tsort-tab--project-scope-advised-commands nil
        tsort-tab--project-scope-advice-functions nil))

(defun tsort-tab--sync-project-scope-advice (enabled &optional commands)
  "Synchronize project scope advice for COMMANDS when ENABLED."
  (if enabled
      (let ((effective (tsort-tab--project-scope-effective-commands commands)))
        (dolist (command (copy-sequence tsort-tab--project-scope-advised-commands))
          (unless (memq command effective)
            (when-let ((fn (cdr (assq command tsort-tab--project-scope-advice-functions))))
              (advice-remove command fn))
            (setq tsort-tab--project-scope-advised-commands
                  (delq command tsort-tab--project-scope-advised-commands))
            (setq tsort-tab--project-scope-advice-functions
                  (assq-delete-all command tsort-tab--project-scope-advice-functions))))
        (dolist (command effective)
          (when (and (fboundp command)
                     (not (tsort-tab--project-scope-advice-installed-p command)))
            (advice-add command :after
                        (tsort-tab--project-scope-advice-function command)))
          (when (and (fboundp command)
                     (not (memq command tsort-tab--project-scope-advised-commands)))
            (push command tsort-tab--project-scope-advised-commands))))
    (tsort-tab--remove-project-scope-advice)))

(defun tsort-tab--project-scope-after-load (_file)
  "Retry project scope advice synchronization after a library is loaded."
  (when (and tsort-tab-mode
             tsort-tab--project-scope-option-applied)
    (tsort-tab--sync-project-scope-advice t)))

(defun tsort-tab--sync-project-scope-option (enabled &optional force)
  "Apply the project scope runtime option ENABLED."
  (let ((enabled-value (and enabled t)))
    (when (and tsort-tab-mode
               (or force
                   (not (eq enabled-value
                            tsort-tab--project-scope-option-applied))))
      (tsort-tab--sync-project-scope-advice enabled-value)
      (setq tsort-tab--project-scope-option-applied enabled-value)
      (let ((tsort-tab-project-scope-on-switch enabled-value))
        (dolist (frame (frame-list))
          (tsort-tab--refresh-frame frame))))))

(defun tsort-tab--project-scope-option-watcher (_symbol newval operation _where)
  "Synchronize project scope behavior after runtime option changes."
  (when (memq operation '(set let unlet))
    (tsort-tab--sync-project-scope-option newval)))

(defun tsort-tab--project-scope-commands-watcher (_symbol newval operation _where)
  "Synchronize project scope advice after command list changes."
  (when (and (memq operation '(set let unlet))
             tsort-tab-mode
             tsort-tab--project-scope-option-applied)
    (tsort-tab--sync-project-scope-advice t newval)))

(defun tsort-tab--project-scope-commands-watcher-count ()
  "Return installed `tsort-tab-project-scope-commands' watcher count."
  (cl-count #'tsort-tab--project-scope-commands-watcher
            (get-variable-watchers 'tsort-tab-project-scope-commands)))

(defun tsort-tab--project-scope-after-load-hook-count ()
  "Return installed `tsort-tab' after-load hook count."
  (cl-count #'tsort-tab--project-scope-after-load after-load-functions))

(defun tsort-tab--install-project-scope-option-watcher ()
  "Install watcher for runtime project scope option changes."
  (unless (> (tsort-tab--project-scope-watcher-count) 0)
    (add-variable-watcher
     'tsort-tab-project-scope-on-switch
     #'tsort-tab--project-scope-option-watcher))
  (setq tsort-tab--project-scope-option-watcher-active t))

(defun tsort-tab--install-project-scope-commands-watcher ()
  "Install watcher for project scope command list changes."
  (unless (> (tsort-tab--project-scope-commands-watcher-count) 0)
    (add-variable-watcher
     'tsort-tab-project-scope-commands
     #'tsort-tab--project-scope-commands-watcher))
  (setq tsort-tab--project-scope-commands-watcher-active t))

(defun tsort-tab--install-project-scope-after-load-hook ()
  "Install hook to retry project scope advice after packages load."
  (unless (> (tsort-tab--project-scope-after-load-hook-count) 0)
    (add-hook 'after-load-functions #'tsort-tab--project-scope-after-load))
  (setq tsort-tab--project-scope-after-load-hook-active t))

(defun tsort-tab--remove-project-scope-option-watcher ()
  "Remove watcher for runtime project scope option changes."
  (while (> (tsort-tab--project-scope-watcher-count) 0)
    (remove-variable-watcher
     'tsort-tab-project-scope-on-switch
     #'tsort-tab--project-scope-option-watcher))
  (setq tsort-tab--project-scope-option-watcher-active nil))

(defun tsort-tab--remove-project-scope-commands-watcher ()
  "Remove watcher for project scope command list changes."
  (while (> (tsort-tab--project-scope-commands-watcher-count) 0)
    (remove-variable-watcher
     'tsort-tab-project-scope-commands
     #'tsort-tab--project-scope-commands-watcher))
  (setq tsort-tab--project-scope-commands-watcher-active nil))

(defun tsort-tab--remove-project-scope-after-load-hook ()
  "Remove project scope after-load retry hook."
  (while (> (tsort-tab--project-scope-after-load-hook-count) 0)
    (remove-hook 'after-load-functions #'tsort-tab--project-scope-after-load))
  (setq tsort-tab--project-scope-after-load-hook-active nil))

(defun tsort-tab-set-project-scope (&optional project-or-root frame)
  "Scope `tsort-tab' in FRAME to PROJECT-OR-ROOT.
PROJECT-OR-ROOT can be a project instance or a directory name.  When omitted,
use the project for `default-directory'.  This function is intended for project
or workspace commands that do not go through `project-switch-project'."
  (interactive)
  (let* ((target-frame (or frame (selected-frame)))
         (project (or project-or-root (project-current t)))
         (root (tsort-tab--normalize-project-root project)))
    (setq tsort-tab--project-scope-filter-cache nil)
    (tsort-tab--frame-state-put target-frame :project-root root)
    (tsort-tab--ensure-global-visible-buffer
     (tsort-tab--get-active-buffer target-frame))
    (when tsort-tab-mode
      (tsort-tab--refresh-frame target-frame))
    root))

(defun tsort-tab-clear-project-scope (&optional frame)
  "Clear the frame-local project scope for FRAME."
  (interactive)
  (let ((target-frame (or frame (selected-frame))))
    (setq tsort-tab--project-scope-filter-cache nil)
    (tsort-tab--frame-state-put target-frame :project-root nil)
    (when tsort-tab-mode
      (tsort-tab--refresh-frame target-frame))))

(defun tsort-tab--turn-on ()
  "Enable tsort-tab logic."
  (unless tsort-tab--enabled
    (setq tsort-tab--enabled t)
    (setq
     tsort-tab--orig-separator tab-bar-separator
     tsort-tab--orig-new-button (tsort-tab--tab-bar-new-button-show)
     tsort-tab--orig-auto-width tab-bar-auto-width
     tsort-tab--orig-tab-bar-mode (bound-and-true-p tab-bar-mode)))
  (dolist (f (frame-list))
    (tsort-tab--save-frame-tabs-state f))
  (setq
   tab-bar-auto-width t)
  (tsort-tab--set-tab-bar-new-button-show nil)
  (setq tsort-tab--visible-buffer-ids nil)
  (dolist (buf (buffer-list))
    (unless (tsort-tab-hide-p buf)
      (push (tsort-tab--buffer-id buf) tsort-tab--visible-buffer-ids)))
  (setq tsort-tab--visible-buffer-ids (nreverse tsort-tab--visible-buffer-ids))
  (tsort-tab--sync-visible-buffers-var)
  (tsort-tab-with-buffer (tsort-tab--get-active-buffer)
    (tsort-tab--on-enter))
  (unless tsort-tab--idle-reward-timer
    (setq tsort-tab--idle-reward-timer
          (run-at-time t
                       (tsort-tab--positive-number tsort-tab-idle-threshold 1)
                       #'tsort-tab--idle-reward-tick)))
  (add-hook 'kill-buffer-hook #'tsort-tab--on-kill-buffer)
  (add-hook 'buffer-list-update-hook #'tsort-tab--sync-buffers)
  (add-hook 'delete-frame-functions #'tsort-tab--forget-frame-state)
  (add-hook 'after-make-frame-functions #'tsort-tab--on-frame-created)
  (add-hook 'enable-theme-functions #'tsort-tab-apply-theme)
  (tsort-tab--advice-add-once
   'tab-bar-auto-width :around #'tsort-tab--advice-auto-width)
  (tsort-tab--advice-add-once
   'tab-bar-close-tab :around #'tsort-tab--advice-close)
  (tsort-tab--advice-add-once
   'tab-bar-select-tab :around #'tsort-tab--advice-select-tab)
  (tsort-tab--install-project-scope-option-watcher)
  (tsort-tab--install-project-scope-commands-watcher)
  (tsort-tab--install-project-scope-after-load-hook)
  (tsort-tab--sync-project-scope-option tsort-tab-project-scope-on-switch t)
  (tsort-tab-apply-theme)
  (tab-bar-mode 1))

(defun tsort-tab--turn-off ()
  "Disable tsort-tab logic."
  (remove-hook 'buffer-list-update-hook #'tsort-tab--sync-buffers)
  (remove-hook 'kill-buffer-hook #'tsort-tab--on-kill-buffer)
  (remove-hook 'delete-frame-functions #'tsort-tab--forget-frame-state)
  (remove-hook 'after-make-frame-functions #'tsort-tab--on-frame-created)
  (remove-hook 'enable-theme-functions #'tsort-tab-apply-theme)
  (advice-remove 'tab-bar-auto-width #'tsort-tab--advice-auto-width)
  (advice-remove 'tab-bar-close-tab #'tsort-tab--advice-close)
  (advice-remove 'tab-bar-select-tab #'tsort-tab--advice-select-tab)
  (tsort-tab--remove-project-scope-option-watcher)
  (tsort-tab--remove-project-scope-commands-watcher)
  (tsort-tab--remove-project-scope-after-load-hook)
  (tsort-tab--remove-project-scope-advice)
  (setq
   tab-bar-separator tsort-tab--orig-separator
   tab-bar-auto-width tsort-tab--orig-auto-width)
  (tsort-tab--set-tab-bar-new-button-show tsort-tab--orig-new-button)
  (dolist (f (frame-list))
    (when (tsort-tab--frame-state-get f :orig-tabs-saved)
      (set-frame-parameter f 'tabs (tsort-tab--frame-state-get f :orig-tabs)))
    (tsort-tab--frame-state-clear f))
  (when tsort-tab--idle-reward-timer
    (cancel-timer tsort-tab--idle-reward-timer)
    (setq tsort-tab--idle-reward-timer nil))
  (setq tsort-tab-visible-buffers nil
        tsort-tab--visible-buffer-ids nil
        tsort-tab--buffers-being-killed nil)
  (setq tsort-tab--project-scope-option-applied :tsort-tab--unset)
  (clrhash tsort-tab--buffer-state-table)
  (clrhash tsort-tab--frame-state-table)
  (when (hash-table-p tab-bar--auto-width-hash)
    (clrhash tab-bar--auto-width-hash))
  (setq tsort-tab--auto-width-cache-order nil
        tsort-tab--buffer-resolution-cache nil
        tsort-tab--project-scope-filter-cache nil)
  (setq tsort-tab--enabled nil)
  (unless tsort-tab--orig-tab-bar-mode
    (tab-bar-mode -1)))

;;;###autoload
(define-minor-mode tsort-tab-mode
  "Highly optimized, frequency-sorted tab-bar manager."
  :global t
  :group 'tsort-tab
  :require 'tsort-tab
  :keymap tsort-tab-mode-map
  (if tsort-tab-mode
      (tsort-tab--turn-on)
    (tsort-tab--turn-off)))

;;; --- Interactive Commands ---

;;;###autoload
(defun tsort-tab-select-tab ()
  "Select a buffer from the current `tsort-tab' display list."
  (interactive)
  (let* ((names (mapcar #'buffer-name (tsort-tab--display-buffers)))
         (sel (completing-read "Select tab: " names nil t)))
    (when sel
      (switch-to-buffer sel))))

;;;###autoload
(defun tsort-tab-select-tab-by-index (idx)
  "Jump to the buffer at IDX (1-based)."
  (interactive "p")
  (let* ((f (selected-frame))
         (act (tsort-tab--get-active-buffer f))
         (hid (and (not (tsort-tab--suppress-active-tab-p act f))
                   (tsort-tab--display-hide-p act f)))
         (display-buffers (tsort-tab--display-buffers f))
         (lst
          (if hid
              (cons act display-buffers)
            display-buffers))
         (target (and (integerp idx)
                      (> idx 0)
                      (nth (1- idx) lst))))
    (if (buffer-live-p target)
        (switch-to-buffer target)
      (message "Index %S out of range" idx))))

;;;###autoload
(defun tsort-tab-kill-other-buffers ()
  "Kill all visible buffers except the current one."
  (interactive)
  (let* ((curr (current-buffer))
         (targets
          (cl-remove-if (lambda (b) (eq b curr))
                        (tsort-tab--kill-scope-buffers))))
    (dolist (b targets)
      (kill-buffer b))
    (message "Killed %d other buffers" (length targets))))

;;;###autoload
(defun tsort-tab-kill-same-extension-buffers ()
  "Kill buffers with the same extension as the current one."
  (interactive)
  (let* ((curr (current-buffer))
         (ext (file-name-extension (buffer-name curr)))
         (targets
          (cl-remove-if-not
           (lambda (b)
             (and (not (eq b curr))
                  (equal (file-name-extension (buffer-name b)) ext)))
           (tsort-tab--display-buffers))))
    (dolist (b targets)
      (kill-buffer b))
    (message "Killed %d buffers %s"
             (length targets)
             (if ext
                 (format "with .%s extension" ext)
               "without extension"))))

;;;###autoload
(defun tsort-tab-kill-other-project-buffers ()
  "Kill buffers outside the current buffer's project or directory context."
  (interactive)
  (if-let* ((pr (ignore-errors (project-current)))
            (root (tsort-tab--project-root-from-object pr)))
      (let* ((curr (current-buffer))
             (scope (tsort-tab--kill-scope-buffers))
             (targets
              (cl-remove-if
               (lambda (b)
                 (or (eq b curr)
                     (tsort-tab--buffer-in-project-root-p b root)))
               scope)))
        (dolist (b targets)
          (kill-buffer b))
        (message "Killed %d buffers outside project %s"
                 (length targets)
                 (project-root pr)))
    (let* ((curr (current-buffer))
           (curr-dir (tsort-tab--buffer-default-directory curr))
           (targets
            (cl-remove-if
             (lambda (b)
               (or (eq b curr)
                   (tsort-tab--same-default-directory-p b curr-dir)))
             (tsort-tab--kill-scope-buffers))))
      (dolist (b targets)
        (kill-buffer b))
      (message "Killed %d buffers outside %s"
               (length targets)
               (or curr-dir default-directory)))))

(define-obsolete-function-alias
  'tsort-tab-kill-non-project-buffers
  'tsort-tab-kill-other-project-buffers
  "0.3.0")

;;;###autoload
(defun tsort-tab-kill-project-buffers ()
  "Kill buffers in the current buffer's project or directory context."
  (interactive)
  (if-let* ((pr (ignore-errors (project-current)))
            (root (tsort-tab--project-root-from-object pr)))
      (let* ((targets
              (cl-remove-if-not
               (lambda (b) (tsort-tab--buffer-in-project-root-p b root))
               (tsort-tab--kill-scope-buffers))))
        (dolist (b targets)
          (kill-buffer b))
        (message "Killed %d project buffers: %s"
                 (length targets)
                 (project-root pr)))
    (let* ((curr-dir (tsort-tab--buffer-default-directory (current-buffer)))
           (targets
            (cl-remove-if-not
             (lambda (b) (tsort-tab--same-default-directory-p b curr-dir))
             (tsort-tab--kill-scope-buffers))))
      (dolist (b targets)
        (kill-buffer b))
      (message "Killed %d buffers in %s"
               (length targets)
               (or curr-dir default-directory)))))

;;;###autoload
(defun tsort-tab-kill-unmanaged-non-hidden-buffers ()
  "Kill non-hidden buffers not managed by `tsort-tab-visible-buffers'."
  (interactive)
  (let ((targets (tsort-tab--extra-non-hidden-buffers)))
    (dolist (b targets)
      (kill-buffer b))
    (message "Killed %d unmanaged non-hidden buffers" (length targets))))

(provide 'tsort-tab)
;;; tsort-tab.el ends here
