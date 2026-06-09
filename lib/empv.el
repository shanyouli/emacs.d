;;; empv.el --- A multimedia player/manager, YouTube interface -*- lexical-binding: t; -*-
;; Copyright (C) 2022-2026  Isa Mert Gurbuz
;; Author: Isa Mert Gurbuz <isamertgurbuz@gmail.com>
;; Version: 6.2.0
;; Homepage: https://github.com/isamert/empv.el
;; License: GPL-3.0-or-later
;; Package-Requires: ((emacs "28.1") (compat "29.1.4.4"))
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
;; An Emacs media player, based on mpv.  More precisely this package
;; provides somewhat comprehensive interface to mpv with bunch of
;; convenient functionality like local music/video library
;; manager etc.
;; Lots of interactive functions are at your disposal.  To view the
;; most essential ones, type `M-x describe-keymap empv-map`.  It is
;; advised that you bind this keymap to a key for convenience.
;; Additionally, empv has versatile customization options.  For an
;; overview of all customization options, do `M-x customize-group
;; empv`.
;;; Code:
(require 'seq)
(require 'map)
(require 'json)
(require 'cl-lib)
(require 'dired nil t)
(require 'let-alist)
(require 'transient nil t)
(eval-when-compile
  (require 'subr-x))
;;;; Development
;; * mpv
;;
;; - https://github.com/mpv-player/mpv/blob/master/DOCS/man/input.rst
;;
;; * Testing
;;
;; There are tests, a few...  In the comments of some functions.  You
;; can use `doctest' package to run them.  Not very useful tests
;; though.
;;;; Customization
(defgroup empv nil
  "A media player for Emacs."
  :group 'multimedia)
(defface empv-playlist-current-face
  '((t :weight bold :foreground "green"))
  "Default face used for currently playing row in playlist buffer." :group 'empv)
(defcustom empv-socket-file (format "%sempv-socket" (temporary-file-directory))
  "Socket file path."
  :type 'string :group 'empv)
(defcustom empv-mpv-binary "mpv"
  "MPV binary path."
  :type 'string :group 'empv)
(defcustom empv-mpv-args `("--vid=no" "--no-terminal" "--idle" ,(concat "--input-ipc-server=" empv-socket-file))
  "Args used while starting mpv.
This should contain --input-ipc-server=`empv-socket-file', also
--idle is recommended for keeping your state."
  :type '(repeat (string :tag "Command line option")) :group 'empv)
(defconst empv--mpv-ipc-arg-prefix "--input-ipc-server="
  "Prefix for the mpv IPC socket command-line argument.")
(defcustom empv-display-events t
  "Wheter to show events at the bottom of the screen.
Events may include track changes, volume changes etc."
  :type 'boolean :group 'empv)
(defcustom empv-audio-dir (or (getenv "XDG_MUSIC_DIR") "~/Music")
  "The directory (or list of directories) that you keep your music in."
  :type '(choice (directory :tag "Audio directory")
                 (repeat (directory :tag "Audio directory"))) :group 'empv)
(defcustom empv-video-dir (or (getenv "XDG_VIDEOS_DIR") "~/Videos")
  "The directory (or list of directories) that you keep your videos in."
  :type '(choice (directory :tag "Video directory")
                 (repeat (directory :tag "Video directory"))) :group 'empv)
(defcustom empv-playlist-dir (or (getenv "XDG_MUSIC_DIR") "~/Music")
  "The directory that you keep your playlists in."
  :type 'directory :group 'empv)
(defcustom empv-video-file-extensions '("mkv" "mp4" "avi" "mov")
  "List of video file extensions."
  :type '(repeat (string :tag "Extension")) :group 'empv)
(defcustom empv-audio-file-extensions '("mp3" "ogg" "wav" "m4a" "flac" "aac")
  "List of audio file extensions."
  :type '(repeat (string :tag "Extension")) :group 'empv)
(defcustom empv-max-directory-search-depth 6
  "Max depth while searching in directories."
  :type 'number :group 'empv)
(defvar empv--playable-extensions-cache (make-hash-table :test 'eq)
  "Cache for playable extension lists keyed by playlist inclusion flag.")
(defcustom empv-file-scan-cache-ttl 30
  "TTL (seconds) for local media file scan cache.
Set to 0 or nil to disable caching."
  :type '(choice (const :tag "Disabled" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-file-scan-cache-hot-threshold 500
  "File count threshold treated as hot directory for scan cache TTL."
  :type '(choice (const :tag "Disable hot/cold split" nil)
                 (integer :tag "File count threshold")) :group 'empv)
(defcustom empv-file-scan-cache-ttl-hot 120
  "TTL (seconds) used when matched file count reaches hot threshold."
  :type 'number :group 'empv)
(defcustom empv-file-scan-cache-ttl-cold 20
  "TTL (seconds) used when matched file count is below hot threshold."
  :type 'number :group 'empv)
(defcustom empv-file-scan-progress-step 100
  "How many scanned directories between progress updates.
Set to 0 or nil to disable scan progress messages."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Directory interval")) :group 'empv)
(defcustom empv-file-scan-progress-min-interval 0.25
  "Minimum seconds between scan progress messages."
  :type 'number :group 'empv)
(defcustom empv-file-scan-yield-step 50
  "How many scanned directories between yielding to Emacs.
Set to 0 or nil to disable yielding during synchronous scans."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Directory interval")) :group 'empv)
(defcustom empv-file-scan-max-directories nil
  "Maximum directories to scan in one synchronous file scan.
nil means no limit."
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Directories")) :group 'empv)
(defcustom empv-base-directory nil
  "Base directory.
Functions that shows directory-selection-prompts starts in this
directory.  nil means starting in `default-directory'."
  :type '(choice directory (const :tag "Default Directory" nil)) :group 'empv)
(defcustom empv-log-events-to-file nil
  "Log all events to given file.
Supply a path to enable logging.  nil means no logging."
  :type '(choice file (const :tag "No Logging" nil)) :group 'empv)
(defcustom empv-log-events-flush-delay 1.0
  "Idle delay before flushing event logs to `empv-log-events-to-file'.
Set to nil to write each event immediately."
  :type '(choice (const :tag "Write immediately" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-action-handler
  'read-multiple-choice
  "Action handler style.
When you select a media to play, you're presented with some
options like: \"Play\", \"Enqueue\" etc. This customization
determines which function is used to show you these actions."
  :type '(choice (const :tag "completing-read" completing-read)
                 (const :tag "read-multiple-choice" read-multiple-choice)) :group 'empv)
(defcustom empv-init-hook
  '()
  "Functions to run after mpv process is started."
  :type 'hook :group 'empv)
(defcustom empv-volume-step
  5
  "Step percentage used in empv-volume-{up,down}."
  :type 'number :group 'empv)
(defcustom empv-log-prefix
  "empv :: "
  "Prefix that is shown in the logs."
  :type 'string :group 'empv)
(defcustom empv-sync-command-timeout 5.0
  "Default timeout (seconds) for `empv--send-command-sync'."
  :type 'number :group 'empv)
(defcustom empv-command-callback-timeout 5.0
  "Timeout in seconds for one-shot asynchronous mpv command callbacks.
Set to nil to keep callbacks until mpv responds."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-resume-state-sync-timeout 0.25
  "Per-property timeout used by synchronous resume-state capture.
This bounds `kill-emacs-hook' and `empv-exit' stalls when mpv IPC is
slow or unavailable."
  :type 'number :group 'empv)
(defcustom empv-resume-state-stop-save-delay 1.0
  "Idle delay before saving resume state after player becomes stopped.
This coalesces transient stopped states during long-running playback."
  :type 'number :group 'empv)
(defcustom empv-defer-state-hooks t
  "When non-nil, run empv state/title hooks from idle timers.
This keeps mpv IPC filters from running user hook code inline."
  :type 'boolean :group 'empv)
(defcustom empv-metadata-change-coalesce-delay 0.15
  "Idle delay used to coalesce bursty mpv metadata change events."
  :type 'number :group 'empv)
(defcustom empv-metadata-display-min-interval 1.0
  "Minimum seconds between automatic metadata display/log events.
Set to nil to display every metadata event."
  :type '(choice (const :tag "Display every event" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-ipc-filter-max-lines 200
  "Maximum mpv IPC messages processed in one filter batch.
This prevents a large wake-up backlog from monopolizing the Emacs
main thread."
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Messages")) :group 'empv)
(defcustom empv-ipc-filter-max-duration 0.02
  "Maximum seconds spent processing one mpv IPC filter batch.
Set to nil to disable the time budget."
  :type '(choice (const :tag "Unlimited" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-ipc-filter-continuation-delay 0.01
  "Delay before continuing a deferred mpv IPC filter batch."
  :type 'number :group 'empv)
(defcustom empv-ipc-filter-large-line-threshold 262144
  "IPC line size treated as large and processed alone.
Large mpv responses, especially full playlist JSON, cannot be parsed
incrementally.  This threshold keeps such responses from being combined
with other IPC work in a single filter drain."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Bytes")) :group 'empv)
(defcustom empv-ipc-filter-defer-large-lines t
  "When non-nil, parse large IPC lines from an idle timer.
This lets process filters return before parsing a large JSON response."
  :type 'boolean :group 'empv)
(defcustom empv-display-current-format
  "[#{state}#{item-loop-indicator}, #{time-pos} of #{duration} (#{percent-pos}%), #{playlist-pos}/#{playlist-count}#{playlist-loop-indicator}#{volume}#{speed}] #{title} #{chapter}"
  "Format of the message displayed when `empv-display-current' is called.
This is a string representing the format or this can be an alist
from file format to format string, like:
    \\='((\"hls\" . \"#{state} #{title} ...\")
      (\"mp3\" . \"#{state} #{title} ...\")
      ;; Multiple formats can be defined like this:
      (\"mkv,mp4\" . \"#{state} #{title} ...\")
      ;; Catch-all case:
      (t . \"#{state} #{title} ...\"))
So that you can use different formats for different file types.
Here are the template strings that you can utilize in the format
string:
- #{title} - Shows the title of the current media.
- #{chapter} - Shows the current chapter of the media file being
  played.
- #{state} - Shows one one of the following: Playing, Paused, Buffered...
- #{time-pos} - Shows the current time of the media being played in
  MM:SS format.
- #{duration} - Shows the total duration of the current media in MM:SS
  format.
- #{percent-pos} - Shows the total completed percentage of the current
  media.
- #{playlist-pos} - Shows the current media's position in the playlist.
- #{playlist-count} - Shows the total item count in the current playlist.
- #{item-loop-indicator} - Shows ↻ if the current file is on loop.
- #{playlist-loop-indicator} - Shows ↻ if the current playlist is on loop.
- #{volume} - Shows the current volume level in percentage, if it's
  different from 100%.
- #{speed} - Shows the current playback speed, if it's different from 1.0."
  :type '(choice (string :tag "Template format for all file types")
                 (alist :key-type (string :tag "File format (like hls, mp3, mpv etc.)")
                        :value-type (string :tag "Template format"))) :group 'empv)
(defcustom empv-display-current-format-compact
  "[#{state} #{time-pos}/#{duration} #{playlist-pos}/#{playlist-count}#{volume}#{speed}] #{title}"
  "Compact message template used by `empv-display-current-compact'."
  :type 'string :group 'empv)
(defcustom empv-media-title-changed-hook '()
  "Functions to run when current media title is changed.
Functions are called with one argument, the value of
`empv-media-title'."
  :type 'hook :group 'empv :version "5.1.0")
(defcustom empv-player-state-changed-hook '()
  "Functions to run when current media player state is changed.
Functions are called with one argument, the value of
`empv-player-state'."
  :type 'hook :group 'empv :version "5.1.0")
(defcustom empv-playlist-metadata-db-file
  (expand-file-name "empv/playlist-metadata.sqlite" user-emacs-directory)
  "SQLite cache file used for playlist ffprobe metadata.
Cache key is normalized full file path."
  :type 'file :group 'empv)
(defcustom empv-playlist-metadata-db-retention-days nil
  "Optional retention days for sqlite metadata cache rows.
When non-nil, rows older than this are removed during
`empv-playlist-metadata-db-update'."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Days")) :group 'empv)
(defcustom empv-resume-state-file
  (expand-file-name "empv/resume-state.json" user-emacs-directory)
  "State file used by `empv-resume' to restore previous session."
  :type 'file :group 'empv)
(defcustom empv-playlist-columns '(id title artist album filename duration track)
  "Columns shown in `*empv-playlist*' buffer, in display order.
Available columns are: id, title, artist, album, filename, duration, track."
  :type '(repeat
          (choice (const :tag "ID" id)
                  (const :tag "Title" title)
                  (const :tag "Artist" artist)
                  (const :tag "Album" album)
                  (const :tag "Filename" filename)
                  (const :tag "Duration" duration)
                  (const :tag "Track" track))) :group 'empv)
(defcustom empv-playlist-header-items
  '(status progress total-duration volume scan-progress)
  "Header fields shown in `*empv-playlist*' summary line.
When this is nil, use tabulated-list-mode default header line."
  :type '(choice
          (const :tag "Use tabulated-list default header" nil)
          (repeat
           (choice (const :tag "Playback status" status)
                   (const :tag "Current progress" progress)
                   (const :tag "Total playlist duration" total-duration)
                   (const :tag "Volume" volume)
                   (const :tag "Known duration ratio" known-duration)
                   (const :tag "Metadata scan progress" scan-progress)))) :group 'empv)
(defcustom empv-playlist-header-prefixes
  '((status . ("Play" "Pause" "Stop"))
    (progress . "Progress")
    (total-duration . "Total")
    (volume . ("Volu" "Mute"))
    (known-duration . "Known duration")
    (scan-progress . "Scan"))
  "Prefix labels used in playlist header summary."
  :type '(alist :key-type (choice (const status)
                                  (const progress)
                                  (const total-duration)
                                  (const volume)
                                  (const known-duration)
                                  (const scan-progress))
                :value-type (choice (string :tag "Fixed prefix")
                                    (list :tag "Play/Pause/Stop prefix"
                                          (string :tag "Play")
                                          (string :tag "Pause")
                                          (string :tag "Stop"))
                                    (list :tag "Normal/Mute prefix"
                                          (string :tag "Normal")
                                          (string :tag "Mute")))) :group 'empv)
(defcustom empv-playlist-header-playback-mode-labels
  '((normal . "N")
    (shuffle . "R")
    (single-loop . "S")
    (playlist-loop . "P"))
  "Display labels for basic playback mode flags in playlist header.
Combined modes are built dynamically from these base labels."
  :type '(alist :key-type (choice (const normal)
                                  (const shuffle)
                                  (const single-loop)
                                  (const playlist-loop))
                :value-type (string :tag "Label")) :group 'empv)
(defcustom empv-playlist-current-line-face 'empv-playlist-current-face
  "Face used to highlight currently playing row in `*empv-playlist*'."
  :type 'face :group 'empv)
(defcustom empv-playlist-current-prefix "▶ "
  "Prefix inserted before first column of current playing row.
Set to nil to disable."
  :type '(choice (string :tag "Prefix") (const :tag "No prefix" nil)) :group 'empv)
(defcustom empv-playlist-sort-sync-to-mpv 'ask
  "How `empv-playlist-sort-interactive' syncs sorted order to mpv.
- t: always sync to mpv without asking.
- nil: follow ASK-SYNC argument.
- ask: default ASK-SYNC to t (ask by default)."
  :type '(choice (const :tag "Always sync" t)
                 (const :tag "Follow ASK-SYNC" nil)
                 (const :tag "Ask by default" ask)) :group 'empv)
(defcustom empv-playlist-sort-sync-large-threshold 300
  "Skip syncing sorted order to mpv when playlist size reaches this threshold.
Set to nil or <= 0 to disable this safeguard."
  :type '(choice (integer :tag "Item threshold")
                 (const :tag "Disable safeguard" nil)) :group 'empv)
(defcustom empv-playlist-sort-large-threshold 5000
  "Ask before local sorting when playlist size reaches this threshold.
Set to nil or <= 0 to disable this safeguard."
  :type '(choice (integer :tag "Item threshold")
                 (const :tag "Disable safeguard" nil)) :group 'empv)
(defcustom empv-playlist-sort-sync-yield-step 50
  "How many playlist move commands to send before yielding to Emacs."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Move count")) :group 'empv)
(defcustom empv-playlist-runtime-refresh-delay 0.2
  "Runtime refresh delay (seconds) for normal playlist sizes."
  :type 'number :group 'empv)
(defcustom empv-playlist-runtime-refresh-delay-large 0.6
  "Runtime refresh delay (seconds) for large playlists."
  :type 'number :group 'empv)
(defcustom empv-playlist-runtime-refresh-large-threshold 1000
  "Playlist size threshold considered as large for runtime refresh."
  :type 'integer :group 'empv)
(defcustom empv-playlist-row-refresh-enabled t
  "Whether runtime updates should try in-place row refresh first.
When nil, runtime updates always fallback to deferred full refresh."
  :type 'boolean :group 'empv)
(defcustom empv-playlist-ffprobe-max-workers 1
  "Maximum concurrent ffprobe workers for playlist metadata fetch."
  :type 'integer :group 'empv)
(defcustom empv-playlist-fetch-cache-batch-size 50
  "Maximum metadata cache jobs handled on the main thread in one batch."
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Jobs")) :group 'empv)
(defcustom empv-playlist-fetch-cache-batch-duration 0.03
  "Maximum seconds spent on metadata cache scheduling in one batch."
  :type '(choice (const :tag "Unlimited" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-fetch-cache-batch-delay 0.05
  "Idle delay before continuing deferred metadata cache scheduling."
  :type 'number :group 'empv)
(defcustom empv-playlist-ffprobe-failure-ttl 60
  "Seconds to suppress repeated ffprobe retries after a failed probe."
  :type 'integer :group 'empv)
(defcustom empv-playlist-ffprobe-failure-prune-interval 10
  "Minimum seconds between full ffprobe failure cache pruning."
  :type '(choice (const :tag "Prune every check" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-ffprobe-sync-timeout 5.0
  "Timeout in seconds for synchronous ffprobe metadata probes."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-ffprobe-async-timeout 10.0
  "Timeout in seconds for asynchronous playlist ffprobe workers."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-metadata-db-yield-step 25
  "How many metadata DB rows to process before yielding to Emacs."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Rows")) :group 'empv)
(defcustom empv-playlist-metadata-db-update-large-threshold 1000
  "Ask before interactively updating metadata DB rows above this threshold.
Set to nil or <= 0 to disable this safeguard."
  :type '(choice (integer :tag "Row threshold")
                 (const :tag "Disable safeguard" nil)) :group 'empv)
(defcustom empv-playlist-metadata-db-write-delay 2.0
  "Idle delay before writing current playback metadata to SQLite.
This coalesces frequent metadata changes from streams and long-running
background playback."
  :type '(choice (const :tag "Write immediately" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-metadata-db-write-requires-buffer t
  "When non-nil, persist current playback metadata only with playlist buffer."
  :type 'boolean :group 'empv)
(defcustom empv-playlist-metadata-db-write-requires-visible t
  "When non-nil, persist current playback metadata only while playlist is visible."
  :type 'boolean :group 'empv)
(defcustom empv-playlist-profile-refresh nil
  "When non-nil, log playlist refresh timing with `empv--dbg'."
  :type 'boolean :group 'empv)
(defcustom empv-playlist-initial-render-limit 150
  "How many playlist rows to render immediately on full repaints.
Remaining rows are appended in idle-time chunks."
  :type '(choice (const :tag "Disable chunked initial render" nil)
                 (integer :tag "Rows")) :group 'empv)
(defcustom empv-playlist-render-chunk-size 200
  "How many playlist rows to add per idle render chunk."
  :type 'integer :group 'empv)
(defcustom empv-playlist-render-chunk-delay 0.05
  "Idle delay in seconds between playlist render chunks."
  :type 'number :group 'empv)
(defcustom empv-playlist-refresh-build-chunk-size 500
  "How many mpv playlist items to convert per idle refresh chunk."
  :type '(choice (const :tag "Build all at once" nil)
                 (integer :tag "Items")) :group 'empv)
(defcustom empv-playlist-refresh-build-chunk-duration 0.03
  "Maximum seconds spent building playlist entries in one idle chunk.
Set to nil to rely only on `empv-playlist-refresh-build-chunk-size'."
  :type '(choice (const :tag "Disabled" nil)
                 (number :tag "Seconds")) :group 'empv)
(defcustom empv-playlist-refresh-build-chunk-delay 0.01
  "Idle delay in seconds between playlist entry build chunks."
  :type 'number :group 'empv)
(defcustom empv-playlist-metadata-ui-refresh-delay 0.25
  "Idle delay in seconds for coalescing metadata-driven playlist UI refreshes."
  :type 'number :group 'empv)
(defcustom empv-playlist-header-refresh-delay 0.15
  "Idle delay in seconds for coalescing playlist header refreshes."
  :type 'number :group 'empv)
(defcustom empv-playlist-progress-poll-interval 0.5
  "Seconds between visible playlist header progress refreshes."
  :type 'number :group 'empv)
(defcustom empv-playlist-visible-row-margin 40
  "Extra rows above and below the visible window treated as local refresh range."
  :type 'integer :group 'empv)
(defcustom empv-media-title-cache-max-size 2000
  "Maximum number of entries kept in `empv--media-title-cache'.
Set to nil to disable pruning."
  :type '(choice (integer :tag "Entries") (const :tag "Unlimited" nil))
  :group 'empv)
(defcustom empv-playlist-metadata-cache-max-size 5000
  "Maximum number of entries kept in `empv-playlist-metadata-cache'.
Set to nil to disable pruning."
  :type '(choice (integer :tag "Entries") (const :tag "Unlimited" nil))
  :group 'empv)
(defcustom empv-file-scan-cache-max-size 32
  "Maximum number of directory scan results kept in memory.
Set to nil to disable pruning."
  :type '(choice (integer :tag "Entries") (const :tag "Unlimited" nil))
  :group 'empv)
(defcustom empv-playlist-ffprobe-fail-cache-max-size 1000
  "Maximum number of recent ffprobe failures kept in memory.
Set to nil to disable pruning."
  :type '(choice (integer :tag "Entries") (const :tag "Unlimited" nil))
  :group 'empv)
;;;; Constants
(defconst empv-thumbnail-placeholder "<THUMBNAIL>"
  "Placeholder text used when thumbnail content is unavailable.")
;;;; Internal constants
(defconst empv--title-sep "##"
  "Separator for separating the URL and its title.
MPV does not provide a way to get media-title for a given item
in the playlist.  This makes sense, because the item might be a
YouTube link and a network request is required to fetch its
title.  MPV gathers the media-title while playing the media but it
does not persist it.  So it's not possible to display media's
title even if it's already played before.
empv tries to append media's title at the end of its URL.  Assume
the following media:
    https://youtu.be/watch?v=X4bgXH3sJ2Q
empv appends `empv--title-sep' and a JSON object containing the
media's title etc. to end of the PATH.
    https://youtu.be/watch?v=X4bgXH3sJ2Q##{\"title\":\"Iron Maiden - The Trooper\",\"youtube\":true}
Stuff that starts with # is discarded in the URL while fetching,
so it's a hackish way to store extra information in the
filename.  This only works for URLs, not on local files.  Anyway,
this makes it possible to show media titles instead of plain URLs
whenever we have the title information a priori.
Also see #6 for extra information.")
(defconst empv--playlist-current-indicator (propertize "[CURRENT]" 'face '(:foreground "green"))
  "Simple text to show on the currently playing playlist item.")
(defconst empv-playlist--sort-cache-miss
  (make-symbol "empv-playlist-sort-cache-miss")
  "Sentinel for missing value in playlist sort cache.")
(defconst empv-playlist--header-item-keys
  '(status progress total-duration volume known-duration scan-progress)
  "All known header item keys for `empv-playlist-header-items'.")
(defconst empv-playlist--column-specs
  '((id "ID" 6 :getter (lambda (info) (alist-get 'id info)))
    (title "Title" 28 :getter (lambda (info) (alist-get 'title info)))
    (artist "Artist" 22 :getter (lambda (info) (alist-get 'artist info)))
    (album "Album" 22 :getter (lambda (info) (alist-get 'album info)))
    (filename "Filename" 28 :getter (lambda (info) (alist-get 'filename info)))
    (duration "Duration" 10 :getter (lambda (info) (alist-get 'duration info)) :formatter empv-playlist--format-duration)
    (track "Track" 8 :getter (lambda (info) (alist-get 'track info)) :formatter empv-playlist--format-track))
  "Column specifications used by `empv-playlist-mode'.")

;;;; Variables
(defvar empv--core-observers
  '((metadata . empv--handle-metadata-change)
    (chapter-metadata . empv--handle-metadata-change)
    (pause . empv--set-player-state)
    (paused-for-cache . empv--set-player-state)
    (playlist-count . empv--set-player-state))
  "Alist of core mpv properties to observe on startup.")
(defvar empv-playlist--duration-summary-cache nil
  "Cached duration summary as (KNOWN-SECONDS . KNOWN-COUNT).")
(defvar empv-playlist--duration-summary-dirty t
  "Whether `empv-playlist--duration-summary-cache' needs recomputation.")
(defvar empv-playlist--fetch-done 0
  "Number of completed ffprobe jobs in the current playlist refresh.")
(defvar empv-playlist--fetch-paused nil
  "Non-nil pauses background ffprobe scheduling for playlist metadata.")
(defvar empv-playlist--fetch-total 0
  "Total number of ffprobe jobs scheduled in the current refresh.")
(defvar empv-playlist--fetch-progress-last-header-update 0.0
  "Unix timestamp of last header refresh triggered by fetch progress.")
(defvar empv-playlist--ffprobe-fail-cache-pruned-at 0.0
  "Unix timestamp of last ffprobe failure cache pruning.")
(defvar empv-playlist-random-mode nil
  "Non-nil means `empv-playlist-next' picks a random next item.")
(defvar empv--video-one-shot-source-pos nil
  "Playlist position where one-shot video mode was enabled.
When playback moves away from this position,
video mode is disabled automatically.")
(defvar empv--video-one-shot-source-path nil
  "Source media path used by one-shot video mode.")
(defvar empv--video-one-shot-recovering nil
  "Non-nil while one-shot video mode is restarting mpv and resuming session.")
(defvar empv--video-one-shot-force-vid-auto-once nil
  "Non-nil means force one more `vid=auto' when next file is loaded.")
(defvar empv-playlist--ffprobe-workers nil
  "Active ffprobe worker processes.")
(defvar empv-playlist--ffprobe-fail-cache (make-hash-table :test 'equal)
  "Short-term failure cache for ffprobe jobs keyed by probe file.")
(defvar empv-playlist--filter-text nil
  "Current text filter applied to playlist entries.")
(defvar empv-playlist--last-runtime-info nil
  "Last applied runtime property snapshot for playlist view updates.")
(defvar empv-playlist--marked-ids nil
  "Marked playlist row ids in `empv-playlist-mode'.")
(defvar empv-playlist--observers-registered nil
  "Non-nil once playlist observers are registered for the current session.")
(defvar empv-playlist--column-layout-signature nil
  "Last rendered playlist column layout signature.")
(defvar empv-playlist--runtime-observed-properties nil
  "Playlist runtime properties currently observed from mpv.")
(defvar empv-playlist--observer-ids nil
  "Observer ids registered for playlist view properties.")
(defvar empv-playlist--runtime-observer-ids (make-hash-table :test 'eq)
  "Map runtime playlist view properties to mpv observer ids.")
(defvar empv-playlist--runtime-observer-callbacks (make-hash-table :test 'eq)
  "Cached runtime observer callbacks keyed by observed property symbol.")
(defvar empv-playlist--runtime-pending-updates nil
  "Pending runtime observe updates as an alist of (PROPERTY . VALUE).")
(defvar empv-playlist--runtime-refresh-timer nil
  "Idle timer used for deferred lightweight playlist runtime refresh.")
(defvar empv-playlist--sort-column nil
  "Playlist column currently used for local sorting.")
(defvar empv-playlist--sort-direction 'asc
  "Current local sort direction for playlist entries.")
(defvar empv-playlist--sort-large-skip-reported nil
  "Last large automatic sort skip reported to the user.")
(defvar empv-playlist-buffer-name "*empv-playlist*"
  "Buffer name used by `empv-playlist-mode'.")
;;;; Public variables
(defvar empv-media-title nil
  "Formatted title of the current or most recently played media.
If available, chapter info is also included.")
(defvar empv-player-state nil
  "Current media player state.
It's in one of these states: \\='paused, \\='playing, \\='caching or
\\='stopped.")
;;;###autoload
(defconst empv--global-bindings
  '(("o" . empv-play-or-enqueue)
    ("f" . empv-play-file)
    ("d" . empv-play-directory)
    ("v" . empv-play-video)
    ("a" . empv-play-audio)
    ("i" . empv-display-current)
    ("I" . empv-display-current-compact)
    ("D" . empv-doctor)
    ("c" . empv-copy-path)
    ("8" . empv-toggle-current-loop)
    ("e" . empv-toggle-event-display)
    ("t" . empv-toggle)
    ("_" . empv-toggle-video)
    ("[" . empv-playback-speed-down)
    ("]" . empv-playback-speed-up)
    ("x" . empv-chapter-select)
    ("(" . empv-chapter-prev)
    (")" . empv-chapter-next)
    ("9" . empv-volume-down)
    ("0" . empv-volume-up)
    ("p" . empv-playlist-select)
    ("P" . empv-playlist-view)
    ("s" . empv-playlist-shuffle)
    ("r" . empv-playlist-toggle-random-mode)
    ("C" . empv-playlist-clear)
    ("n" . empv-playlist-next)
    ("N" . empv-playlist-prev)
    ("L" . empv-playlist-load-from-file)
    ("q" . empv-exit))
  "Global key bindings exposed by `empv-map'.")
(defconst empv--global-repeat-commands
  '(empv-playback-speed-up
    empv-playback-speed-down
    empv-volume-up
    empv-volume-down
    empv-playlist-next
    empv-playlist-prev)
  "Commands using `empv-map' as repeat map.")
;;;###autoload
(defun empv--make-keymap (bindings)
  "Create a sparse keymap from BINDINGS."
  (let ((map (make-sparse-keymap)))
    (dolist (binding bindings map)
      (define-key map (kbd (car binding)) (cdr binding)))))
;;;###autoload
(defvar empv-map
  (empv--make-keymap empv--global-bindings)
  "Keymap for commonly used empv functions.
It is not bound to any key by default.  Some keys are loosely
modeled after default keys of mpv.")
(dolist (command empv--global-repeat-commands)
  (put command 'repeat-map 'empv-map))
(defvar empv--media-title-cache
  (make-hash-table :test #'equal)
  "Media title cache.
It's a mapping from a path/uri to media title.  MPV reads the
media-title/metadata of given path only when it starts playing
it.  Whenever this information is read, we put it into cache so
that we can retrieve later to show user the media-title instead
of a raw path whenever possible.  This cache is required because
MPV does not attach media-title information to playlist
items.  See [1] for more information on this.
[1]: https://github.com/mpv-player/mpv/pull/10453")
(defvar empv--process nil "Live mpv subprocess managed by empv.")
(defvar empv--network-process nil
  "Live IPC network process connected to mpv.")
(defvar empv--callback-table (make-hash-table :test 'equal)
  "Request and event callback table keyed by mpv request ids.")
(defvar empv--dbg nil
  "Non-nil enables internal debug logging for empv.")
(defvar empv--event-log-pending-lines nil
  "Pending event log lines waiting for batch write.")
(defvar empv--event-log-flush-timer nil
  "Idle timer used to batch event log writes.")
(defvar empv-playlist--metadata-db nil
  "SQLite handle used for ffprobe metadata cache.")
(defvar empv-playlist--metadata-db-disabled nil
  "Non-nil means sqlite cache is unavailable in current session.")
(defvar empv-playlist--db-transaction-depth 0
  "Current nested transaction depth for sqlite metadata operations.")
(defvar empv--resume-last-state nil
  "Most recently captured session state for resume.")
(defvar empv--resume-last-written-state nil
  "Most recently written resume state.")
(defvar empv--resume-save-timer nil
  "Idle timer used for delayed resume-state persistence.")
(defvar empv--action-selection-default-title "Action"
  "The text displayed on action selection menus.")
(defvar-local empv--current-file nil
  "Current media file associated with the buffer.")
(defvar empv--find-files-cache (make-hash-table :test 'equal)
  "Cache for `empv--find-files-1' results.")
(defvar empv--find-files-extension-key-cache (make-hash-table :test 'equal)
  "Normalized extension set cache used by `empv--find-files-1'.")
(defvar empv--find-files-extension-regexp-cache (make-hash-table :test 'equal)
  "Extension regexp cache used by `empv--find-files-1'.")
(defvar empv--request-id 0
  "Monotonic request id counter for mpv IPC commands.")
(defvar empv--shutting-down nil
  "Non-nil while `empv-exit' is tearing down processes.")
(defvar empv--process-buffer ""
  "Temporary variable to hold partial trailing IPC data from mpv.")
(defvar empv--process-buffer-start 0
  "Start offset of unconsumed data in `empv--process-buffer'.")
(defvar empv--filter-running nil
  "Non-nil while `empv--filter' is processing IPC output.")
(defvar empv--filter-continuation-timer nil
  "Timer used to continue draining deferred mpv IPC output.")
(defvar empv--filter-large-line-pending nil
  "Large IPC line waiting to be parsed from an idle timer.")
(defvar empv--filter-large-line-timer nil
  "Idle timer used to parse one large IPC line outside the process filter.")
(defvar empv--metadata-change-timer nil
  "Idle timer used to coalesce mpv metadata property changes.")
(defvar empv--metadata-change-pending nil
  "Latest pending mpv metadata change payload.")
(defvar empv--metadata-change-running nil
  "Non-nil while a coalesced metadata property query is in flight.")
(defvar empv--metadata-display-last-title nil
  "Last metadata title displayed automatically.")
(defvar empv--metadata-display-last-time 0.0
  "Unix timestamp of last automatic metadata display.")
(defvar empv-playlist-metadata-cache (make-hash-table :test 'equal)
  "Cache for normalized metadata retrieved via ffprobe/mpv.")
(defvar empv-playlist--entries-cache nil
  "Cached playlist entries rendered by `empv-playlist-mode'.")
(defvar empv-playlist--visible-cache-source nil
  "Last `empv-playlist--entries-cache' identity used by visible cache.")
(defvar empv-playlist--visible-cache-query nil
  "Last normalized filter needle used by visible cache.")
(defvar empv-playlist--visible-cache-result nil
  "Last computed visible entries cache result.")
(defvar empv-playlist--visible-cache-valid nil
  "Whether visible entries cache currently holds a valid result.")
(defvar empv-playlist--visible-cache-count 0
  "Cached count for `empv-playlist--visible-cache-result'.")
(defvar empv-playlist--file-to-vec (make-hash-table :test 'equal)
  "Map playlist file paths to tabulated row vectors.")
(defvar empv-playlist--file-to-info (make-hash-table :test 'equal)
  "Map playlist file paths to merged playlist metadata alists.")
(defvar empv-playlist--id-to-file (make-hash-table :test 'eql)
  "Map playlist row ids to playlist file paths.")
(defvar empv-playlist--probe-file-to-files
  (make-hash-table :test 'equal)
  "Map ffprobe target paths to the playlist files that reuse them.")
(defvar empv-playlist--fetch-queue nil
  "Pending ffprobe jobs for playlist metadata refresh.")
(defvar empv-playlist--refresh-timer nil
  "Idle timer used for deferred playlist buffer repaint.")
(defvar empv-playlist--refresh-soon-timer nil
  "Idle timer used for deferred full playlist refresh requests.")
(defvar empv-playlist--initialized nil
  "Non-nil when playlist buffer has completed at least one full initialization.")
(defvar empv-playlist--initializing nil
  "Non-nil while playlist buffer is running its initial full refresh.")
(defvar empv-playlist--ui-dirty nil
  "Non-nil when playlist rows need a deferred UI repaint.")
(defvar empv-playlist--full-ui-refresh-needed nil
  "Non-nil when deferred playlist UI updates need a full repaint.")
(defvar empv-playlist--header-dirty nil
  "Non-nil when playlist header line needs a deferred refresh.")
(defvar empv-playlist--render-progress-timer nil
  "Idle timer used for chunked playlist rendering.")
(defvar empv-playlist--render-progress-count nil
  "Number of playlist rows currently rendered into the buffer.")
(defvar empv-playlist--render-stale nil
  "Non-nil when rendered playlist rows may belong to an older full refresh.")
(defvar empv-playlist--pending-jump-id nil
  "Playlist row id waiting to be located after chunked rendering catches up.")
(defvar empv-playlist--pending-jump-silent nil
  "Non-nil means suppress messages for `empv-playlist--pending-jump-id'.")
(defvar empv-playlist--refresh-build-timer nil
  "Idle timer used for chunked playlist entry rebuilding.")
(defvar empv-playlist--refresh-build-generation 0
  "Generation counter used to cancel stale playlist rebuild chunks.")
(defvar empv-playlist--metadata-refresh-timer nil
  "Idle timer used for coalesced metadata-driven UI refresh.")
(defvar empv-playlist--header-refresh-timer nil
  "Idle timer used for coalesced header refresh.")
(defvar empv-playlist--progress-poll-timer nil
  "Timer used for visible playlist header progress polling.")
(defvar empv-playlist--progress-poll-pending nil
  "Non-nil while a progress poll IPC request is in flight.")
(defvar empv-playlist--fetch-scheduler-timer nil
  "Idle timer used for deferred metadata fetch scheduling.")
(defvar empv-playlist--metadata-db-upsert-timer nil
  "Idle timer used for coalesced SQLite metadata writes.")
(defvar empv-playlist--metadata-db-upsert-pending (make-hash-table :test 'equal)
  "Pending coalesced SQLite metadata writes keyed by probe file.")
(defvar empv-playlist--window-hooks-installed nil
  "Non-nil when playlist window/focus hooks are installed.")
(defvar empv-playlist--defer-ui-refresh nil
  "Non-nil means entry updates should not trigger immediate UI refresh.")
(defvar empv-playlist--dirty-row-ids nil
  "Row ids queued for incremental playlist UI refresh.")
(defvar empv-playlist--row-marker-table (make-hash-table :test 'eql)
  "Map visible row ids to buffer markers for fast in-place refresh.")
(defvar empv-playlist--active-columns nil
  "Active playlist columns currently rendered in `empv-playlist-mode'.")
(defvar empv-playlist--column-index-map (make-hash-table :test 'eq)
  "Map playlist column symbols to their current vector indices.")
(defconst empv-playlist--dispatch-sections
  '(("Playback"
     ("SPC" "Toggle pause" empv-playlist-toggle-pause)
     ("n" "Next track" empv-playlist-next)
     ("p" "Previous track" empv-playlist-prev)
     ("RET" "Play at point" empv-playlist-play-at-point)
     ("l" "Locate current" empv-playlist-jump-to-current)
     ("r" "Toggle random mode" empv-playlist-toggle-random-mode)
     ("C" "Toggle single loop" empv-toggle-current-loop)
     ("R" "Toggle playlist loop" empv-toggle-playlist-loop)
     ("g" "Refresh playlist view" empv-playlist-refresh))
    ("Video"
     ("v" "Play at point as video" empv-playlist-play-at-point-as-video)
     ("V" "Replay current as video" empv-playlist-current-play-as-video))
    ("Track Select"
     ("t" "Select track and play" empv-playlist-select)
     ("T" "Select track and force video" empv-playlist-select-video))
    ("Volume"
     ("9" "Volume down" empv-volume-down)
     ("0" "Volume up" empv-volume-up)
     ("=" "Set exact volume" empv-set-volume)
     ("z" "Toggle mute" empv-toggle-mute))
    ("Filter & Mark"
     ("/" "Filter rows" empv-playlist-filter)
     ("\\" "Clear filter" empv-playlist-clear-filter)
     ("m" "Mark at point" empv-playlist-mark-at-point)
     ("u" "Unmark at point" empv-playlist-unmark-at-point)
     ("U" "Unmark all" empv-playlist-unmark-all))
    ("Edit"
     ("d" "Delete at point" empv-playlist-delete-at-point)
     ("x" "Delete marked" empv-playlist-delete-marked)
     ("w" "Save playlist to m3u" empv-playlist-save-to-file)
     ("S" "Sort playlist" empv-playlist-sort-interactive)
     ("c" "Clear sort" empv-playlist-sort-clear)
     ("M-<up>" "Move up" empv-playlist-move-up)
     ("M-<down>" "Move down" empv-playlist-move-down)
     ("M" "Move to index" empv-playlist-move-to-index))
    ("Window"
     ("q" "Quit window" quit-window)))
  "Sectioned playlist dispatch bindings for playlist keymap and transient.")
(defvar empv-playlist-mode-map
  (let ((map (empv--make-keymap '(("P" . empv-playlist-toggle-pause)
                                  ("?" . empv-dispatch)))))
    (dolist (section empv-playlist--dispatch-sections map)
      (dolist (binding (cdr section))
        (define-key map (kbd (car binding)) (nth 2 binding)))))
  "Keymap for `empv-playlist-mode'.")
(defun empv-dispatch ()
  "Show a transient-based dispatch menu for `empv-playlist-mode'."
  (interactive)
  (unless (featurep 'transient)
    (user-error "Transient is not available"))
  (empv-dispatch-transient))
(transient-define-prefix empv-dispatch-transient ()
  "Main menu for `empv-playlist-mode'."
  [["Playback"
    ("SPC" "Toggle pause" empv-playlist-toggle-pause)
    ("n" "Next track" empv-playlist-next)
    ("p" "Previous track" empv-playlist-prev)
    ("RET" "Play at point" empv-playlist-play-at-point)
    ("l" "Locate current" empv-playlist-jump-to-current)
    ("r" "Toggle random mode" empv-playlist-toggle-random-mode)
    ("C" "Toggle single loop" empv-toggle-current-loop)
    ("R" "Toggle playlist loop" empv-toggle-playlist-loop)
    ("g" "Refresh playlist view" empv-playlist-refresh)]
   ["Video"
    ("v" "Play at point as video" empv-playlist-play-at-point-as-video)
    ("V" "Replay current as video" empv-playlist-current-play-as-video)]
   ["Track Select"
    ("t" "Select track and play" empv-playlist-select)
    ("T" "Select track and force video" empv-playlist-select-video)]
   ["Volume"
    ("9" "Volume down" empv-volume-down)
    ("0" "Volume up" empv-volume-up)
    ("=" "Set exact volume" empv-set-volume)
    ("z" "Toggle mute" empv-toggle-mute)]
   ["Filter & Mark"
    ("/" "Filter rows" empv-playlist-filter)
    ("\\" "Clear filter" empv-playlist-clear-filter)
    ("m" "Mark at point" empv-playlist-mark-at-point)
    ("u" "Unmark at point" empv-playlist-unmark-at-point)
    ("U" "Unmark all" empv-playlist-unmark-all)]
   ["Edit"
    ("s" "Sort playlist" empv-playlist-sort-interactive)
    ("S" "Clear sort" empv-playlist-sort-clear)
    ("d" "Delete at point" empv-playlist-delete-at-point)
    ("x" "Delete marked" empv-playlist-delete-marked)
    ("w" "Save playlist to m3u" empv-playlist-save-to-file)
    ("M-<up>" "Move up" empv-playlist-move-up)
    ("M-<down>" "Move down" empv-playlist-move-down)
    ("M" "Move to index" empv-playlist-move-to-index)]
   ["Window"
    ("q" "Quit window" quit-window)]])
;;;; Macros
(defmacro empv--select-action (prompt &rest forms)
  (declare (indent 1))
  (let* ((selection-only? (listp (car forms)))
         (actions
          (if selection-only?
              (mapcar #'list (car forms))
            (seq-partition forms 3)))
         (used-keys '())
         (rmc-choices
          (mapcar
           (lambda (it)
             (list (let ((new (seq-find
                               (lambda (it) (not (memq it used-keys)))
                               (downcase (car it)))))
                     (push new used-keys)
                     new)
                   (downcase (car it))))
           actions))
         (cr-choices (mapcar #'car actions))
         (prompt (if (eq prompt '_) 'empv--action-selection-default-title prompt)))
    `(let ((result (pcase empv-action-handler
                     ('read-multiple-choice (nth 1 (read-multiple-choice ,prompt ',rmc-choices)))
                     ('completing-read (completing-read ,(format "%s: " prompt) ',cr-choices)))))
       ,(if selection-only?
            'result
          `(pcase (downcase result)
             ,@(mapcar (lambda (it) (list (downcase (seq-find #'stringp it)) (car (last it)))) actions))))))
(defmacro empv--run (&rest forms)
  "Start if mpv is not running already and then run FORMS."
  `(progn
     (unless (empv--running?)
       (empv-start))
     ,@forms))
;;;; Essential macros
(defmacro empv--cmd (cmd &optional args &rest forms)
  "Run CMD with ARGS and then call FORMS with the result."
  (let ((cb (when (not (seq-empty-p forms))
              `(lambda (it) (ignore it) ,@forms))))
    `(if (listp ,args)
         (empv--send-command `(,,cmd ,@,args) ,cb)
       (empv--send-command `(,,cmd ,,args) ,cb))))
(defmacro empv--cmd-seq (&rest forms)
  (seq-reduce
   (lambda (acc it) `(empv--cmd ,(nth 0 it) ,(nth 1 it) (,@acc)))
   (reverse forms)
   '()))
(defmacro empv--let-properties (props &rest forms)
  (declare (indent 1))
  `(let* ((prop-count (length ,props))
          (props-alist (make-hash-table :size prop-count))
          (finalized-count 0)
          (pending-request-ids nil)
          (timeout-timer nil)
          (callback-fired nil)
          (fire-callback
           (lambda ()
             (unless callback-fired
               (setq callback-fired t)
               (when timeout-timer (cancel-timer timeout-timer))
               (let-alist (map-into props-alist 'alist)
                 ,@forms)))))
     (setq timeout-timer
           (run-with-timer 2.0 nil (lambda ()
                                     (empv--dbg "empv--let-properties: timeout reached for props %S" ,props)
	                                     (dolist (request-id pending-request-ids)
	                                       (empv--callback-delete request-id))
                                     (funcall fire-callback))))
     (seq-do
      (lambda (prop)
        (condition-case err
            (let ((request-id
                   (empv--send-command
                    (list "get_property" prop)
                    (lambda (result)
                      (map-put! props-alist prop result)
                      (setq finalized-count (1+ finalized-count))
                      (when (eq finalized-count prop-count)
                        (funcall fire-callback))))))
              (push request-id pending-request-ids))
          (error
           (empv--dbg "empv--let-properties: failed to send command for %s: %s" prop (error-message-string err))
           (setq finalized-count (1+ finalized-count))
           (when (eq finalized-count prop-count)
             (funcall fire-callback)))))
      ,props)))
(defmacro empv--with-video-enabled (&rest forms)
  `(let* ((empv-mpv-args
           (seq-filter
            (lambda (it)
              (and (not (equal it "--no-video"))
                   (not (equal it "--vid=no"))))
            empv-mpv-args))
          (result (progn
                   (empv--cmd 'set_property '(force-window immediate))
                   (empv--cmd 'set_property '(vid auto))
                   ,@forms)))
     result))
(defmacro empv-defcmd (name cmd &optional args doc &rest props)
  "Define an interactive empv command NAME that runs mpv CMD with ARGS.
DOC is the docstring. PROPS is a property list for behavior control:
:refresh - if non-nil, refresh playlist view after execution.
:refresh-runtime - if non-nil, refresh only runtime fields in playlist view.
:msg - a message string to display after execution."
  (declare (doc-string 4) (indent 2))
  (let ((refresh-full? (plist-get props :refresh))
        (refresh-runtime? (plist-get props :refresh-runtime))
        (msg (plist-get props :msg))
        (body (if (and (listp cmd) (listp (car cmd)))
                  `(empv--cmd-seq ,@cmd)
                `(empv--cmd ',cmd ,args))))
    `(defun ,name ()
       ,doc
       (interactive)
       ,body
       ,@(when refresh-full? '((empv-playlist--refresh-soon-if-visible)))
       ,@(when refresh-runtime? '((empv-playlist--runtime-refresh-soon-if-visible)))
       ,@(when msg `((empv--display-event ,msg))))))
(defun empv--video-one-shot-on-file-loaded (_event)
  "Apply deferred one-shot video re-enable after file load."
  (when empv--video-one-shot-force-vid-auto-once
    (setq empv--video-one-shot-force-vid-auto-once nil)
    (empv--cmd 'set_property '(force-window immediate))
    (empv--cmd 'set_property '(vid auto))))
(defun empv--disable-video-output ()
  "Disable video track selection and close forced video window."
  (setq empv--video-one-shot-force-vid-auto-once nil)
  (empv--cmd 'set_property '(vid no))
  (empv--cmd 'set_property '(force-window no)))
(defconst empv--exit-reset-variables
  '((empv-playlist--observers-registered . nil)
    (empv-playlist--initialized . nil)
    (empv-playlist--initializing . nil)
    (empv-playlist--ui-dirty . nil)
    (empv-playlist--full-ui-refresh-needed . nil)
    (empv-playlist--header-dirty . nil)
    (empv-playlist--render-progress-count . nil)
    (empv-playlist--render-stale . nil)
    (empv-playlist--pending-jump-id . nil)
    (empv-playlist--pending-jump-silent . nil)
    (empv-playlist--refresh-build-generation . 0)
    (empv-playlist--defer-ui-refresh . nil)
    (empv-playlist--dirty-row-ids . nil)
    (empv-playlist--visible-cache-count . 0)
    (empv-playlist--runtime-observed-properties . nil)
    (empv-playlist--observer-ids . nil)
    (empv-playlist--last-runtime-info . nil)
    (empv-playlist--runtime-pending-updates . nil)
    (empv-playlist--duration-summary-cache . nil)
    (empv-playlist--duration-summary-dirty . t)
    (empv-playlist--column-layout-signature . nil)
    (empv-playlist--sort-column . nil)
    (empv-playlist--sort-direction . asc)
    (empv-playlist--sort-large-skip-reported . nil)
    (empv-playlist--marked-ids . nil)
    (empv-playlist--filter-text . nil)
    (empv-playlist-random-mode . nil)
    (empv-playlist--window-hooks-installed . nil)
    (empv--filter-continuation-timer . nil)
    (empv--filter-large-line-pending . nil)
    (empv--filter-large-line-timer . nil)
    (empv--process-buffer-start . 0)
    (empv--event-log-pending-lines . nil)
    (empv--event-log-flush-timer . nil)
    (empv--metadata-change-timer . nil)
    (empv--metadata-change-pending . nil)
    (empv--metadata-change-running . nil)
    (empv--metadata-display-last-title . nil)
    (empv--metadata-display-last-time . 0.0)
    (empv--video-one-shot-source-pos . nil)
    (empv--video-one-shot-source-path . nil)
    (empv--video-one-shot-recovering . nil)
    (empv-playlist--fetch-paused . nil)
    (empv-playlist--fetch-total . 0)
    (empv-playlist--fetch-done . 0)
    (empv-playlist--fetch-progress-last-header-update . 0.0)
    (empv-playlist--ffprobe-fail-cache-pruned-at . 0.0)
    (empv-playlist--refresh-timer . nil)
    (empv-playlist--refresh-soon-timer . nil)
    (empv-playlist--render-progress-timer . nil)
    (empv-playlist--refresh-build-timer . nil)
    (empv-playlist--metadata-refresh-timer . nil)
    (empv-playlist--header-refresh-timer . nil)
    (empv-playlist--progress-poll-timer . nil)
    (empv-playlist--progress-poll-pending . nil)
    (empv-playlist--fetch-scheduler-timer . nil)
    (empv-playlist--runtime-refresh-timer . nil)
    (empv-playlist--metadata-db-upsert-timer . nil)
    (empv--resume-save-timer . nil)
    (empv-playlist--metadata-db-disabled . nil))
  "Scalar variables restored to defaults by `empv-exit'.")
(defun empv--video-one-shot-has-next-p (state source-pos)
  "Return non-nil when STATE has next item after SOURCE-POS."
  (let ((playlist (and state (alist-get 'playlist state))))
    (and (numberp source-pos)
         (listp playlist)
         (< (1+ source-pos) (length playlist)))))
(defun empv--video-one-shot-post-resume-ensure-next (source-path ended-path)
  "Skip to next track only when SOURCE-PATH equals ENDED-PATH and loop-file is off."
  (when (and (stringp source-path)
             (not (string-empty-p (string-trim source-path)))
             (stringp ended-path)
             (not (string-empty-p (string-trim ended-path)))
             (string=
              (empv--clean-uri source-path)
              (empv--clean-uri ended-path)))
    (let ((current-path
           (condition-case nil
               (empv--send-command-sync '("get_property" "path")
                                        empv-resume-state-sync-timeout nil)
             (error nil)))
          (loop-file
           (condition-case nil
               (empv--send-command-sync '("get_property" "loop-file")
                                        empv-resume-state-sync-timeout nil)
             (error nil))))
      (when (and (stringp current-path)
                 (string=
                  (empv--clean-uri current-path)
                  (empv--clean-uri source-path))
                 (not (equal loop-file "inf")))
        (empv-playlist-next)))))
(defun empv--video-one-shot-restart-and-resume (source-pos source-path ended-path observed-pos)
  "Save playlist state, restart mpv, then resume playback.
SOURCE-POS is one-shot video's index, SOURCE-PATH is its path.
ENDED-PATH is the path right after one-shot video ended.
OBSERVED-POS is current observed playlist position."
  (unless empv--video-one-shot-recovering
    (setq empv--video-one-shot-recovering t)
    (empv--capture-resume-state-async
     (lambda (state)
       (if (not (empv--video-one-shot-has-next-p state source-pos))
           (progn
             (setq empv--video-one-shot-recovering nil)
             (empv--disable-video-output))
         (let* ((playlist (alist-get 'playlist state))
                (resolved-pos (if (and (numberp observed-pos)
                                       (>= observed-pos 0)
                                       (< observed-pos (length playlist)))
                                  observed-pos
                                (1+ source-pos))))
           (setf (alist-get 'playlist-pos state) resolved-pos)
           (setf (alist-get 'path state) (nth resolved-pos playlist))
           (empv--persist-resume-state state)
           (run-with-timer
            0.0 nil
            (lambda (source-path ended-path)
              (empv-exit)
              (run-with-timer
               0.25 nil
               (lambda (source-path ended-path)
                 (empv-resume)
                 (run-with-timer
                  0.35 nil
                  (lambda (source-path ended-path)
                    (empv--video-one-shot-post-resume-ensure-next source-path ended-path)
                    (setq empv--video-one-shot-recovering nil))
                  source-path ended-path))
               source-path ended-path))
            source-path ended-path)))))))
(defmacro empv--transform-property (property fn)
  (declare (indent 1))
  `(empv--send-command
    (list "get_property" ,property)
    (lambda (result)
      (let ((new-val (funcall ,fn result)))
        (empv--send-command (list "set_property" ,property new-val) #'ignore)
        (empv--display-event
         "%s is %s"
         (capitalize (symbol-name ,property))
         (pcase new-val
           (:json-false "false")
           ('t "true")
           ;; Some properties use 0/1 to indicate enabled/disabled but this causes messages like:
           ;; "Volume is disabled" instead of "Volume is 0" (which is kind of true)
           ;; "Volume is enabled" instead of "Volume is 1" (Bearable)
           ;; I can fix this by taking an optional message transformer but I don't feel like doing it right now.
           (0 "disabled")
           (1 "enabled")
           (other other)))))))
(cl-defmacro empv--with-empv-metadata (&rest forms)
  "Gives you a context containing `empv-metadata' and execute FORMS.
See `empv--extract-empv-metadata-from-path' documentation to
see what `empv-metadata' object looks like."
  `(empv--let-properties '(path)
     (let ((empv-metadata (empv--extract-empv-metadata-from-path .path)))
       ,@forms)))
(defmacro empv--playlist-select-item-and (&rest forms)
  "Select a playlist item and then run FORMS with the input.
This function also tries to disable sorting in `completing-read' function."
  `(empv--let-properties '(playlist)
     (let ((item (empv--completing-read-object
                  "Select track: "
                  (empv--playlist-items-starting-from-next .playlist)
                  :formatter #'empv--format-playlist-item
                  :category 'empv-playlist-item
                  :sort? nil)))
       (ignore item)
       ,@forms)))
;;;; Internal Functions
;;;; Utility: Lists
(defun empv--seq-find-index (fn seq)
  "Return the first index in SEQ for which FN evaluate to non-nil."
  (seq-position seq nil (lambda (it _) (funcall fn it))))
;;;; Utility: empv
(defun empv--running? ()
  "Return if there is an mpv instance running or not."
  (and empv--process
       (process-live-p empv--process)
       empv--network-process
       (process-live-p empv--network-process)))
(defun empv--dbg (msg &rest rest)
  "Print MSG with REST if variable `empv--dbg' is non-nil."
  (when empv--dbg
    (apply #'message `(,(format "(empv) %s" msg) ,@rest))))
(defun empv--effective-mpv-args ()
  "Return `empv-mpv-args' with the IPC socket synchronized.
If `empv-mpv-args' already contains an IPC socket option, rewrite it to
match the current `empv-socket-file'.  Otherwise append one."
  (let* ((socket-arg (concat empv--mpv-ipc-arg-prefix empv-socket-file))
         (seen nil)
         (args (mapcar (lambda (arg)
                         (if (and (stringp arg)
                                  (string-prefix-p empv--mpv-ipc-arg-prefix arg))
                             (prog1 socket-arg
                               (setq seen t))
                           arg))
                       empv-mpv-args)))
    (if seen
        args
      (append args (list socket-arg)))))
(defun empv--cleanup-stale-socket ()
  "Delete a leftover IPC socket file before starting mpv."
  (when (and (stringp empv-socket-file)
             (file-exists-p empv-socket-file))
    (condition-case err
        (delete-file empv-socket-file)
      (file-error
       (empv--dbg "Failed to remove stale IPC socket `%s': %s"
                  empv-socket-file
                  (error-message-string err))))))
(defun empv--flush-event-log ()
  "Flush pending event log lines to `empv-log-events-to-file'."
  (when (timerp empv--event-log-flush-timer)
    (cancel-timer empv--event-log-flush-timer)
    (setq empv--event-log-flush-timer nil))
  (let ((lines (nreverse empv--event-log-pending-lines)))
    (setq empv--event-log-pending-lines nil)
    (when (and empv-log-events-to-file lines)
      (condition-case err
          (write-region (apply #'concat lines)
                        nil empv-log-events-to-file 'append)
        (error
         (message "empv: failed to write event log: %s"
                  (error-message-string err)))))))
(defun empv--schedule-event-log-flush ()
  "Schedule a batched event log flush."
  (unless (timerp empv--event-log-flush-timer)
    (setq empv--event-log-flush-timer
          (run-with-idle-timer
           (max 0 empv-log-events-flush-delay)
           nil #'empv--flush-event-log))))
(defun empv--display-event (msg &rest rest)
  "Print MSG with REST if `empv-display-events' is non-nil."
  (let ((formatted-msg `(,(format "%s%s" empv-log-prefix msg) ,@rest)))
    (when empv-log-events-to-file
      (let ((line (concat
                   (format-time-string "[%F %T] ")
                   (apply #'format formatted-msg)
                   "\n")))
        (if (numberp empv-log-events-flush-delay)
            (progn
              (push line empv--event-log-pending-lines)
              (empv--schedule-event-log-flush))
          (write-region line nil empv-log-events-to-file 'append))))
    (when empv-display-events
      (apply #'message formatted-msg))))
(defun empv--read-result (result)
  "Read JSON RESULT into an elisp structure."
  (condition-case nil
      (json-parse-string
       result
       :object-type 'alist
       :array-type 'list
       :false-object :json-false
       :null-object result)
    (error (empv--dbg "Error while reading JSON :: %s" result) nil)))
(defun empv--normalize-json-bool (value)
  "Convert JSON booleans in VALUE to regular Lisp booleans."
  (cond
   ((eq value t) t)
   ((eq value :json-false) nil)
   ((vectorp value) (mapcar #'empv--normalize-json-bool value))
   ((listp value)
    (mapcar
     (lambda (cell)
       (if (consp cell)
           (cons (car cell) (empv--normalize-json-bool (cdr cell)))
         (empv--normalize-json-bool cell)))
     value))
   (t value)))
(defun empv--parse-inline-metadata (data)
  "Parse inline metadata DATA from JSON."
  (when (and (stringp data)
             (not (string-empty-p (string-trim data))))
    (condition-case nil
        (let ((parsed (json-parse-string
                       data
                       :object-type 'alist
                       :array-type 'list
                       :false-object :json-false
                       :null-object nil)))
          (when (listp parsed)
            (mapcar
             (lambda (cell)
               (cons (intern (format ":%s" (car cell)))
                     (empv--normalize-json-bool (cdr cell))))
             parsed)))
      (error nil))))
(defun empv--encode-inline-metadata (metadata)
  "Encode METADATA plist for embedding into mpv paths."
  (when metadata
    (json-encode
     (let (result)
       (while metadata
         (let* ((key (pop metadata))
                (value (pop metadata)))
           (push (cons (substring (symbol-name key) 1) value) result)))
       (nreverse result)))))
(defun empv--new-request-id ()
  "Generate a new unique request id."
  (format "%s" (setq empv--request-id (1+ empv--request-id))))
(defun empv--callback-delete (key)
  "Delete callback KEY from `empv--callback-table' and cancel its timer."
  (let ((callback (map-elt empv--callback-table key)))
    (when-let ((timer (plist-get callback :timer)))
      (when (timerp timer)
        (cancel-timer timer)))
    (map-delete empv--callback-table key)))
;;;; Utility: Url/Path/Metadata
(defun empv--clean-uri (it)
  (car (split-string it empv--title-sep)))
(defun empv--extract-empv-metadata-from-path (path &optional fallback)
  "Extract the metadata encoded in PATH.
Some metadata is encoded into PATH and this function tries to
parse that and returns a form along the lines of:
    \\='(:title \"...\" :uri \"the-real-uri-without-metadata\")
:title is the human readable name of the path.  This function also
checks if is there any cached name for this PATH.
:uri is the PATH but without the encoded metadata.  Clean version
of the PATH.
Use FALLBACK as fallback title in case nothing in URL is found.
Also see `empv--title-sep' and `empv--media-title-cache'
documentation."
  (pcase-let* ((`(,uri ,data) (split-string (or path "") empv--title-sep)))
    (if-let* ((parsed (and data (empv--parse-inline-metadata data))))
        `(,@parsed :uri ,uri)
      (list
       :uri uri
       :title (gethash uri empv--media-title-cache
                       (or fallback (abbreviate-file-name
                                     (if (file-remote-p uri)
                                         (file-remote-p uri 'localname)
                                       uri))))))))
;;;; Handlers
(defun empv--sentinel (_proc msg)
  "Clean up after connection closes with MSG."
  (empv--dbg "<< sentinel -> %s" msg)
  (unless empv--shutting-down
    (empv--display-event "Closed: %s" (string-trim msg))
    (empv-exit)))
(defun empv--filter-batch-exhausted-p (start-time processed)
  "Return non-nil when the current IPC filter batch should yield."
  (or (and (integerp empv-ipc-filter-max-lines)
           (>= processed (max 1 empv-ipc-filter-max-lines)))
      (and (numberp empv-ipc-filter-max-duration)
           (> (- (float-time) start-time)
              (max 0 empv-ipc-filter-max-duration)))))
(defun empv--filter-schedule-continuation ()
  "Schedule continued processing for deferred mpv IPC output."
  (when (and (not empv--filter-large-line-pending)
             (string-match-p "\n" empv--process-buffer empv--process-buffer-start)
             (not (timerp empv--filter-continuation-timer)))
    (setq empv--filter-continuation-timer
          (run-with-timer
           (max 0 empv-ipc-filter-continuation-delay)
           nil
             (lambda ()
               (setq empv--filter-continuation-timer nil)
               (empv--filter-drain))))))
(defun empv--filter-defer-large-line (line)
  "Parse large IPC LINE from an idle timer, preserving message order."
  (setq empv--filter-large-line-pending line)
  (setq empv--filter-large-line-timer
        (run-with-idle-timer
         0 nil
         (lambda ()
           (let ((pending empv--filter-large-line-pending))
             (setq empv--filter-large-line-pending nil
                   empv--filter-large-line-timer nil)
             (when pending
               (empv--filter-handle-line pending))
             (empv--filter-drain))))))
(defun empv--filter-handle-line (line)
  "Handle one decoded mpv IPC LINE."
  (unless (string-empty-p line)
    (let* ((json-data (empv--read-result line))
           (id (map-elt json-data 'id))
           (request-id (map-elt json-data 'request_id))
           (event-name (map-elt json-data 'event))
           (callback-key (format "%s" (or request-id id event-name)))
           (callback (map-elt empv--callback-table callback-key)))
      (empv--dbg
       "<< data: %s, request_id: %s, has-cb?: %s"
       json-data request-id (and callback t))
	      (when (and callback (not (plist-get callback :event?)))
	        (empv--callback-delete callback-key))
      (when-let ((cb-fn (plist-get callback :fn)))
        (ignore-error (quit minibuffer-quit)
          (if (or request-id id)
              (funcall cb-fn (cdr (assoc 'data json-data)))
            (funcall cb-fn json-data)))))))
(defun empv--filter-drain ()
  "Drain pending mpv IPC output within the configured batch budget."
  (unless (or empv--filter-running empv--filter-large-line-pending)
    (setq empv--filter-running t)
    (unwind-protect
        (let ((start-time (float-time))
              (processed 0))
          (catch 'yield
            (while (and (string-match "\n" empv--process-buffer empv--process-buffer-start)
                        (not (empv--filter-batch-exhausted-p start-time processed)))
              (let* ((line-start empv--process-buffer-start)
                     (line-end (match-beginning 0))
                     (next-start (match-end 0))
                     (line-size (- line-end line-start))
                     (large-line? (and (integerp empv-ipc-filter-large-line-threshold)
                                       (> empv-ipc-filter-large-line-threshold 0)
                                       (> line-size empv-ipc-filter-large-line-threshold))))
                (when (and large-line? (> processed 0))
                  (throw 'yield nil))
                (let ((line (string-trim
                             (substring empv--process-buffer line-start line-end))))
                  (setq empv--process-buffer-start next-start)
                  (setq processed (1+ processed))
                  (if (and large-line? empv-ipc-filter-defer-large-lines)
                      (progn
                        (empv--filter-defer-large-line line)
                        (throw 'yield nil))
                    (empv--filter-handle-line line)
                    (when large-line?
                      (throw 'yield nil))))))))
      (when (> empv--process-buffer-start 0)
        (setq empv--process-buffer
              (substring empv--process-buffer empv--process-buffer-start))
        (setq empv--process-buffer-start 0))
      (setq empv--filter-running nil))
    (empv--filter-schedule-continuation)))
(defun empv--filter (_proc incoming)
  "Filter INCOMING messages from the socket."
  (when (> empv--process-buffer-start 0)
    (setq empv--process-buffer
          (substring empv--process-buffer empv--process-buffer-start))
    (setq empv--process-buffer-start 0))
  (setq empv--process-buffer (concat empv--process-buffer incoming))
  (empv--filter-drain))
;;;; Process primitives
(defun empv--make-process (&rest uris)
  "Create the MPV process with given URIs."
  (setq empv--process
        (make-process :name "empv-process"
                      :buffer nil
                      :command (append (list empv-mpv-binary)
                                       (empv--effective-mpv-args)
                                       uris))))
(defun empv--make-network-process ()
  "Create the network process for mpv.
Blocks briefly until mpv process establishes it's socket interface."
  (setq empv--network-process
        (let ((deadline (+ (float-time) 2.0))
              result)
          (while (and (not result)
                      empv--process
                      (process-live-p empv--process)
                      (< (float-time) deadline))
            (setq result
                  (ignore-error file-error
                    (make-network-process :name "empv-network-process"
                                          :family 'local
                                          :service empv-socket-file
                                          :sentinel #'empv--sentinel
                                          :filter #'empv--filter)))
            (unless result
              (accept-process-output empv--process 0.05)))
          result)))
(defun empv--send-command (command &optional callback event?)
  "Send COMMAND to mpv and call CALLBACK when mpv responds.
If EVENT? is non-nil, then the command is treated as an event
observer and the callback is called everytime that given event
happens."
  (empv--run
   (let* ((request-id (empv--new-request-id))
          (msg (json-encode
                (if event?
                    `((command . (,(seq-first command) ,(string-to-number request-id) ,@(seq-rest command)))
                      (request_id . ,(string-to-number request-id)))
                  `((command . ,command)
                    (request_id . ,(string-to-number request-id)))))))
	     (when callback
	       (let ((entry (list :fn callback :event? event?)))
	         (when (and (not event?)
	                    (numberp empv-command-callback-timeout)
	                    (> empv-command-callback-timeout 0))
	           (setq entry
	                 (plist-put
	                  entry :timer
	                  (run-with-timer
	                   empv-command-callback-timeout nil
	                   (lambda (key)
	                     (empv--callback-delete key)
	                     (empv--dbg "Async command callback timed out: %s" key))
	                   request-id))))
	         (map-put! empv--callback-table request-id entry)))
	     (if (and empv--network-process (process-live-p empv--network-process))
	         (process-send-string empv--network-process (format "%s\n" msg))
	       (when callback
	         (empv--callback-delete request-id))
       (empv--dbg "empv--send-command: network process is dead, dropping message: %S" command))
     request-id)))
(defun empv--send-command-sync (command &optional timeout error-on-timeout)
  "Send COMMAND to mpv process and return the result.
TIMEOUT overrides `empv-sync-command-timeout' for this call.
When ERROR-ON-TIMEOUT is non-nil, raise an error if request times out."
  (let ((result nil)
        (finished nil)
        (request-id nil)
        (deadline (+ (float-time) (or timeout empv-sync-command-timeout))))
    (setq request-id
          (empv--send-command
           command
           (lambda (x)
             (setq result x)
             (setq finished t))))
    (while (and (not finished)
                empv--network-process
                (process-live-p empv--network-process)
                (< (float-time) deadline))
      (accept-process-output empv--network-process 0.05))
    (unless finished
      (when request-id
        (empv--callback-delete request-id))
      (if error-on-timeout
          (error "Synchronous command timed out: %S" command)
        (empv--dbg "Synchronous command timed out: %S" command)))
    result))
;;;; User level helpers
(defun empv-observe (property callback)
  "Observe PROPERTY and call CALLBACK when it does change.
See the mpv property list:
https://github.com/mpv-player/mpv/blob/master/DOCS/man/input.rst#property-list"
  (declare (indent 1))
  (empv--send-command `(observe_property ,property) callback t))
(defun empv-unobserve (observer-id)
  "Stop observing OBSERVER-ID returned by `empv-observe'."
  (when observer-id
    (let ((key (format "%s" observer-id)))
	      (empv--callback-delete key)
      (when (empv--running?)
        (empv--send-command
         `(unobserve_property ,(string-to-number key)))))))
(defun empv-event (event callback)
  "Every time mpv fires an EVENT, call CALLBACK.
EVENT is a symbol representing the event name, see list of
events: https://mpv.io/manual/stable/#list-of-events"
  (map-put! empv--callback-table (symbol-name event) (list :fn callback :event? t)))
(defun empv--maybe-yield (counter step)
  "Yield to Emacs when COUNTER reaches STEP boundaries."
  (when (and (integerp step)
             (> step 0)
             (integerp counter)
             (> counter 0)
             (= (% counter step) 0))
    (accept-process-output nil 0)))
(defun empv--hash-table-prune-to-size (table max-size)
  "Prune TABLE when it reaches MAX-SIZE.
This intentionally removes arbitrary cache entries; these caches are
performance hints, not correctness state."
  (when (and (hash-table-p table)
             (integerp max-size)
             (> max-size 0)
             (>= (hash-table-count table) max-size))
    (let* ((target (max 0 (floor (* max-size 0.8))))
           (remove-count (- (hash-table-count table) target))
           (keys nil)
           (collected 0))
      (maphash
       (lambda (key _value)
         (when (< collected remove-count)
           (push key keys)
           (setq collected (1+ collected))))
       table)
      (dolist (key keys)
        (remhash key table)))))
(defun empv--bounded-puthash (key value table max-size)
  "Store KEY and VALUE in TABLE, pruning TABLE according to MAX-SIZE first."
  (empv--hash-table-prune-to-size table max-size)
  (puthash key value table))
(defun empv--run-value-hooks (hook value)
  "Run HOOK functions with VALUE, optionally deferred from IPC filters."
  (dolist (fn hook)
    (let ((runner
           (lambda ()
             (condition-case err
                 (funcall fn value)
               (error
                (empv--dbg "Hook %S failed: %S" fn err))))))
      (if empv-defer-state-hooks
          (run-with-idle-timer 0 nil runner)
        (funcall runner)))))
;;;; Some callbacks
(defun empv--set-player-state (&rest _)
  (cl-flet ((run-hooks
             ()
             (empv--run-value-hooks empv-player-state-changed-hook empv-player-state)))
    (if (empv--running?)
        (empv--let-properties '(paused-for-cache pause playlist-pos)
          (let ((playlist-pos (empv-playlist--parse-number .playlist-pos)))
          (setq empv-player-state
                (cond
                 ((or (not (numberp playlist-pos))
                      (< playlist-pos 0))
                  'stopped)
                 ((eq .paused-for-cache t) 'caching)
                 ((eq .pause t) 'paused)
                 (t 'playing))))
          (run-hooks))
      (setq empv-player-state 'stopped)
      (run-hooks))))
(defun empv--set-media-title (title)
  (setq empv-media-title (and (empv--running?) title))
  (empv--run-value-hooks empv-media-title-changed-hook empv-media-title))
(defun empv--metadata-get (alist main fallback)
  "Get MAIN from ALIST, if it's nill get FALLBACK from ALIST."
  (let* ((main-name (if (symbolp main) (symbol-name main) main))
         (fallback-name (if (symbolp fallback) (symbol-name fallback) fallback))
         (main-up (upcase main-name))
         (fallback-up (upcase fallback-name)))
    (or (cdr (assoc main alist))
        (cdr (assoc fallback alist))
        (cdr (assoc main-name alist))
        (cdr (assoc fallback-name alist))
        (cdr (assoc (intern main-up) alist))
        (cdr (assoc (intern fallback-up) alist))
        (cdr (assoc main-up alist))
        (cdr (assoc fallback-up alist)))))
(defun empv--extract-metadata (data)
  "Extract metadata into a consistent format using DATA."
  `((title  . ,(empv--metadata-get data 'title 'icy-title))
    (album  . ,(empv--metadata-get data 'album 'icy-album))
    (artist . ,(empv--metadata-get data 'artist 'icy-artist))
    (genre  . ,(empv--metadata-get data 'genre 'icy-genre))))
(defun empv--create-media-summary-for-notification (metadata path &optional fallback)
  "Generate a formatted media title like \"Song name - Artist\" from given METADATA.
Use FALLBACK as fallback title in case song/artist name not found.
PATH is the path of the media file."
  (let-alist (empv--extract-metadata metadata)
    (if .title
        (format "%s %s %s"
                (string-trim .title)
                (or (and .artist "-") "")
                (or .artist ""))
      (plist-get (empv--extract-empv-metadata-from-path path fallback) :title))))
(defun empv--display-metadata-event (title)
  "Display TITLE for automatic metadata updates with throttling."
  (let ((now (float-time))
        (interval empv-metadata-display-min-interval))
    (when (or (not (numberp interval))
              (not (equal title empv--metadata-display-last-title))
              (>= (- now empv--metadata-display-last-time) (max 0 interval)))
      (setq empv--metadata-display-last-title title
            empv--metadata-display-last-time now)
      (empv--display-event "%s" title))))
(defun empv--metadata-change-finish ()
  "Finish one metadata update and schedule the latest pending one."
  (setq empv--metadata-change-running nil)
  (when empv--metadata-change-pending
    (empv--schedule-metadata-change)))
(defun empv--handle-metadata-change-now (data)
  "Display info about the current track using DATA."
  (empv--dbg "handle-metadata-change <> %s" data)
  (if (not (empv--running?))
      (empv--metadata-change-finish)
    (empv--let-properties '(media-title path chapter chapter-metadata metadata)
      (when .path
        (let ((title (string-trim (empv--create-media-summary-for-notification .metadata .path .media-title))))
          (empv--bounded-puthash
           (empv--clean-uri .path) title
           empv--media-title-cache empv-media-title-cache-max-size)
          (empv--set-media-title (concat title (if (and .chapter (> .chapter -1))
                                                   (format " (%s)" (alist-get 'title .chapter-metadata))
                                                 "")))
          (empv-playlist--sync-current-metadata .path .metadata)
          (empv--display-metadata-event empv-media-title)))
      (empv--metadata-change-finish))))
(defun empv--schedule-metadata-change ()
  "Schedule the latest pending metadata update when no query is running."
  (unless (timerp empv--metadata-change-timer)
    (setq empv--metadata-change-timer
          (run-with-idle-timer
           (max 0 (if (numberp empv-metadata-change-coalesce-delay)
                      empv-metadata-change-coalesce-delay
                    0))
           nil
           (lambda ()
             (setq empv--metadata-change-timer nil)
             (unless empv--metadata-change-running
               (let ((data empv--metadata-change-pending))
                 (setq empv--metadata-change-running t
                       empv--metadata-change-pending nil)
                 (empv--handle-metadata-change-now data))))))))
(defun empv--handle-metadata-change (data)
  "Coalesce mpv metadata changes before updating Emacs state."
  (setq empv--metadata-change-pending data)
  (unless empv--metadata-change-running
    (empv--schedule-metadata-change)))
(defun empv--video-file-p (uri)
  "Return non-nil when URI is a video file."
  (and (stringp uri)
       (member (downcase (or (file-name-extension uri) ""))
               (mapcar #'downcase empv-video-file-extensions))))
(defun empv--play-uri (uri)
  "Play URI directly without path dispatch."
  (if (listp uri)
      (let ((uris
             (seq-filter
              (lambda (it)
                (and (stringp it)
                     (not (string-empty-p (string-trim it)))))
              uri)))
        (if (empv--running?)
            (empv--replace-playlist-from-list uris)
          (apply #'empv-start uris))
        (empv--cmd 'set_property '(pause :json-false)))
    (when (file-exists-p uri)
      (setq uri (expand-file-name uri)))
    (let ((playlist-file? (empv--playlist-file-p uri)))
      (if (empv--running?)
          (if playlist-file?
              (empv--cmd-seq
               ('loadlist (list uri 'replace))
               ('set_property '(pause :json-false)))
            (empv--cmd-seq
             ('loadfile (list uri 'append))
             ('get_property 'playlist-count)
             ('playlist-play-index (1- it))
             ('set_property '(pause :json-false))))
        (empv-start uri))
      (empv-playlist--refresh-soon-if-visible)
      (when (called-interactively-p 'interactive)
        (empv--display-event "Playing %s" uri)))))
(defun empv--playlist-item-title-is-filename-p (title filename)
  "Return non-nil when TITLE is effectively same as FILENAME."
  (let* ((title (and (stringp title) (string-trim title)))
         (clean (and (stringp filename) (empv--clean-uri filename)))
         (base (and clean (file-name-nondirectory clean)))
         (base-no-ext (and base (file-name-sans-extension base))))
    (and title
         (not (string-empty-p title))
         (seq-some
          (lambda (candidate)
            (and (stringp candidate)
                 (not (string-empty-p candidate))
                 (string= title (string-trim candidate))))
          (list filename clean base base-no-ext)))))
(defun empv--playlist-item-filename-base (filename)
  "Return local `file-name-base' derived from FILENAME, or nil."
  (let* ((clean (and (stringp filename) (empv--clean-uri filename)))
         (local
          (cond
           ((not (stringp clean)) nil)
           ((string-prefix-p "file://" clean) (substring clean 7))
           ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" clean) nil)
           (t clean))))
    (when (and (stringp local)
               (not (string-empty-p local)))
      (let ((base (file-name-base local)))
        (unless (string-empty-p base)
          base)))))
(defun empv--playlist-item-display-text (item)
  "Return display text for playlist ITEM."
  (let* ((raw-title (alist-get 'title item))
         (filename (alist-get 'filename item))
         (clean-filename (and (stringp filename) (empv--clean-uri filename)))
         (cached-summary (and clean-filename
                              (gethash clean-filename empv--media-title-cache)))
         (fallback-title (or (empv--playlist-item-filename-base filename)
                             (thread-first
                               filename
                               empv--extract-empv-metadata-from-path
                               (plist-get :title))))
         (use-fallback-title (or (not (stringp raw-title))
                                 (string-empty-p (string-trim raw-title))
                                 (empv--playlist-item-title-is-filename-p raw-title filename)))
         (title (if use-fallback-title
                    fallback-title
                  (string-trim raw-title)))
         (artist (let ((raw-artist (alist-get 'artist item)))
                   (and (stringp raw-artist)
                        (not (string-empty-p (string-trim raw-artist)))
                        (string-trim raw-artist)))))
    (cond
     (artist
      (format "%s - %s" title artist))
     ;; mpv playlist items usually miss artist; reuse played-track summary cache.
     ((and (not use-fallback-title)
           (stringp cached-summary)
           (not (string-empty-p (string-trim cached-summary))))
      (string-trim cached-summary))
     (t
      (or title fallback-title "")))))
(defun empv--format-playlist-item (item)
  "Format given ITEM into a readable item.
INDEX is the place where the item appears in the playlist."
  (format
   "%s%s"
   (or (and (alist-get 'current item)
            (format "%s " empv--playlist-current-indicator)) "")
   (string-trim (empv--playlist-item-display-text item))))
(defun empv--playlist-items-starting-from-next (playlist)
  "Return PLAYLIST items, starting from next item after current one."
  (let* ((indexed
          (seq-map-indexed (lambda (item index) (map-insert item 'index index)) playlist))
         (len (length indexed))
         (current-idx
          (empv--seq-find-index (lambda (it) (alist-get 'current it)) indexed)))
    (if (or (<= len 1)
            (not current-idx))
        indexed
      (let ((start-idx (mod (1+ current-idx) len)))
        (append (seq-drop indexed start-idx)
                (seq-take indexed start-idx))))))
(cl-defun empv--completing-read-object
    (prompt objects &key (formatter #'identity) category group (sort? t) def multiple?)
  "`completing-read' with formatter and sort control.
Applies FORMATTER to every object in OBJECTS and propertizes
candidates with the actual object so that they can be retrieved
later by embark actions.
Also adds CATEGORY as metadata to each candidate, if given.
PROMPT passed to `completing-read' as is.
GROUP is the grouping function called with the each object and should
return a group string."
  (let* ((object-table
          (make-hash-table :test 'equal :size (length objects)))
         (object-strings
          (mapcar
           (lambda (object)
             (let ((formatted-object (funcall formatter object)))
               (puthash formatted-object object object-table)
               (propertize formatted-object 'empv-item object)))
           objects))
         (selected
          (funcall
           (if multiple? #'completing-read-multiple #'completing-read)
           (format "%s " prompt)
           (lambda (string predicate action)
             (if (eq action 'metadata)
                 `(metadata
                   ,(when category (cons 'category category))
                   ,(when group
                      (cons 'group-function
                            (lambda (cand transform)
                              (if transform
                                  cand
                                (funcall group (gethash cand object-table def))))))
                   ,@(unless sort?
                       '((display-sort-function . identity)
                         (cycle-sort-function . identity))))
               (complete-with-action
                action object-strings string predicate))))))
    (if multiple?
        (or (mapcar (lambda (it) (gethash it object-table)) selected) def)
      (gethash selected object-table (or def selected)))))
;;;; Interactive - Basics
(defun empv--playlist-file-p (uri)
  "Return non-nil when URI is a local playlist file."
  (and (not (file-remote-p uri))
       (file-exists-p uri)
       (member (downcase (or (file-name-extension uri) ""))
               '("m3u" "m3u8"))))
(defun empv--resume-state-normalize-number (value)
  "Parse numeric VALUE used in resume state."
  (cond
   ((numberp value) value)
   ((and (stringp value)
         (string-match-p "\\`[[:space:]]*[0-9]+[[:space:]]*\\'" value))
    (string-to-number value))
   (t nil)))
(defun empv--resume-state-playlist-files (playlist)
  "Extract filenames from mpv PLAYLIST object."
  (when (listp playlist)
    (delq nil
          (mapcar
           (lambda (item)
             (let ((filename (or (alist-get 'filename item nil nil #'equal)
                                 (alist-get "filename" item nil nil #'equal))))
               (when (and (stringp filename)
                           (not (string-empty-p (string-trim filename))))
                 filename)))
           playlist))))
(defun empv--resume-state-sync-property (property)
  "Synchronously read mpv PROPERTY with resume-state timeout."
  (empv--send-command-sync
   (list "get_property" property)
   empv-resume-state-sync-timeout))
(defun empv--capture-resume-state ()
  "Capture current playlist and playing index for resume."
  (when (empv--running?)
    (condition-case err
        (let* ((playlist-data (empv--resume-state-sync-property "playlist"))
               (playlist (empv--resume-state-playlist-files playlist-data))
               (playlist-pos (empv--resume-state-normalize-number
                              (empv--resume-state-sync-property "playlist-pos")))
               (path (empv--resume-state-sync-property "path"))
               (loop-file (empv--resume-state-sync-property "loop-file"))
               (loop-playlist (empv--resume-state-sync-property "loop-playlist")))
          (when playlist
            `((version . 1)
              (saved-at . ,(format-time-string "%FT%T%z"))
              (playlist . ,playlist)
              (playlist-pos . ,playlist-pos)
              (path . ,path)
              (loop-file . ,loop-file)
              (loop-playlist . ,loop-playlist)
              (random-mode . ,empv-playlist-random-mode))))
      (error
       (empv--dbg "Capture resume state failed: %S" err)
       nil))))
(defun empv--resume-state-build (playlist-data playlist-pos path
                                               &optional loop-file loop-playlist random-mode)
  "Build persisted resume state from PLAYLIST-DATA, PLAYLIST-POS and PATH."
  (let ((playlist (empv--resume-state-playlist-files playlist-data)))
    (when playlist
      `((version . 1)
        (saved-at . ,(format-time-string "%FT%T%z"))
        (playlist . ,playlist)
        (playlist-pos . ,(empv--resume-state-normalize-number playlist-pos))
        (path . ,path)
        (loop-file . ,loop-file)
        (loop-playlist . ,loop-playlist)
        (random-mode . ,random-mode)))))
(defun empv--capture-resume-state-async (callback)
  "Capture current resume state asynchronously and pass it to CALLBACK."
  (when (empv--running?)
    (empv--let-properties '(playlist playlist-pos path loop-file loop-playlist)
      (funcall callback
               (empv--resume-state-build
                .playlist .playlist-pos .path
                .loop-file .loop-playlist
                empv-playlist-random-mode)))))
(defun empv--resume-state-write (state)
  "Write resume STATE to disk."
  (when state
    (condition-case err
        (let ((path (expand-file-name empv-resume-state-file)))
          (when-let ((dir (file-name-directory path)))
            (make-directory dir t))
          (with-temp-file path
            (insert (json-encode state)))
          t)
      (error
       (empv--dbg "Write resume state failed: %S" err)
       nil))))
(defun empv--persist-resume-state (state)
  "Persist STATE and refresh in-memory resume cache."
  (when (and state (alist-get 'playlist state))
    (setq empv--resume-last-state state)
    (unless (equal state empv--resume-last-written-state)
      (when (and (empv--resume-state-write state)
                 (empv--write-last-playlist-m3u (alist-get 'playlist state)))
        (setq empv--resume-last-written-state (copy-tree state))))
    state))
(defun empv--resume-state-read ()
  "Read resume state from disk."
  (let* ((path (expand-file-name empv-resume-state-file))
         (legacy-path (expand-file-name "empv/resume-state.el" user-emacs-directory))
         (source (cond
                  ((file-exists-p path) path)
                  ((file-exists-p legacy-path) legacy-path)
                  (t nil))))
    (when source
      (condition-case err
          (with-temp-buffer
            (insert-file-contents source)
            (if (string-suffix-p ".json" source)
                (let ((parsed (json-parse-buffer
                               :object-type 'alist
                               :array-type 'list
                               :false-object :json-false
                               :null-object nil)))
                  (mapcar
                   (lambda (cell)
                     (cons (intern (symbol-name (car cell)))
                           (empv--normalize-json-bool (cdr cell))))
                   parsed))
              (read (current-buffer))))
        (error
         (empv--dbg "Read resume state failed: %S" err)
         nil)))))
(defun empv--resume-state-target-index (state playlist)
  "Resolve target playlist index from STATE and PLAYLIST."
  (let* ((len (length playlist))
         (saved-pos (empv--resume-state-normalize-number
                     (alist-get 'playlist-pos state)))
         (saved-path (alist-get 'path state))
         (index (and (numberp saved-pos)
                     (>= saved-pos 0)
                     (< saved-pos len)
                     saved-pos)))
    (or index
        (and (stringp saved-path)
             (cl-position saved-path playlist
                          :test (lambda (left right)
                                  (and (stringp left)
                                       (stringp right)
                                       (or (string= left right)
                                           (string= (empv--clean-uri left)
                                                    (empv--clean-uri right)))))))
        0)))
(defun empv--last-playlist-file ()
  "Return the fixed last playlist file path."
  (expand-file-name "empv_last.m3u" empv-playlist-dir))
(defun empv--write-last-playlist-m3u (playlist)
  "Persist PLAYLIST entries to `empv_last.m3u'."
  (when (and (listp playlist) playlist)
    (condition-case err
        (let ((target (empv--last-playlist-file)))
          (when-let ((dir (file-name-directory target)))
            (make-directory dir t))
          (with-temp-file target
            (insert (mapconcat #'identity playlist "\n"))
            (insert "\n"))
          t)
      (error
       (empv--dbg "Write empv_last.m3u failed: %S" err)
       nil))))
(defun empv--save-resume-state (&optional _)
  "Persist current playback state for `empv-resume'."
  (empv--persist-resume-state
   (or (empv--capture-resume-state) empv--resume-last-state)))
(defun empv--save-resume-state-async ()
  "Persist current playback state asynchronously when mpv is alive."
  (if (empv--running?)
      (empv--capture-resume-state-async #'empv--persist-resume-state)
    (empv--persist-resume-state empv--resume-last-state)))
(defun empv--save-resume-state-on-stop (state)
  "Persist resume state when player STATE becomes stopped."
  (if (eq state 'stopped)
      (unless (timerp empv--resume-save-timer)
        (setq empv--resume-save-timer
              (run-with-idle-timer
               (max 0 (if (numberp empv-resume-state-stop-save-delay)
                          empv-resume-state-stop-save-delay
                        0))
               nil
               (lambda ()
                 (setq empv--resume-save-timer nil)
                 (empv--save-resume-state-async)))))
    (when (timerp empv--resume-save-timer)
      (cancel-timer empv--resume-save-timer)
      (setq empv--resume-save-timer nil))))
(defun empv--replace-playlist-from-list (playlist)
  "Replace mpv playlist with PLAYLIST entries."
  (when (listp playlist)
    (let ((uris
           (seq-filter
            (lambda (uri)
              (and (stringp uri)
                   (not (string-empty-p (string-trim uri)))))
            playlist)))
      (if (null uris)
          (empv--cmd 'playlist-clear)
        (empv--cmd 'loadfile `(,(car uris) replace))
        (dolist (uri (cdr uris))
          (empv--cmd 'loadfile `(,uri append)))))))
(defun empv--find-files-1 (path extensions &optional depth)
  "Find files with given EXTENSIONS under given PATH.
DEPTH limits how deep to search in subdirectories."
  (let* ((max-depth (or depth empv-max-directory-search-depth))
         (path (file-name-as-directory (expand-file-name path)))
         (base-depth (empv--count-slashes (directory-file-name path)))
         (extensions-key
          (or (gethash extensions empv--find-files-extension-key-cache)
              (let ((normalized
                     (sort (mapcar (lambda (ext)
                                     (downcase (format "%s" ext)))
                                   (copy-sequence extensions))
                           #'string<)))
                (puthash extensions normalized empv--find-files-extension-key-cache)
                normalized)))
         (ext-regexp
          (or (gethash extensions-key empv--find-files-extension-regexp-cache)
              (let ((regexp (concat "\\." (regexp-opt extensions-key t) "\\'")))
                (puthash extensions-key regexp empv--find-files-extension-regexp-cache)
                regexp)))
         (scanned-dirs 0)
         (progress-step (and (integerp empv-file-scan-progress-step)
                             (> empv-file-scan-progress-step 0)
                             empv-file-scan-progress-step))
         (progress-min-interval (if (numberp empv-file-scan-progress-min-interval)
                                    (max 0.0 empv-file-scan-progress-min-interval)
                                  0.0))
         (yield-step (and (integerp empv-file-scan-yield-step)
                          (> empv-file-scan-yield-step 0)
                          empv-file-scan-yield-step))
         (max-dirs (and (integerp empv-file-scan-max-directories)
                        (> empv-file-scan-max-directories 0)
                        empv-file-scan-max-directories))
         (last-progress-at 0.0)
         (path-label (abbreviate-file-name path))
         (depth-predicate
          (lambda (dir)
            (setq scanned-dirs (1+ scanned-dirs))
            (when (and max-dirs (> scanned-dirs max-dirs))
              (user-error "目录扫描超过上限 %d：%s" max-dirs path-label))
            (empv--maybe-yield scanned-dirs yield-step)
            (when (and progress-step
                       (not noninteractive)
                       (= (% scanned-dirs progress-step) 0))
              (let ((now (float-time)))
                (when (>= (- now last-progress-at) progress-min-interval)
                  (setq last-progress-at now)
                  (message "empv: 扫描中 %s（已扫描目录 %d，C-g 可取消）"
                           path-label scanned-dirs))))
            (< (- (empv--count-slashes dir) base-depth)
               max-depth)))
         (ttl empv-file-scan-cache-ttl)
         (cache-enabled (and ttl (> ttl 0)))
         (path-mtime (and cache-enabled
                          (file-attribute-modification-time
                           (file-attributes path))))
         (cache-key (and cache-enabled
                         (list path max-depth extensions-key)))
         (cached (and cache-enabled (gethash cache-key empv--find-files-cache)))
         (cached-files nil)
         (cached-at nil)
         (cached-mtime nil)
         (cached-ttl nil)
         (fresh? nil))
    (when cached
      (setq cached-files (plist-get cached :files))
      (setq cached-at (plist-get cached :cached-at))
      (setq cached-mtime (plist-get cached :path-mtime))
      (setq cached-ttl (or (plist-get cached :ttl) ttl))
      (setq fresh? (and (listp cached-files)
                        (numberp cached-at)
                        (numberp cached-ttl)
                        (> cached-ttl 0)
                        (<= (- (float-time) cached-at) cached-ttl)
                        (equal cached-mtime path-mtime))))
    (if fresh?
        cached-files
      (let ((files
             (condition-case nil
                 (directory-files-recursively path ext-regexp nil depth-predicate)
               (quit
                (user-error "目录扫描已取消：%s" path-label)))))
        (when (and progress-step (not noninteractive) (>= scanned-dirs progress-step))
          (message "empv: 扫描完成 %s（目录 %d，文件 %d）"
                   path-label scanned-dirs (length files)))
        (when cache-enabled
          (let ((effective-ttl (empv--file-scan-cache-ttl-for-count (length files) ttl)))
            (empv--bounded-puthash
             cache-key
             `(:files ,files
               :cached-at ,(float-time)
               :path-mtime ,path-mtime
               :ttl ,effective-ttl)
             empv--find-files-cache
             empv-file-scan-cache-max-size)))
        files))))
(defun empv--count-slashes (path)
  "Count the number of slashes in PATH."
  (seq-count (lambda (c) (eq c ?/)) path))
(defun empv--file-scan-cache-ttl-for-count (count default-ttl)
  "Return effective scan-cache TTL for COUNT files.
Falls back to DEFAULT-TTL when hot/cold split is disabled."
  (if (not (and (numberp default-ttl) (> default-ttl 0)))
      nil
    (let ((threshold empv-file-scan-cache-hot-threshold))
      (if (not (and (integerp threshold) (> threshold 0) (numberp count)))
          default-ttl
        (let ((hot? (>= count threshold))
              (hot-ttl empv-file-scan-cache-ttl-hot)
              (cold-ttl empv-file-scan-cache-ttl-cold))
          (cond
           ((and hot? (numberp hot-ttl) (> hot-ttl 0)) hot-ttl)
           ((and (not hot?) (numberp cold-ttl) (> cold-ttl 0)) cold-ttl)
           (t default-ttl)))))))
(defun empv--find-files (path extensions &optional depth)
  "Like `empv--find-files-1' but PATH can be a list."
  (if (listp path)
      (seq-mapcat
       (lambda (it) (empv--find-files-1 it extensions depth))
       (seq-filter (lambda (it) (file-directory-p it)) path))
    (empv--find-files-1 path extensions depth)))
(defun empv--select-file (prompt path extensions &optional depth)
  "Select a file interactively under given PATH.
Only searches for files with given EXTENSIONS.
PROMPT is shown to user while selecting.
Limit directory traversal at most DEPTH levels.  By default it's
`empv-max-directory-search-depth'."
  (expand-file-name
   (empv--completing-read-object
    prompt
    (empv--find-files path extensions depth)
    :formatter #'abbreviate-file-name
    :category 'file)))
(defun empv--playable-extensions (&optional include-playlists?)
  "Return cached playable extension list.
When INCLUDE-PLAYLISTS? is non-nil, include playlist formats."
  (let* ((key (if include-playlists? t nil))
         (entry (gethash key empv--playable-extensions-cache))
         (audio empv-audio-file-extensions)
         (video empv-video-file-extensions))
    (if (and entry
             (equal (plist-get entry :audio) audio)
             (equal (plist-get entry :video) video))
        (plist-get entry :value)
      (let ((value (delete-dups
                    (append (copy-sequence audio)
                            (copy-sequence video)
                            (if include-playlists? '("m3u" "m3u8") nil)))))
        (puthash key
                 (list :audio (copy-tree audio)
                       :video (copy-tree video)
                       :value value)
                 empv--playable-extensions-cache)
        value))))
(defun empv--collect-play-paths (paths &optional recursively?)
  "Expand PATHS into a playable path list for empv.
When RECURSIVELY? is non-nil, marked directories are scanned recursively."
  (let* ((extensions (empv--playable-extensions t))
         (depth (if recursively? empv-max-directory-search-depth 1))
         (results nil)
         (seen (make-hash-table :test 'equal)))
    (dolist (path paths)
      (cond
       ((file-remote-p path)
        (unless (gethash path seen)
          (puthash path t seen)
          (push path results)))
       ((file-directory-p path)
        (dolist (file (empv--find-files path extensions depth))
          (unless (gethash file seen)
            (puthash file t seen)
            (push file results))))
       ((file-exists-p path)
        (let ((full-path (expand-file-name path)))
          (unless (gethash full-path seen)
            (puthash full-path t seen)
            (push full-path results))))))
    (nreverse results)))
(defun empv--dired-rectangle-files ()
  "Return file paths on lines covered by active dired rectangle.
When rectangle mark mode is not active or region is inactive, return nil."
  (when (and (bound-and-true-p rectangle-mark-mode)
             (use-region-p))
    (save-excursion
      (let* ((start (min (region-beginning) (region-end)))
             (end (max (region-beginning) (region-end)))
             (end-marker (copy-marker end))
             (files nil)
             (done nil))
        (goto-char start)
        (beginning-of-line)
        (while (and (<= (point) end-marker)
                    (not done))
          (when-let ((file (dired-get-filename nil t)))
            (push file files))
          (setq done (= (forward-line 1) 1)))
        (set-marker end-marker nil)
        (delete-dups (nreverse files))))))
(defun empv--dired-selected-files ()
  "Return selected dired files for `empv-play'.
If rectangle mark is active, always use rectangle-selected lines."
  (if (and (bound-and-true-p rectangle-mark-mode)
           (use-region-p))
      (or (empv--dired-rectangle-files) '())
    (dired-get-marked-files)))
(defun empv--interactive-play-targets ()
  "Build interactive args for `empv-play'."
  (if (derived-mode-p 'dired-mode)
      (let* ((files (empv--dired-selected-files))
             (targets (empv--collect-play-paths files current-prefix-arg)))
        (unless targets
          (user-error "No playable files found in marked dired items"))
        (list (if (= (length targets) 1)
                  (car targets)
                targets)
              t))
    (list (read-file-name "Play file: " nil nil t) t)))
(defun empv-playlist-play (item)
  "Play selected playlist ITEM."
  (empv--cmd-seq
   ('playlist-play-index (alist-get 'index item))
   ('set_property '(pause :json-false))))
(defun empv--playlist-apply (fn &rest args)
  "Call FN with the current playlist, and the extra ARGS.
Example:
 (empv--playlist-apply
  (lambda (playlist arg1 arg2)
   (message \"Got a playlist with %d songs!\" (length playlist))))"
  (empv--let-properties '(playlist)
    (let ((files (mapcar (lambda (it) (alist-get 'filename it)) .playlist)))
      (apply fn files args))))
(defun empv--playlist-save-to-file (playlist &optional filename)
  "Save the PLAYLIST content to FILENAME."
  (with-temp-buffer
    (insert (mapconcat #'identity playlist "\n"))
    (let* ((pl-name-regex "empv-playlist-\\(?1:[[:digit:]]+\\)\\.m3u")
           (files (directory-files empv-playlist-dir nil "empv-playlist-\\(?1:[[:digit:]]+\\)\\.m3u"))
           (pl-last (when files (file-name-sans-extension (car (last files)))))
           (num (if pl-last (1+ (string-to-number (if (string-match pl-name-regex pl-last) (match-string 1 pl-last) "0"))) 0))
           (filename (or filename (expand-file-name (format "empv-playlist-%d.m3u" num) empv-playlist-dir))))
      (write-file filename))))
;;;; Interactive - Misc
(defun empv--format-clock (it)
  (format "%02d:%02d" (floor (/ it 60)) (% (floor it) 60)))
(defun empv--format-chapter (chapter-list chapter time-pos duration)
  ;; NOTE The documentation says current chapter should be marked in
  ;; chapter-list but it was not in my case. Hence, I use chapter
  ;; property to get which chapter we are currently on.
  (let* ((current-chapter (nth chapter chapter-list))
         (next-chapter (nth (1+ chapter) chapter-list))
         (chapter-time (alist-get 'time current-chapter))
         (next-chapter-time (alist-get 'time next-chapter))
         (current-chapter-time-pos (when (and (numberp time-pos) (numberp chapter-time))
                                     (- time-pos chapter-time)))
         (current-chapter-duration (when (and (numberp chapter-time)
                                              (or (numberp next-chapter-time)
                                                  (numberp duration)))
                                     (- (or next-chapter-time duration) chapter-time))))
    (if (and (numberp current-chapter-time-pos)
             (numberp current-chapter-duration)
             (> current-chapter-duration 0))
        (format
         "(%s: %s, %s of %s (%d%%))"
         (propertize "Chapter" 'face 'italic)
         (propertize (format "%s" (alist-get 'title current-chapter chapter)) 'face 'underline)
         (empv--format-clock current-chapter-time-pos)
         (empv--format-clock current-chapter-duration)
         (* (/ current-chapter-time-pos current-chapter-duration) 100))
      "")))
(defun empv-playlist--with-window-state-preserved (buf fn)
  "Call FN in BUF and preserve point/start for windows showing BUF."
  (let ((windows (get-buffer-window-list buf nil t)))
    (with-current-buffer buf
      (let ((states
             (mapcar (lambda (win)
                       (list win (window-point win) (window-start win)))
                     windows)))
        (save-excursion
          (funcall fn))
        (dolist (state states)
          (pcase-let ((`(,win ,point ,start) state))
            (when (and (window-live-p win)
                       (eq (window-buffer win) buf))
              (set-window-start win start t)
              (set-window-point
               win
               (max (point-min)
                    (min point (point-max)))))))))))
(defun empv-playlist--profile-log (label start-time &rest fields)
  "Log playlist profiling LABEL from START-TIME with FIELDS when enabled."
  (when empv-playlist-profile-refresh
    (empv--dbg "playlist profile %s: %.3fs %S"
               label
               (- (float-time) start-time)
               fields)))
(defun empv-playlist--visible-buffer ()
  "Return playlist buffer when it is visible."
  (when-let ((buf (get-buffer empv-playlist-buffer-name)))
    (and (seq-some
          (lambda (win)
            (and (eq (window-buffer win) buf)
                 (empv-playlist--frame-refresh-allowed-p
                  (window-frame win))))
          (get-buffer-window-list buf nil t))
         buf)))
(defun empv-playlist--frame-refresh-allowed-p (frame)
  "Return non-nil when playlist UI work is allowed for FRAME."
  (and (frame-live-p frame)
       (frame-visible-p frame)
       (or (not (display-graphic-p frame))
           (eq (frame-focus-state frame) t))))
(defun empv-playlist--focused-p ()
  "Return non-nil when playlist buffer is selected in current window."
  (let ((buf (get-buffer empv-playlist-buffer-name))
        (win (selected-window)))
    (and buf
         (eq (window-buffer win) buf)
         (empv-playlist--frame-refresh-allowed-p
          (window-frame win)))))
(defun empv-playlist--ui-refresh-allowed-p ()
  "Return non-nil when playlist UI refresh is currently allowed."
  (or empv-playlist--initializing
      (empv-playlist--focused-p)))
(defun empv-playlist--mark-header-dirty ()
  "Mark playlist header as needing refresh."
  (setq empv-playlist--header-dirty t)
  (when (empv-playlist--ui-refresh-allowed-p)
    (empv-playlist--schedule-idle
     'empv-playlist--header-refresh-timer
     empv-playlist-header-refresh-delay
     (lambda ()
       (when-let ((buf (get-buffer empv-playlist-buffer-name)))
         (with-current-buffer buf
           (when (and empv-playlist--header-dirty
                      (empv-playlist--ui-refresh-allowed-p))
             (empv-playlist--update-header-line t))))))))
(defun empv-playlist--mark-ui-dirty ()
  "Mark playlist rows and header as needing refresh."
  (setq empv-playlist--ui-dirty t)
  (empv-playlist--mark-header-dirty))
(defun empv-playlist--mark-rows-dirty (ids)
  "Queue playlist row IDS for incremental refresh."
  (if (empv-playlist--ui-refresh-allowed-p)
      (dolist (id ids)
        (when (numberp id)
          (cl-pushnew id empv-playlist--dirty-row-ids :test #'eql)))
    (setq empv-playlist--dirty-row-ids nil
          empv-playlist--full-ui-refresh-needed t)))
(defun empv-playlist--visible-row-id-set ()
  "Return a hash set of row ids near the currently visible window."
  (when (eq major-mode 'empv-playlist-mode)
    (save-excursion
      (let ((margin (max 0 empv-playlist-visible-row-margin))
            (ids (make-hash-table :test 'eql)))
        (goto-char (window-start))
        (vertical-motion (- margin))
        (beginning-of-line)
        (catch 'done
          (dotimes (_ (+ (window-body-height) (* 2 margin)))
            (when-let ((id (tabulated-list-get-id)))
              (when (numberp id)
                (puthash id t ids)))
            (unless (= (forward-line 1) 0)
              (throw 'done nil))))
        ids))))
(defun empv-playlist--dirty-rows-local-p (ids)
  "Return non-nil when dirty IDS are within current visible window neighborhood."
  (if (null ids)
      t
    (when-let ((visible-ids (empv-playlist--visible-row-id-set)))
      (seq-every-p (lambda (id)
                     (and (numberp id)
                          (gethash id visible-ids)))
                   ids))))
(defun empv-playlist--entry-by-id (id)
  "Return rendered entry pair for playlist row ID."
  (when-let* ((file (and (numberp id) (gethash id empv-playlist--id-to-file)))
              (vec (gethash file empv-playlist--file-to-vec)))
    (list id vec)))
(defun empv-playlist--goto-row-id (id)
  "Move point to rendered playlist row ID and return non-nil on success."
  (when-let ((marker (gethash id empv-playlist--row-marker-table)))
    (when (marker-buffer marker)
      (goto-char marker)
      (when (equal (tabulated-list-get-id) id)
        (beginning-of-line)
        t))))
(defun empv-playlist--recenter-row-at-point ()
  "Recenter the playlist window around point when the buffer is visible."
  (when-let ((win (get-buffer-window (current-buffer) t)))
    (set-window-point win (point))
    (with-selected-window win
      (recenter))))
(defun empv-playlist--clear-pending-jump ()
  "Clear deferred playlist jump state."
  (setq empv-playlist--pending-jump-id nil
        empv-playlist--pending-jump-silent nil))
(defun empv-playlist--queue-jump-to-entry (entry-id silent)
  "Defer locating ENTRY-ID until chunked rendering reaches it."
  (setq empv-playlist--pending-jump-id entry-id
        empv-playlist--pending-jump-silent silent)
  (empv-playlist--schedule-render-progress))
(defun empv-playlist--render-progress-complete-p ()
  "Return non-nil when all visible playlist rows have been rendered."
  (and (integerp empv-playlist--render-progress-count)
       (>= empv-playlist--render-progress-count
           (empv-playlist--visible-entry-count))))
(defun empv-playlist--complete-pending-jump (&optional final)
  "Try to complete a deferred playlist jump.
When FINAL is non-nil, clear the pending jump if the target row still is not
visible."
  (when empv-playlist--pending-jump-id
    (cond
     ((empv-playlist--goto-row-id empv-playlist--pending-jump-id)
      (empv-playlist--recenter-row-at-point)
      (empv-playlist--clear-pending-jump)
      t)
     (final
      (unless empv-playlist--pending-jump-silent
        (message "empv: Current entry is not visible in this view"))
      (empv-playlist--clear-pending-jump)
      nil)
     (t nil))))
(defun empv-playlist--clear-row-markers ()
  "Clear cached row markers."
  (maphash (lambda (_ marker)
             (when (markerp marker)
               (set-marker marker nil)))
           empv-playlist--row-marker-table)
  (clrhash empv-playlist--row-marker-table))
(defun empv-playlist--index-visible-row-markers ()
  "Rebuild visible row marker cache for current playlist buffer."
  (empv-playlist--clear-row-markers)
  (save-excursion
    (goto-char (point-min))
    (while (< (point) (point-max))
      (when-let ((id (tabulated-list-get-id)))
        (when (numberp id)
          (puthash id (copy-marker (line-beginning-position))
                   empv-playlist--row-marker-table)))
      (forward-line 1))))
(defun empv-playlist--reset-ui-caches ()
  "Reset transient UI caches used by incremental playlist rendering."
  (setq empv-playlist--dirty-row-ids nil
        empv-playlist--ui-dirty nil
        empv-playlist--full-ui-refresh-needed nil
        empv-playlist--header-dirty nil)
  (empv-playlist--clear-row-markers))
(defun empv-playlist--clear-view-caches ()
  "Clear playlist row caches that are only useful while the view is active."
  (setq empv-playlist--entries-cache nil
        empv-playlist--fetch-queue nil
        empv-playlist--render-progress-count nil
        empv-playlist--render-stale nil
        empv-playlist--marked-ids nil)
  (clrhash empv-playlist--file-to-vec)
  (clrhash empv-playlist--file-to-info)
  (clrhash empv-playlist--id-to-file)
  (clrhash empv-playlist--probe-file-to-files)
  (empv-playlist--invalidate-visible-cache)
  (empv-playlist--reset-ui-caches)
  (empv-playlist--clear-pending-jump))
(defun empv-playlist--clear-buffer-content ()
  "Erase playlist buffer contents if the playlist buffer is alive."
  (when-let ((buf (get-buffer empv-playlist-buffer-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (setq tabulated-list-entries nil
              header-line-format nil)
        (erase-buffer)))))
(defun empv-playlist--flush-dirty-rows ()
  "Try to flush queued dirty rows incrementally.
Return non-nil when no full repaint is needed."
  (let ((ids (delete-dups (delq nil (copy-sequence empv-playlist--dirty-row-ids)))))
    (cond
     ((null ids)
      t)
     ((not (empv-playlist--dirty-rows-local-p ids))
      nil)
     ((empv-playlist--refresh-rows-if-visible ids)
      (setq empv-playlist--dirty-row-ids nil)
      t)
     (t nil))))
(defun empv-playlist--flush-deferred-ui ()
  "Flush deferred playlist UI updates when current mode is active."
  (when (eq major-mode 'empv-playlist-mode)
    (when empv-playlist--header-dirty
      (setq empv-playlist--header-dirty nil)
      (empv-playlist--update-header-line t))
    (when empv-playlist--ui-dirty
      (if empv-playlist--full-ui-refresh-needed
          (progn
            (setq empv-playlist--dirty-row-ids nil
                  empv-playlist--ui-dirty nil
                  empv-playlist--full-ui-refresh-needed nil)
            (empv-playlist--render-entries))
        (if (empv-playlist--flush-dirty-rows)
            (setq empv-playlist--ui-dirty nil)
          (setq empv-playlist--dirty-row-ids nil
                empv-playlist--ui-dirty nil)
          (empv-playlist--render-entries))))))
(defun empv-playlist--maybe-flush-ui-on-focus (&rest _)
  "Flush deferred playlist UI updates when playlist buffer gains focus."
  (when (get-buffer empv-playlist-buffer-name)
    (empv-playlist--ensure-observers))
  (when (and empv-playlist--initialized
             (empv-playlist--focused-p))
    (when-let ((buf (get-buffer empv-playlist-buffer-name)))
      (with-current-buffer buf
        (empv-playlist--apply-pending-runtime-updates)
        (empv-playlist--flush-deferred-ui)
        (empv-playlist--fetch-next-worker)))))
(defun empv-playlist--render-window-limit ()
  "Return number of playlist rows to render right now."
  (let* ((entries (empv-playlist--visible-entries))
         (count (length entries)))
    (if (and (integerp empv-playlist-initial-render-limit)
             (> empv-playlist-initial-render-limit 0)
             (> count empv-playlist-initial-render-limit))
        empv-playlist-initial-render-limit
      count)))
(defun empv-playlist--visible-entries-window (&optional limit)
  "Return visible playlist entries optionally capped by LIMIT."
  (let ((entries (empv-playlist--visible-entries)))
    (if (and (integerp limit) (>= limit 0))
        (seq-take entries limit)
      entries)))
(defun empv-playlist--render-next-chunk ()
  "Render one more chunk of playlist rows after initial fast paint."
  (when-let ((buf (get-buffer empv-playlist-buffer-name)))
    (with-current-buffer buf
      (let* ((entries (empv-playlist--visible-entries))
             (total (length entries))
             (already (or empv-playlist--render-progress-count 0))
             (chunk-size (max 1 empv-playlist-render-chunk-size))
             (next-count (min total (+ already chunk-size))))
        (cond
         ((or (not (eq major-mode 'empv-playlist-mode))
              (<= next-count already))
          (setq empv-playlist--render-progress-count total)
          (empv-playlist--complete-pending-jump t))
         (t
          (let ((new-entries (seq-subseq entries already next-count)))
            (setq empv-playlist--render-progress-count next-count)
            (empv-playlist--with-window-state-preserved
             buf
             (lambda ()
               (goto-char (point-max))
               (let ((inhibit-read-only t))
                 (dolist (entry new-entries)
                   (let ((id (car entry)))
                     (puthash id (copy-marker (point)) empv-playlist--row-marker-table)
                     (funcall tabulated-list-printer id (cadr entry))))))))
            (empv-playlist--complete-pending-jump)
            (when (< next-count total)
              (empv-playlist--schedule-idle
               'empv-playlist--render-progress-timer
               empv-playlist-render-chunk-delay
               #'empv-playlist--render-next-chunk))
            (when (>= next-count total)
              (empv-playlist--complete-pending-jump t))))))))
(defun empv-playlist--schedule-render-progress ()
  "Continue playlist rendering in background chunks when needed."
  (when (and (integerp empv-playlist--render-progress-count)
             (< empv-playlist--render-progress-count
                (empv-playlist--visible-entry-count)))
    (empv-playlist--schedule-idle
     'empv-playlist--render-progress-timer
     empv-playlist-render-chunk-delay
     #'empv-playlist--render-next-chunk)))
(defun empv-playlist--schedule-metadata-ui-refresh ()
  "Coalesce metadata-driven UI updates into one deferred refresh."
  (empv-playlist--mark-ui-dirty)
  (when (empv-playlist--ui-refresh-allowed-p)
    (empv-playlist--schedule-idle
     'empv-playlist--metadata-refresh-timer
     empv-playlist-metadata-ui-refresh-delay
     (lambda ()
       (when-let ((buf (get-buffer empv-playlist-buffer-name)))
         (with-current-buffer buf
           (when (empv-playlist--ui-refresh-allowed-p)
             (empv-playlist--flush-deferred-ui))))))))
(defun empv-playlist--schedule-idle (timer-var delay fn)
  "Schedule FN once after DELAY using TIMER-VAR."
  (unless (symbol-value timer-var)
    ;; Be defensive against invalid custom values so timer callbacks do not
    ;; crash long-running playback sessions.
    (set timer-var
         (run-with-idle-timer
          (max 0 (if (numberp delay) delay 0)) nil
          (lambda ()
            (set timer-var nil)
            (funcall fn))))))
(defun empv-playlist--cancel-refresh-build ()
  "Cancel pending chunked playlist entry rebuild."
  (setq empv-playlist--refresh-build-generation
        (1+ empv-playlist--refresh-build-generation))
  (when (timerp empv-playlist--refresh-build-timer)
    (cancel-timer empv-playlist--refresh-build-timer))
  (setq empv-playlist--refresh-build-timer nil))
(defun empv-playlist--soft-refresh ()
  "Refresh the UI only when idle to prevent lag."
  (empv-playlist--mark-ui-dirty)
  (when (empv-playlist--ui-refresh-allowed-p)
    (empv-playlist--schedule-idle
     'empv-playlist--refresh-timer 0.5
     (lambda ()
       (when-let ((buf (get-buffer empv-playlist-buffer-name)))
         (with-current-buffer buf
           (when (empv-playlist--ui-refresh-allowed-p)
             (empv-playlist--flush-deferred-ui))))))))
(defun empv-playlist--replace-visible-entry (id entry)
  "Replace visible row ID with ENTRY in current playlist buffer.
Return non-nil when row is found and updated."
  (when-let ((marker (gethash id empv-playlist--row-marker-table)))
    (when (marker-buffer marker)
      (save-excursion
        (goto-char marker)
        (when (equal (tabulated-list-get-id) id)
          (let ((inhibit-read-only t))
            (tabulated-list-delete-entry)
            (set-marker marker (point))
            (funcall tabulated-list-printer (car entry) (cadr entry))
            t))))))
(defun empv-playlist--refresh-rows-if-visible (ids)
  "Refresh visible IDS in-place when playlist buffer is on screen.
Return t when row refresh succeeds or is unnecessary.
Return nil when caller should fallback to full refresh."
  (let ((uniq-ids (delete-dups (delq nil (copy-sequence ids)))))
    (unless empv-playlist-row-refresh-enabled
      (setq uniq-ids '(force-full-refresh)))
    (if (null uniq-ids)
        t
      (when-let ((buf (get-buffer empv-playlist-buffer-name)))
        (if (not (empv-playlist--ui-refresh-allowed-p))
            t
          (with-current-buffer buf
            (if (not (eq major-mode 'empv-playlist-mode))
                nil
              (let ((ok t))
                (dolist (id uniq-ids)
                  (when-let ((entry (empv-playlist--entry-by-id id)))
                    (unless (empv-playlist--replace-visible-entry id entry)
                      (setq ok nil))))
                ok))))))))
(defun empv-playlist--parse-number (value)
  "Parse VALUE into a number if possible."
  (cond
   ((numberp value) value)
   ((and (stringp value)
         (string-match-p "\\`[[:space:]]*[0-9]+\\(?:\\.[0-9]+\\)?[[:space:]]*\\'" value))
    (string-to-number value))
   (t nil)))
(defun empv-playlist--format-duration (seconds)
  "Format SECONDS as mm:ss or hh:mm:ss."
  (if (and (numberp seconds) (>= seconds 0))
      (let* ((total (floor seconds))
             (h (/ total 3600))
             (m (% (/ total 60) 60))
             (s (% total 60)))
        (if (> h 0)
            (format "%02d:%02d:%02d" h m s)
          (format "%02d:%02d" m s)))
    "--:--"))
(defun empv-playlist--player-state-key (pause paused-for-cache)
  "Return normalized player state symbol from PAUSE and PAUSED-FOR-CACHE."
  (cond
   ((eq paused-for-cache t) 'buffering)
   ((eq pause t) 'paused)
   (t 'playing)))
(defun empv-playlist--status-prefix (state)
  "Return status prefix label from STATE."
  (let ((prefix (alist-get 'status empv-playlist-header-prefixes)))
    (if (and (listp prefix)
             (stringp (nth 0 prefix))
             (stringp (nth 1 prefix))
             (stringp (nth 2 prefix)))
        (pcase state
          ('playing (nth 0 prefix))
          ('paused (nth 1 prefix))
          (_ (nth 2 prefix)))
      (or prefix "Status"))))
(defun empv-playlist--playback-mode-label (shuffle loop-playlist loop-file)
  "Return playback mode label from SHUFFLE, LOOP-PLAYLIST and LOOP-FILE."
  (let ((shuffle? (empv-playlist--truthy shuffle))
        (playlist-loop? (empv-playlist--truthy loop-playlist))
        (single-loop? (empv-playlist--truthy loop-file))
        (normal-label (or (alist-get 'normal empv-playlist-header-playback-mode-labels) "N"))
        (shuffle-label (or (alist-get 'shuffle empv-playlist-header-playback-mode-labels) "R"))
        (single-loop-label (or (alist-get 'single-loop empv-playlist-header-playback-mode-labels) "S"))
        (playlist-loop-label (or (alist-get 'playlist-loop empv-playlist-header-playback-mode-labels) "P"))
        (parts nil))
    (when single-loop?
      (push single-loop-label parts))
    (when playlist-loop?
      (push playlist-loop-label parts))
    (when shuffle?
      (push shuffle-label parts))
    (if parts
        (mapconcat #'identity (nreverse parts) "")
      normal-label)))
(defun empv-playlist--truthy (value)
  "Whether VALUE represents enabled/true in mpv terms."
  (not (or (null value)
           (eq value :json-false)
           (equal value "no")
           (equal value 'no)
           (equal value 0))))
(defun empv-playlist--header-prefix (key &optional runtime)
  "Return configured KEY prefix for playlist header.
RUNTIME is used for dynamic prefix selection."
  (let ((prefix (alist-get key empv-playlist-header-prefixes)))
    (cond
     ((and (eq key 'status) runtime)
      (empv-playlist--status-prefix
       (empv-playlist--player-state-key
        (alist-get 'pause runtime)
        (alist-get 'paused-for-cache runtime))))
     ((and (eq key 'volume)
           (listp prefix)
           (stringp (car prefix))
           (stringp (cadr prefix)))
      (if (empv-playlist--truthy (alist-get 'mute runtime))
          (cadr prefix)
        (car prefix)))
     (t
      (or prefix (symbol-name key))))))
(defun empv-playlist--escape-mode-line-text (text)
  "Escape TEXT for mode-line/header-line rendering."
  (replace-regexp-in-string "%" "%%" (format "%s" text) t t))
(defun empv-playlist--header-item-text (key value &optional runtime)
  "Render a header KEY and VALUE text pair.
RUNTIME is used for dynamic prefix selection."
  (let ((prefix (empv-playlist--header-prefix key runtime)))
    (format "%s:%s"
            (empv-playlist--escape-mode-line-text prefix)
            (empv-playlist--escape-mode-line-text value))))
(defun empv-playlist--header-items-effective ()
  "Return effective header items list."
  empv-playlist-header-items)
(defun empv-playlist--runtime-properties-from-header-items (&optional header-items)
  "Return runtime property list needed by HEADER-ITEMS."
  (let ((items (or header-items (empv-playlist--header-items-effective)))
        (props nil))
    (when items
      (when (memq 'status items)
        (setq props (append props '(pause paused-for-cache loop-playlist loop-file))))
      (when (memq 'progress items)
        (setq props (append props '(duration))))
      (when (memq 'volume items)
        (setq props (append props '(volume volume-max mute)))))
    (delete-dups props)))
(defun empv-playlist--duration-column-enabled-p ()
  "Whether duration column is currently enabled."
  (memq 'duration (empv-playlist--active-columns-computed)))
(defun empv-playlist--runtime-trigger-properties-for-playlist-view ()
  "Return runtime properties that should trigger lightweight refresh."
  (let ((props (empv-playlist--runtime-properties-from-header-items)))
    (when (empv-playlist--duration-column-enabled-p)
      (push 'duration props))
    (delete-dups props)))
(defun empv-playlist--runtime-query-properties-for-playlist-view ()
  "Return runtime properties queried in lightweight/full playlist refresh."
  (let ((props (empv-playlist--runtime-trigger-properties-for-playlist-view)))
    ;; Entering playlist view should immediately show current playback progress.
    (when (memq 'progress (empv-playlist--header-items-effective))
      (setq props (append props '(time-pos percent-pos))))
    ;; Duration update needs current playlist index.
    (when (and (memq 'duration props)
               (empv-playlist--duration-column-enabled-p))
      (push 'playlist-pos props))
    (delete-dups props)))
(defun empv-playlist--default-tabulated-header-line ()
  "Return default header-line provided by `tabulated-list-mode'."
  (or (and (boundp 'tabulated-list-header-string)
           tabulated-list-header-string)
      (progn
        (tabulated-list-init-header)
        header-line-format)))
(defun empv-playlist--entry-face (vec)
  "Extract default row face from VEC."
  (when (> (length vec) 0)
    (get-text-property 0 'face (aref vec 0))))
(defun empv-playlist--entry-file (vec)
  "Extract row source file from VEC."
  (when (> (length vec) 0)
    (get-text-property 0 'empv-full-path (aref vec 0))))
(defun empv-playlist--cell (text face file &rest props)
  "Build a cell with TEXT, FACE and FILE text property."
  (apply #'propertize (or text "") 'face face 'empv-full-path file props))
(defun empv-playlist--format-track (track)
  "Format TRACK value for table display."
  (if (or (null track)
          (and (stringp track) (string-empty-p track)))
      "-"
    (format "%s" track)))
(defun empv-playlist--format-column-value (column row)
  "Format COLUMN from ROW for display."
  (let* ((spec (assoc column empv-playlist--column-specs))
         (props (nthcdr 3 spec))
         (getter (plist-get props :getter))
         (formatter (plist-get props :formatter))
         (raw-val (if getter (funcall getter row) (alist-get column row))))
    (cond
     ((eq column 'id)
      (let* ((id-text (format "%s" (or raw-val 0)))
             (current (alist-get 'current row))
             (marked (alist-get 'marked row))
             (prefix (if (and current empv-playlist-current-prefix)
                         (format "%s" empv-playlist-current-prefix)
                       ""))
             (mark-prefix (if marked "* " ""))
             (cell-text (format "%s%s%s" mark-prefix prefix id-text))
             (id-width (or (nth 2 spec) 0))
             (padding (max 0 (- id-width
                                (string-width cell-text)
                                (if current 1 0)))))
        (format "%s%s" (make-string padding ?\s) cell-text)))
     (t
      (if formatter (funcall formatter raw-val) (format "%s" (or raw-val "")))))))
(defun empv-playlist--column-known-p (column)
  "Whether COLUMN is a supported playlist column."
  (assq column empv-playlist--column-specs))
(defun empv-playlist--active-columns-computed ()
  "Return validated active columns."
  (let ((seen nil)
        (cols nil))
    (dolist (column empv-playlist-columns)
      (when (and (empv-playlist--column-known-p column)
                 (not (memq column seen)))
        (push column seen)
        (push column cols)))
    (setq cols (nreverse cols))
    (if cols
        cols
      '(id title artist album filename duration track))))
(defun empv-playlist--column-index (column)
  "Return current display index of COLUMN, or nil when hidden."
  (gethash column empv-playlist--column-index-map))
(defun empv-playlist--column-enabled-p (column)
  "Whether COLUMN is currently enabled in playlist table."
  (numberp (empv-playlist--column-index column)))
(defun empv-playlist--set-column-cell (vec column text face file &rest props)
  "Set VEC COLUMN to TEXT with FACE and FILE, if column is visible."
  (when-let ((idx (empv-playlist--column-index column)))
    (aset vec idx (apply #'empv-playlist--cell text face file props))))
(defun empv-playlist--set-row-current (id current)
  "Set playlist row ID current state to CURRENT and refresh row cells."
  (when-let* ((file (and (numberp id) (gethash id empv-playlist--id-to-file)))
              (info (gethash file empv-playlist--file-to-info))
              (vec (gethash file empv-playlist--file-to-vec)))
    (let ((changed (not (equal (alist-get 'current info) current))))
      (when changed
        (setf (alist-get 'current info) current)
        (puthash file info empv-playlist--file-to-info)
        (empv-playlist--refresh-row-cells vec info file))
      changed)))
(defun empv-playlist--set-row-marked (id marked)
  "Set playlist row ID marked state to MARKED and refresh row cells."
  (when-let* ((file (and (numberp id) (gethash id empv-playlist--id-to-file)))
              (info (gethash file empv-playlist--file-to-info))
              (vec (gethash file empv-playlist--file-to-vec)))
    (let ((changed (not (equal (alist-get 'marked info) marked))))
      (when changed
        (setf (alist-get 'marked info) marked)
        (puthash file info empv-playlist--file-to-info)
        (empv-playlist--refresh-row-cells vec info file))
      changed)))
(defun empv-playlist--entry-matches-filter-p (entry filter-needle)
  "Whether ENTRY matches normalized FILTER-NEEDLE."
  (let* ((file (empv-playlist--entry-file (cadr entry)))
         (info (and file (gethash file empv-playlist--file-to-info))))
    (if (not filter-needle)
        t
      (string-search filter-needle
                     (empv-playlist--entry-search-text file info)))))
(defun empv-playlist--make-search-text (title artist album filename track)
  "Return normalized search text from playlist metadata fields."
  (downcase
   (concat (or title "") " "
           (or artist "") " "
           (or album "") " "
           (or filename "") " "
           (or track ""))))
(defun empv-playlist--entry-search-text (file info)
  "Return normalized search text for INFO and cache it.
FILE is used for syncing the cache back to `empv-playlist--file-to-info'."
  (if (not info)
      ""
    (or (alist-get 'search-text info)
        (let ((cached-text
               (empv-playlist--make-search-text
                (alist-get 'title info)
                (alist-get 'artist info)
                (alist-get 'album info)
                (alist-get 'filename info)
                (alist-get 'track info))))
          (setf (alist-get 'search-text info) cached-text)
          (when file
            (puthash file info empv-playlist--file-to-info))
          cached-text))))
(defun empv-playlist--invalidate-visible-cache ()
  "Invalidate cached result for `empv-playlist--visible-entries'."
  (setq empv-playlist--visible-cache-source nil
        empv-playlist--visible-cache-query nil
        empv-playlist--visible-cache-result nil
        empv-playlist--visible-cache-valid nil
        empv-playlist--visible-cache-count 0))
(defun empv-playlist--visible-entries ()
  "Return entries after applying interactive playlist filter."
  (let* ((query (and (stringp empv-playlist--filter-text)
                     (string-trim empv-playlist--filter-text)))
         (filter-needle (and query
                             (not (string-empty-p query))
                             (downcase query)))
         (source empv-playlist--entries-cache))
    (if (and empv-playlist--visible-cache-valid
             (eq source empv-playlist--visible-cache-source)
             (equal filter-needle empv-playlist--visible-cache-query))
        empv-playlist--visible-cache-result
      (let ((result (if filter-needle
                        (seq-filter (lambda (entry)
                                      (empv-playlist--entry-matches-filter-p entry filter-needle))
                                    source)
                      source)))
        (setq empv-playlist--visible-cache-source source
              empv-playlist--visible-cache-query filter-needle
              empv-playlist--visible-cache-result result
              empv-playlist--visible-cache-count (length result)
              empv-playlist--visible-cache-valid t)
        result))))
(defun empv-playlist--visible-entry-count ()
  "Return cached count of visible playlist entries."
  (if empv-playlist--visible-cache-valid
      empv-playlist--visible-cache-count
    (length (empv-playlist--visible-entries))))
(defun empv-playlist--extract-duration-from-data (data)
  "Extract media duration from ffprobe DATA."
  (or (empv-playlist--parse-number
       (empv-playlist--tag-get (empv-playlist--tag-get data 'format) 'duration))
      (seq-some
       (lambda (stream)
         (empv-playlist--parse-number
          (empv-playlist--tag-get stream 'duration)))
       (or (empv-playlist--tag-get data 'streams) '()))))
(defun empv-playlist--tag-get (tags &rest keys)
  "Get first matching value from TAGS for KEYS.
KEYS are tried in both lower/upper forms and symbol/string forms."
  (let (value)
    (while (and keys (not value))
      (let* ((key (pop keys))
             (name (if (symbolp key) (symbol-name key) key))
             (name-up (upcase name))
             (sym (intern name))
             (sym-up (intern name-up)))
        (setq value
              (or (alist-get sym tags nil nil #'equal)
                  (alist-get name tags nil nil #'equal)
                  (alist-get sym-up tags nil nil #'equal)
                  (alist-get name-up tags nil nil #'equal)))))
    value))
(defun empv-playlist--probe-file (file &optional clean-uri skip-exists-check)
  "Return local probe target for FILE, or nil if it is not probeable.
When CLEAN-URI is non-nil, reuse it as normalized URI.
When SKIP-EXISTS-CHECK is non-nil, avoid synchronous filesystem
checks and return the normalized local target optimistically."
  (let ((uri (or clean-uri
                 (plist-get (empv--extract-empv-metadata-from-path file) :uri))))
    (cond
     ((not uri) nil)
     ((file-remote-p uri) nil)
     ;; Keep local file URI support; skip non-file schemes.
     ((string-prefix-p "file://" uri)
      (let ((local (substring uri 7)))
        (and (or skip-exists-check (file-exists-p local)) local)))
     ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" uri) nil)
     (t
      (let* ((expanded
              (cond
               ((string-prefix-p "~/" uri) (expand-file-name uri))
               ((file-name-absolute-p uri) uri)
               (empv-base-directory (expand-file-name uri empv-base-directory))
               (t (expand-file-name uri default-directory)))))
        (and (or skip-exists-check (file-exists-p expanded)) expanded))))))
(defun empv-playlist--extract-tags (data)
  "Extract and merge tags from ffprobe DATA."
  (let* ((fmt-tags (empv-playlist--tag-get (empv-playlist--tag-get data 'format) 'tags))
         (stream-tags
          (seq-mapcat
           (lambda (stream)
             (or (empv-playlist--tag-get stream 'tags) '()))
           (or (empv-playlist--tag-get data 'streams) '()))))
    ;; Keep format tags first so they win on duplicate keys.
    (append fmt-tags stream-tags)))
(defun empv-playlist--extract-magic-title (path)
  "Extract explicit :title encoded in PATH, without cache fallback."
  (pcase-let* ((`(,_uri ,data) (split-string (or path "") empv--title-sep)))
    (when-let ((parsed (and data (empv--parse-inline-metadata data))))
      (plist-get parsed :title))))
(defun empv-playlist--ffprobe-available-p ()
  "Whether ffprobe executable is available."
  (not (null (executable-find "ffprobe"))))
(defun empv-playlist--parse-info-from-filename (filename)
  "Parse fallback (title/artist) from FILENAME.
Used as fallback when ffprobe/cache does not provide usable tags.
Rules:
- P + digits + .x-y => title=y, artist=x
- digits + .x-y => title=y, artist=x
- x-y => title=y, artist=x
- otherwise => title=basename-without-extension"
  (when (stringp filename)
    (let ((base (string-trim (file-name-sans-extension (file-name-nondirectory filename)))))
      (cond
       ((string-match "\\`[Pp][[:space:]]*[0-9]+[[:space:]]*\\.[[:space:]]*\\(.+?\\)[[:space:]]*-[[:space:]]*\\(.+\\)\\'" base)
        (let ((x (string-trim (match-string 1 base)))
              (y (string-trim (match-string 2 base))))
          (when (and (not (string-empty-p x))
                     (not (string-empty-p y)))
            `((title . ,y)
              (artist . ,x)))))
       ((string-match "\\`[[:space:]]*[0-9]+[[:space:]]*\\.[[:space:]]*\\(.+?\\)[[:space:]]*-[[:space:]]*\\(.+\\)\\'" base)
        (let ((x (string-trim (match-string 1 base)))
              (y (string-trim (match-string 2 base))))
          (when (and (not (string-empty-p x))
                     (not (string-empty-p y)))
            `((title . ,y)
              (artist . ,x)))))
       ((string-match "\\`\\(.+?\\)[[:space:]]*-[[:space:]]*\\(.+\\)\\'" base)
        (let ((x (string-trim (match-string 1 base)))
              (y (string-trim (match-string 2 base))))
          (when (and (not (string-empty-p x))
                     (not (string-empty-p y)))
            `((title . ,y)
              (artist . ,x)))))
       ((not (string-empty-p base))
        `((title . ,base)))
       (t nil)))))
(defun empv-playlist--normalize-tags (tags)
  "Normalize TAGS into a plain title/artist/album/track alist."
  (let ((title (empv-playlist--tag-get tags 'title 'icy-title))
        (artist (empv-playlist--tag-get tags 'artist 'icy-artist))
        (album (empv-playlist--tag-get tags 'album 'icy-album))
        (track (empv-playlist--tag-get tags 'track 'tracknumber 'trck)))
    ;; Some streams only expose \"title - artist\" in title.
    (when (and (stringp title)
               (string-empty-p (or artist ""))
               (string-match "\\`\\s-*\\(.+?\\)\\s-*-\\s-*\\(.+?\\)\\s-*\\'" title))
      (let ((raw title))
        (setq title (match-string 1 raw))
        (setq artist (match-string 2 raw))))
    `((title . ,title)
      (artist . ,artist)
      (album . ,album)
      (track . ,track))))
(defun empv-playlist--make-entry-info (tags &optional duration)
  "Build normalized entry info from TAGS and DURATION."
  (append (empv-playlist--normalize-tags tags)
          `((duration . ,(empv-playlist--parse-number duration)))))
(defun empv-playlist--probe-basename (probe-file)
  "Return basename cache key for PROBE-FILE."
  (when (and (stringp probe-file)
             (not (string-empty-p probe-file)))
    (file-name-nondirectory probe-file)))
(defun empv-playlist--db-normalize-path (probe-file)
  "Return normalized cache key path for PROBE-FILE."
  (when (and (stringp probe-file)
             (not (string-empty-p (string-trim probe-file))))
    (expand-file-name probe-file)))
(defun empv-playlist--probe-file-stats (probe-file)
  "Return (MTIME SIZE) for PROBE-FILE, or nil."
  (when (and (stringp probe-file)
             (file-exists-p probe-file))
    (let ((attrs (file-attributes probe-file)))
      (when attrs
        (list (truncate (float-time (file-attribute-modification-time attrs)))
              (file-attribute-size attrs))))))
(defun empv-playlist--sqlite-available-p ()
  "Whether sqlite APIs are available."
  (and (or (featurep 'sqlite) (require 'sqlite nil t))
       (fboundp 'sqlite-open)
       (fboundp 'sqlite-close)
       (fboundp 'sqlite-select)
       (fboundp 'sqlite-execute)))
(defun empv-playlist--db-ensure-open ()
  "Ensure sqlite metadata cache database is open."
  (unless (or empv-playlist--metadata-db
              empv-playlist--metadata-db-disabled)
    (if (not (empv-playlist--sqlite-available-p))
        (setq empv-playlist--metadata-db-disabled t)
      (condition-case err
          (let ((db-file (expand-file-name empv-playlist-metadata-db-file)))
            (when-let ((dir (file-name-directory db-file)))
              (make-directory dir t))
            (setq empv-playlist--metadata-db (sqlite-open db-file))
            (condition-case nil
                (sqlite-execute
                 empv-playlist--metadata-db
                 "ALTER TABLE empv_ffprobe_cache ADD COLUMN cache_key TEXT")
              (error nil))
	    (condition-case nil
	        (when (sqlite-select
	               empv-playlist--metadata-db
	               "SELECT 1 FROM empv_ffprobe_cache
	                WHERE cache_key IS NULL OR cache_key = ''
	                LIMIT 1")
	          (sqlite-execute
	           empv-playlist--metadata-db
	           "UPDATE empv_ffprobe_cache
	            SET cache_key = COALESCE(last_path, basename)
	            WHERE cache_key IS NULL OR cache_key = ''"))
	      (error nil))
            (sqlite-execute
             empv-playlist--metadata-db
             "CREATE TABLE IF NOT EXISTS empv_ffprobe_cache (
                cache_key TEXT PRIMARY KEY,
                basename TEXT,
                title TEXT,
                artist TEXT,
                album TEXT,
                track TEXT,
                duration REAL,
                ffprobe_json TEXT,
                last_path TEXT,
                file_mtime INTEGER,
                file_size INTEGER,
                updated_at INTEGER NOT NULL
              )")
            (sqlite-execute
             empv-playlist--metadata-db
             "CREATE INDEX IF NOT EXISTS idx_empv_ffprobe_cache_basename
              ON empv_ffprobe_cache(basename)")
            (sqlite-execute
             empv-playlist--metadata-db
             "CREATE INDEX IF NOT EXISTS idx_empv_ffprobe_cache_last_path
              ON empv_ffprobe_cache(last_path)"))
        (error
         (setq empv-playlist--metadata-db-disabled t)
         (empv--dbg "SQLite cache init failed: %S" err)))))
  empv-playlist--metadata-db)
(defun empv-playlist--db-row-ref (row index)
  "Read INDEX from sqlite ROW."
  (cond
   ((vectorp row) (and (< index (length row)) (aref row index)))
   ((listp row) (nth index row))
   (t nil)))
(defun empv-playlist--db-get (probe-file)
  "Return sqlite cached metadata for PROBE-FILE."
  (when-let* ((cache-key (empv-playlist--db-normalize-path probe-file))
              (basename (empv-playlist--probe-basename probe-file))
              (db (empv-playlist--db-ensure-open)))
    (condition-case err
        (when-let* ((row
                     (or
                      (car (sqlite-select
                            db
                            "SELECT title, artist, album, track, duration, ffprobe_json, last_path, file_mtime, file_size, cache_key
                             FROM empv_ffprobe_cache
                             WHERE cache_key = ?"
                            (list cache-key))))))
          (let ((title (empv-playlist--db-row-ref row 0))
                (artist (empv-playlist--db-row-ref row 1))
                (album (empv-playlist--db-row-ref row 2))
                (track (empv-playlist--db-row-ref row 3))
                (duration (empv-playlist--db-row-ref row 4))
                (ffprobe-json (empv-playlist--db-row-ref row 5))
                (last-path (empv-playlist--db-row-ref row 6))
                (file-mtime (empv-playlist--db-row-ref row 7))
                (file-size (empv-playlist--db-row-ref row 8))
                (row-cache-key (empv-playlist--db-row-ref row 9)))
            (list :cache-key row-cache-key
                  :basename basename
                  :info (empv-playlist--make-entry-info
                         `((title . ,title)
                           (artist . ,artist)
                           (album . ,album)
                           (track . ,track))
                         duration)
                  :ffprobe-json ffprobe-json
                  :last-path last-path
                  :file-mtime file-mtime
                  :file-size file-size)))
      (error
       (empv--dbg "SQLite cache read failed (%s): %S" basename err)
       nil))))
(defun empv-playlist--db-entry-stale-p (probe-file entry)
  "Whether sqlite ENTRY for PROBE-FILE is stale."
  (let ((stored-mtime (empv-playlist--parse-number (plist-get entry :file-mtime)))
        (stored-size (empv-playlist--parse-number (plist-get entry :file-size))))
    (when (and (numberp stored-mtime)
               (numberp stored-size))
      (when-let ((stats (empv-playlist--probe-file-stats probe-file)))
        (let ((mtime (nth 0 stats))
              (size (nth 1 stats)))
          (or (/= mtime stored-mtime)
              (/= size stored-size)))))))
(defun empv-playlist--db-upsert (probe-file info &optional ffprobe-json db existing)
  "Upsert INFO for PROBE-FILE into sqlite cache.
When EXISTING is provided, reuse it to avoid an extra sqlite read."
  (when-let* ((cache-key (empv-playlist--db-normalize-path probe-file))
              (basename (empv-playlist--probe-basename probe-file))
              (db (or db (empv-playlist--db-ensure-open))))
    (condition-case err
        (let* ((existing-entry existing)
               (final-json ffprobe-json)
               (stats (empv-playlist--probe-file-stats probe-file))
               (mtime (nth 0 stats))
               (size (nth 1 stats))
               (title (alist-get 'title info))
               (artist (alist-get 'artist info))
               (album (alist-get 'album info))
               (track (alist-get 'track info))
               (duration (empv-playlist--parse-number (alist-get 'duration info)))
               (existing-path nil)
               (now (truncate (float-time (current-time)))))
          (when (null final-json)
            (unless existing-entry
              (setq existing-entry (empv-playlist--db-get probe-file)))
            (setq final-json (plist-get existing-entry :ffprobe-json))
            (setq existing-path (plist-get existing-entry :last-path)))
          (when (and (stringp existing-path)
                     (stringp probe-file)
                     (not (string= existing-path probe-file)))
            (empv--dbg "SQLite basename overwrite `%s`: %s -> %s"
                       basename
                       existing-path
                       probe-file))
          (sqlite-execute
           db
           "INSERT OR REPLACE INTO empv_ffprobe_cache
            (cache_key, basename, title, artist, album, track, duration, ffprobe_json, last_path, file_mtime, file_size, updated_at)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
           (list cache-key basename title artist album track duration final-json probe-file mtime size now))
          t)
      (error
       (empv--dbg "SQLite cache write failed (%s): %S" basename err)
       nil))))
(defun empv-playlist--metadata-db-write-allowed-p ()
  "Return non-nil when current playback metadata may be persisted."
  (and (or (not empv-playlist-metadata-db-write-requires-buffer)
           (get-buffer empv-playlist-buffer-name))
       (or (not empv-playlist-metadata-db-write-requires-visible)
           (empv-playlist--visible-buffer))))
(defun empv-playlist--flush-metadata-db-upserts ()
  "Flush pending coalesced SQLite metadata writes."
  (setq empv-playlist--metadata-db-upsert-timer nil)
  (let ((pending empv-playlist--metadata-db-upsert-pending))
    (setq empv-playlist--metadata-db-upsert-pending
          (make-hash-table :test 'equal))
    (when (empv-playlist--metadata-db-write-allowed-p)
      (maphash
       (lambda (probe-file payload)
         (empv-playlist--db-upsert
          probe-file
          (plist-get payload :info)
          (plist-get payload :json)))
       pending))))
(defun empv-playlist--schedule-metadata-db-upsert (probe-file info &optional ffprobe-json)
  "Coalesce a SQLite metadata write for PROBE-FILE and INFO."
  (when (and probe-file info
             (empv-playlist--metadata-db-write-allowed-p))
    (if (not (numberp empv-playlist-metadata-db-write-delay))
        (empv-playlist--db-upsert probe-file info ffprobe-json)
      (puthash probe-file
               (list :info info :json ffprobe-json)
               empv-playlist--metadata-db-upsert-pending)
      (unless (timerp empv-playlist--metadata-db-upsert-timer)
        (setq empv-playlist--metadata-db-upsert-timer
              (run-with-idle-timer
               (max 0 empv-playlist-metadata-db-write-delay)
               nil #'empv-playlist--flush-metadata-db-upserts))))))
(defun empv-playlist--db-with-transaction (db fn)
  "Run FN in a SQLite transaction on DB and return FN result."
  (if (> empv-playlist--db-transaction-depth 0)
      (let ((empv-playlist--db-transaction-depth
             (1+ empv-playlist--db-transaction-depth)))
        (funcall fn))
    (condition-case err
        (let ((empv-playlist--db-transaction-depth
               (1+ empv-playlist--db-transaction-depth)))
          (sqlite-execute db "BEGIN")
          (let ((result (funcall fn)))
            (sqlite-execute db "COMMIT")
            result))
      (error
       (ignore-errors (sqlite-execute db "ROLLBACK"))
       (signal (car err) (cdr err))))))
(defun empv-playlist--parse-ffprobe-buffer (&optional include-output)
  "Parse current buffer as ffprobe JSON.
When INCLUDE-OUTPUT is non-nil, include raw json string as :json."
  (goto-char (point-min))
  (let* ((data (json-parse-buffer
                :object-type 'alist
                :array-type 'list
                :false-object :json-false
                :null-object nil))
         (tags (empv-playlist--extract-tags data))
         (duration (empv-playlist--extract-duration-from-data data))
         (info (empv-playlist--make-entry-info tags duration)))
    (when (or tags duration)
      (let ((result (list :info info)))
        (when include-output
          (setq result
                (plist-put result :json
                           (buffer-substring-no-properties (point-min) (point-max)))))
        result))))
(defun empv-playlist--get-cached-info (probe-file)
  "Return cached info for PROBE-FILE from memory or sqlite."
  (or (and probe-file (gethash probe-file empv-playlist-metadata-cache))
      (when-let ((entry (empv-playlist--db-get probe-file)))
        (when (and (not (empv-playlist--db-entry-stale-p probe-file entry))
                   (or (not (plist-get entry :last-path))
                       (equal (plist-get entry :last-path) probe-file)))
          (let ((info (plist-get entry :info)))
            (empv--bounded-puthash
             probe-file info
             empv-playlist-metadata-cache
             empv-playlist-metadata-cache-max-size)
            info)))))
(defun empv-playlist--get-memory-cached-info (probe-file)
  "Return in-memory metadata cache for PROBE-FILE."
  (and probe-file (gethash probe-file empv-playlist-metadata-cache)))
(defun empv-playlist--prune-ffprobe-fail-cache ()
  "Remove expired ffprobe failure entries."
  (let ((ttl (max 0 (or empv-playlist-ffprobe-failure-ttl 0)))
        (now (float-time))
        (expired nil))
    (when (and (> ttl 0)
               (or (not (numberp empv-playlist-ffprobe-failure-prune-interval))
                   (>= (- now empv-playlist--ffprobe-fail-cache-pruned-at)
                       (max 0 empv-playlist-ffprobe-failure-prune-interval))))
      (setq empv-playlist--ffprobe-fail-cache-pruned-at now)
      (maphash
       (lambda (probe-file failed-at)
         (when (or (not (numberp failed-at))
                   (>= (- now failed-at) ttl))
           (push probe-file expired)))
       empv-playlist--ffprobe-fail-cache)
      (dolist (probe-file expired)
        (remhash probe-file empv-playlist--ffprobe-fail-cache)))))
(defun empv-playlist--ffprobe-failed-recently-p (probe-file)
  "Return non-nil when PROBE-FILE recently failed ffprobe."
  (empv-playlist--prune-ffprobe-fail-cache)
  (let ((failed-at (gethash probe-file empv-playlist--ffprobe-fail-cache)))
    (and (numberp failed-at)
         (< (- (float-time) failed-at)
            (max 0 (or empv-playlist-ffprobe-failure-ttl 0))))))
(defun empv-playlist--mark-ffprobe-failure (probe-file)
  "Record a recent ffprobe failure for PROBE-FILE."
  (empv-playlist--prune-ffprobe-fail-cache)
  (empv--bounded-puthash
   probe-file (float-time)
   empv-playlist--ffprobe-fail-cache
   empv-playlist-ffprobe-fail-cache-max-size))
(defun empv-playlist--probe-with-ffprobe (probe-file)
  "Run ffprobe for PROBE-FILE and return parsed metadata plist.
Return value is plist (:info INFO :json OUTPUT), or nil."
  (when (and (stringp probe-file)
             (file-exists-p probe-file)
             (empv-playlist--ffprobe-available-p))
    (with-temp-buffer
      (let* ((done nil)
             (status nil)
             (deadline (and (numberp empv-playlist-ffprobe-sync-timeout)
                            (+ (float-time) (max 0 empv-playlist-ffprobe-sync-timeout))))
             (proc (make-process
                    :name "empv-ffprobe-sync"
                    :buffer (current-buffer)
                    :command (list "ffprobe" "-v" "quiet"
                                   "-print_format" "json"
                                   "-show_format"
                                   "-show_streams"
                                   probe-file)
                    :noquery t
                    :sentinel (lambda (proc _event)
                                (when (memq (process-status proc) '(exit signal))
                                  (setq status (process-exit-status proc))
                                  (setq done t))))))
        (while (and (not done)
                    (process-live-p proc)
                    (or (not deadline) (< (float-time) deadline)))
          (accept-process-output proc 0.05))
        (unless done
          (when (process-live-p proc)
            (delete-process proc))
          (empv--dbg "ffprobe sync timed out (%s)" probe-file))
        (when (eq status 0)
          (condition-case err
              (empv-playlist--parse-ffprobe-buffer t)
            (error
             (empv--dbg "ffprobe parse failed (%s): %S" probe-file err)
             nil)))))))
(defun empv-playlist--metadata-reconcile-one (probe-file ffprobe-available &optional db existing)
  "Reconcile metadata cache for one PROBE-FILE.
Return one of symbols: `updated', `skipped' or `failed'."
  (if (not (stringp probe-file))
      'skipped
    (let* ((existing-entry (or existing (empv-playlist--db-get probe-file)))
           (existing-info (and existing-entry (plist-get existing-entry :info)))
           (probed (and ffprobe-available
                        (file-exists-p probe-file)
                        (empv-playlist--probe-with-ffprobe probe-file)))
           (fallback (and (not probed)
                          (empv-playlist--parse-info-from-filename
                           (file-name-nondirectory probe-file))))
           (incoming (or (and probed (plist-get probed :info))
                         fallback)))
      (if (not incoming)
          'skipped
        (let ((info (empv-playlist--merge-entry-info existing-info incoming)))
          (empv--bounded-puthash
           probe-file info
           empv-playlist-metadata-cache
           empv-playlist-metadata-cache-max-size)
          (if (empv-playlist--db-upsert
               probe-file info (and probed (plist-get probed :json)) db existing-entry)
              'updated
            'failed))))))
(defun empv-playlist--metadata-db-cleanup (db &optional vacuum)
  "Clean invalid rows in sqlite metadata cache DB.
When VACUUM is non-nil, run SQLite VACUUM after deletions."
  (let* ((rows (condition-case err
                   (sqlite-select db "SELECT basename, last_path, updated_at FROM empv_ffprobe_cache")
                 (error
                  (empv--dbg "SQLite list rows failed: %S" err)
                  nil)))
         (retention-days empv-playlist-metadata-db-retention-days)
         (retention-seconds (and (integerp retention-days) (> retention-days 0)
                                 (* retention-days 24 60 60)))
         (now (truncate (float-time (current-time))))
         (removed 0)
         (kept 0)
         (processed 0))
    (empv-playlist--db-with-transaction
     db
     (lambda ()
       (dolist (row rows)
         (setq processed (1+ processed))
         (empv--maybe-yield processed empv-playlist-metadata-db-yield-step)
         (let* ((basename (empv-playlist--db-row-ref row 0))
                (last-path (empv-playlist--db-row-ref row 1))
                (updated-at (empv-playlist--parse-number (empv-playlist--db-row-ref row 2)))
                (expired (and retention-seconds
                              (numberp updated-at)
                              (> (- now updated-at) retention-seconds)))
                (invalid-path (or (not (stringp last-path))
                                  (string-empty-p (string-trim last-path))
                                  (not (file-exists-p last-path)))))
           (if (or invalid-path expired)
               (progn
                 (condition-case err
                     (progn
                       (sqlite-execute
                        db
                        "DELETE FROM empv_ffprobe_cache WHERE basename = ?"
                        (list basename))
                       (setq removed (1+ removed)))
                   (error
                    (empv--dbg "SQLite delete row failed (%s): %S" basename err))))
             (setq kept (1+ kept)))))))
    (clrhash empv-playlist-metadata-cache)
    (when (and vacuum (> removed 0))
      (condition-case err
          (sqlite-execute db "VACUUM")
        (error
         (empv--dbg "SQLite VACUUM failed: %S" err))))
    `((removed . ,removed)
      (kept . ,kept)
      (vacuum . ,(and vacuum t)))))
(defun empv-playlist--merge-entry-info (base extra)
  "Merge EXTRA info into BASE, only replacing non-empty values."
  (let ((result (copy-alist (or base '()))))
    (dolist (key '(title artist album track duration))
      (let ((value (alist-get key extra)))
        (when (and value
                   (not (and (stringp value) (string-empty-p value))))
          (setf (alist-get key result) value))))
    result))
(defun empv-playlist--duration-summary ()
  "Return cached playlist duration summary as (KNOWN-SECONDS . KNOWN-COUNT)."
  (if (and (not empv-playlist--duration-summary-dirty)
           (consp empv-playlist--duration-summary-cache))
      empv-playlist--duration-summary-cache
    (let ((known-seconds 0.0)
          (known-count 0))
      (dolist (entry empv-playlist--entries-cache)
        (let* ((file (empv-playlist--entry-file (cadr entry)))
               (info (and file (gethash file empv-playlist--file-to-info)))
               (duration (and info (alist-get 'duration info))))
          (when (numberp duration)
            (setq known-seconds (+ known-seconds duration))
            (setq known-count (1+ known-count)))))
      (setq empv-playlist--duration-summary-cache (cons known-seconds known-count))
      (setq empv-playlist--duration-summary-dirty nil)
      empv-playlist--duration-summary-cache)))
(defun empv-playlist--duration-summary-adjust (old-duration new-duration)
  "Incrementally adjust cached duration summary with OLD-DURATION and NEW-DURATION.
Only applies when cache is available and clean."
  (when (and (not empv-playlist--duration-summary-dirty)
             (consp empv-playlist--duration-summary-cache))
    (let ((known-seconds (car empv-playlist--duration-summary-cache))
          (known-count (cdr empv-playlist--duration-summary-cache))
          (old-known (numberp old-duration))
          (new-known (numberp new-duration)))
      (cond
       ((and old-known new-known)
        (setq known-seconds (+ known-seconds (- new-duration old-duration))))
       ((and old-known (not new-known))
        (setq known-seconds (- known-seconds old-duration))
        (setq known-count (max 0 (1- known-count))))
       ((and (not old-known) new-known)
        (setq known-seconds (+ known-seconds new-duration))
        (setq known-count (1+ known-count))))
      (setq empv-playlist--duration-summary-cache (cons known-seconds known-count)))))
(defconst empv-playlist--runtime-keys
  '(playlist-pos pause paused-for-cache time-pos duration percent-pos
                 shuffle loop-playlist loop-file volume volume-max mute)
  "Runtime keys used by playlist refresh and header updates.")
(defconst empv-playlist--entry-metadata-columns
  '(title artist album track duration)
  "Playlist columns derived from metadata updates.")
(defun empv-playlist--runtime-from-values
    (playlist-pos pause paused-for-cache time-pos duration percent-pos shuffle loop-playlist loop-file
                  volume volume-max mute)
  "Build a runtime alist from observed playback values."
  (cl-pairlis empv-playlist--runtime-keys
              (list playlist-pos pause paused-for-cache time-pos duration percent-pos
                    shuffle loop-playlist loop-file volume volume-max mute)))
(defun empv-playlist--apply-runtime-info
    (playlist-pos pause paused-for-cache time-pos duration percent-pos shuffle loop-playlist loop-file
                  volume volume-max mute &optional updated-keys)
  "Compatibility wrapper around `empv-playlist--apply-runtime-state'."
  (empv-playlist--apply-runtime-state
   (empv-playlist--runtime-from-values
    playlist-pos pause paused-for-cache time-pos duration percent-pos shuffle loop-playlist loop-file
    volume volume-max mute)
   updated-keys))
(defun empv-playlist--header-field-value (key runtime known-seconds known-count count)
  "Build header field value for KEY using RUNTIME and known duration context."
  (pcase key
    ('status
     (empv-playlist--playback-mode-label
      empv-playlist-random-mode
      (alist-get 'loop-playlist runtime)
      (alist-get 'loop-file runtime)))
    ('progress
     (format "%s/%s"
             (empv-playlist--format-duration (alist-get 'time-pos runtime))
             (empv-playlist--format-duration (alist-get 'duration runtime))))
    ('total-duration
     (empv-playlist--format-duration known-seconds))
    ('volume
     (let* ((volume (alist-get 'volume runtime))
            (volume-max (alist-get 'volume-max runtime))
            (volume-text (if (numberp volume) (format "%d%%" (floor volume)) "--"))
            (volume-max-text (if (numberp volume-max) (format "%d%%" (floor volume-max)) "--")))
       (format "%s/%s" volume-text volume-max-text)))
    ('known-duration
     (when (< known-count count)
       (format "%d/%d" known-count count)))
    ('scan-progress
     (cond
      ((<= empv-playlist--fetch-total 0) nil)
      (empv-playlist--fetch-paused
       (format "%d/%d paused"
               empv-playlist--fetch-done
               empv-playlist--fetch-total))
      (t
       (format "%d/%d"
               empv-playlist--fetch-done
               empv-playlist--fetch-total))))
    (_ nil)))
(defun empv-playlist--update-header-line (&optional force)
  "Update playlist summary in header line.
When FORCE is nil, only update immediately when UI refresh is allowed."
  (if (and (not force)
           (not (empv-playlist--ui-refresh-allowed-p)))
      (empv-playlist--mark-header-dirty)
    (when-let ((buf (get-buffer empv-playlist-buffer-name)))
      (with-current-buffer buf
        (when (eq major-mode 'empv-playlist-mode)
          (setq empv-playlist--header-dirty nil)
          (let* ((header-items (empv-playlist--header-items-effective))
                 (need-duration-scan (or (memq 'total-duration header-items)
                                         (memq 'known-duration header-items)))
                 (known-summary nil)
                 (known-seconds 0.0)
                 (known-count 0)
                 (count (length empv-playlist--entries-cache)))
            (if (null header-items)
                (setq header-line-format (empv-playlist--default-tabulated-header-line))
              (when need-duration-scan
                (setq known-summary (empv-playlist--duration-summary))
                (setq known-seconds (car known-summary))
                (setq known-count (cdr known-summary)))
              (let* ((runtime empv-playlist--last-runtime-info)
                     (parts nil))
                (dolist (key header-items)
                  (let ((value (empv-playlist--header-field-value
                                key runtime known-seconds known-count count)))
                    (when (and value
                               (not (and (stringp value) (string-empty-p value))))
                      (push (empv-playlist--header-item-text key value runtime) parts))))
                (setq header-line-format
                      (if parts
                          (string-join (nreverse parts) " | ")
                        nil))))))))))
(defun empv-playlist--refresh-row-cells (vec info file &optional columns)
  "Refresh VEC cells from INFO for FILE.
When COLUMNS is non-nil, only refresh those columns."
  (let ((face (if (alist-get 'current info) empv-playlist-current-line-face nil)))
    (dolist (column (or columns
                        empv-playlist--active-columns
                        (empv-playlist--active-columns-computed)))
      (empv-playlist--set-column-cell vec column
                                      (empv-playlist--format-column-value column info)
                                      face
                                      file))))
(defun empv-playlist--apply-runtime-state (incoming &optional updated-keys)
  "Apply INCOMING runtime alist to the visible playlist entries.
When UPDATED-KEYS is non-nil, only those keys are updated in runtime cache."
  (let* ((keys (or updated-keys empv-playlist--runtime-keys))
         (previous-runtime (or empv-playlist--last-runtime-info '()))
         (previous-pos (alist-get 'playlist-pos previous-runtime))
         (runtime (copy-alist previous-runtime))
         (row-refresh-ids nil))
    (dolist (key keys)
      (setf (alist-get key runtime) (alist-get key incoming)))
    (setq empv-playlist--last-runtime-info runtime)
    (when (memq 'playlist-pos keys)
      (let* ((current-pos (alist-get 'playlist-pos runtime))
             (changed nil))
        (when (numberp previous-pos)
          (setq changed (or (empv-playlist--set-row-current previous-pos nil) changed))
          (push previous-pos row-refresh-ids))
        (when (numberp current-pos)
          (setq changed (or (empv-playlist--set-row-current current-pos t) changed))
          (push current-pos row-refresh-ids))
        (empv-playlist--mark-rows-dirty row-refresh-ids)
        (when changed
          (unless (empv-playlist--refresh-rows-if-visible row-refresh-ids)
            (empv-playlist--soft-refresh)))))
    (when (and (numberp (alist-get 'playlist-pos runtime))
               (>= (alist-get 'playlist-pos runtime) 0)
               (numberp (alist-get 'duration runtime)))
      (when-let* ((playlist-pos (alist-get 'playlist-pos runtime))
                  (file (gethash playlist-pos empv-playlist--id-to-file))
                  (vec (gethash file empv-playlist--file-to-vec)))
        (let* ((old-info (gethash file empv-playlist--file-to-info))
               (old-duration (alist-get 'duration old-info))
               (new-duration (alist-get 'duration runtime))
               (new-info (empv-playlist--merge-entry-info old-info `((duration . ,new-duration)))))
          (puthash file new-info empv-playlist--file-to-info)
          (empv-playlist--duration-summary-adjust old-duration new-duration)
          (when (empv-playlist--column-enabled-p 'duration)
            (empv-playlist--set-column-cell vec 'duration
                                            (empv-playlist--format-duration new-duration)
                                            (empv-playlist--entry-face vec)
                                            file)
            (push playlist-pos row-refresh-ids)
            (empv-playlist--mark-rows-dirty row-refresh-ids)))))
    (when empv-playlist-header-items
      (empv-playlist--update-header-line))
    (when (and (empv-playlist--column-enabled-p 'duration)
               (memq 'duration keys))
      (unless (empv-playlist--refresh-rows-if-visible row-refresh-ids)
        (empv-playlist--soft-refresh)))))
(defun empv-playlist--runtime-refresh-if-visible (&rest _)
  "Refresh runtime-only fields when playlist buffer is visible."
  (when-let ((buf (and (empv-playlist--ui-refresh-allowed-p)
                       (get-buffer empv-playlist-buffer-name))))
    (with-current-buffer buf
      (when (eq major-mode 'empv-playlist-mode)
        (empv-playlist--apply-pending-runtime-updates)))))
(defun empv-playlist--runtime-refresh-delay ()
  "Return runtime refresh delay according to playlist size."
  (let ((count (length empv-playlist--entries-cache)))
    (if (and (integerp empv-playlist-runtime-refresh-large-threshold)
             (>= count empv-playlist-runtime-refresh-large-threshold))
        empv-playlist-runtime-refresh-delay-large
      empv-playlist-runtime-refresh-delay)))
(defun empv-playlist--runtime-observe-callback (property value)
  "Collect observed runtime PROPERTY VALUE and schedule lightweight refresh."
  (if-let ((cell (assq property empv-playlist--runtime-pending-updates)))
      (setcdr cell value)
    (push (cons property value) empv-playlist--runtime-pending-updates))
  (empv-playlist--runtime-refresh-soon-if-visible))
(defun empv-playlist--apply-pending-runtime-updates ()
  "Apply queued runtime observe updates into playlist runtime cache/UI."
  (when empv-playlist--runtime-pending-updates
    (let* ((start-time (float-time))
           (updates (prog1 empv-playlist--runtime-pending-updates
                      (setq empv-playlist--runtime-pending-updates nil)))
           (runtime (copy-alist (or empv-playlist--last-runtime-info '())))
           (updated-keys nil))
      (dolist (update updates)
        (setf (alist-get (car update) runtime) (cdr update))
        (push (car update) updated-keys))
      (setq empv-playlist--last-runtime-info runtime)
      (empv-playlist--apply-runtime-state runtime (delete-dups (nreverse updated-keys)))
      (empv-playlist--profile-log 'runtime start-time
                                  :updates (length updates)
                                  :keys updated-keys))))
(defun empv-playlist--runtime-refresh-soon-if-visible (&rest _)
  "Schedule lightweight runtime refresh for playlist buffer."
  (when (empv-playlist--ui-refresh-allowed-p)
    (empv-playlist--schedule-idle
     'empv-playlist--runtime-refresh-timer
     (empv-playlist--runtime-refresh-delay)
     #'empv-playlist--runtime-refresh-if-visible)))
(defun empv-playlist--progress-poll-enabled-p ()
  "Return non-nil when visible playlist progress should be polled."
  (and (memq 'progress (empv-playlist--header-items-effective))
       (empv-playlist--visible-buffer)
       (empv--running?)))
(defun empv-playlist--poll-progress-once ()
  "Query playback progress once for the visible playlist header."
  (when (and (empv-playlist--progress-poll-enabled-p)
             (not empv-playlist--progress-poll-pending))
    (setq empv-playlist--progress-poll-pending t)
    (empv--let-properties '(time-pos percent-pos)
      (setq empv-playlist--progress-poll-pending nil)
      (let ((runtime (copy-alist (or empv-playlist--last-runtime-info '()))))
        (setf (alist-get 'time-pos runtime) .time-pos)
        (setf (alist-get 'percent-pos runtime) .percent-pos)
        (setq empv-playlist--last-runtime-info runtime)
        (empv-playlist--update-header-line t)))))
(defun empv-playlist--stop-progress-poll ()
  "Stop playlist header progress polling."
  (when (timerp empv-playlist--progress-poll-timer)
    (cancel-timer empv-playlist--progress-poll-timer))
  (setq empv-playlist--progress-poll-timer nil
        empv-playlist--progress-poll-pending nil))
(defun empv-playlist--sync-progress-poll ()
  "Start or stop playlist header progress polling according to visibility."
  (if (not (empv-playlist--progress-poll-enabled-p))
      (empv-playlist--stop-progress-poll)
    (empv-playlist--poll-progress-once)
    (unless (timerp empv-playlist--progress-poll-timer)
      (setq empv-playlist--progress-poll-timer
            (run-with-timer
             (max 0 empv-playlist-progress-poll-interval)
             (max 0 empv-playlist-progress-poll-interval)
             #'empv-playlist--poll-progress-once)))))
(defun empv-playlist--update-entry-quiet (file info)
  "Update memory entry and schedule a soft refresh."
  (when-let ((vec (gethash file empv-playlist--file-to-vec)))
    (let* ((current-info (gethash file empv-playlist--file-to-info))
           (old-duration (alist-get 'duration current-info))
           (merged-info (empv-playlist--merge-entry-info current-info info))
           (duration (alist-get 'duration merged-info))
           (full-path (empv-playlist--entry-file vec))
           (row-id (alist-get 'id merged-info)))
      ;; Invalidate cached search text; rebuild lazily when filtering is used.
      (setf (alist-get 'search-text merged-info) nil)
      (puthash file merged-info empv-playlist--file-to-info)
      (empv-playlist--invalidate-visible-cache)
      (empv-playlist--duration-summary-adjust old-duration duration)
      (empv-playlist--refresh-row-cells
       vec merged-info full-path empv-playlist--entry-metadata-columns)
      (empv-playlist--mark-rows-dirty (list row-id))
      (if empv-playlist--defer-ui-refresh
          (empv-playlist--schedule-metadata-ui-refresh)
        (empv-playlist--soft-refresh)))))
(defun empv-playlist--sync-current-metadata (path metadata &optional duration)
  "Sync currently playing PATH metadata to playlist view."
  (when (and path (or metadata (numberp duration)))
    (let* ((incoming (empv-playlist--make-entry-info metadata duration))
           (clean-path (empv--clean-uri path))
           (probe-file (empv-playlist--probe-file path clean-path))
           (cached (and probe-file (empv-playlist--get-cached-info probe-file)))
           (info (empv-playlist--merge-entry-info cached incoming)))
      (when probe-file
        (empv--bounded-puthash
         probe-file info
         empv-playlist-metadata-cache
         empv-playlist-metadata-cache-max-size))
	      (when probe-file
	        (empv-playlist--schedule-metadata-db-upsert probe-file info))
      (empv-playlist--update-entry-quiet path info)
      ;; mpv path and playlist filename may differ in magic suffix details.
      (empv-playlist--update-entry-quiet (empv--clean-uri path) info))))
(defun empv-playlist--refresh-if-visible (&rest _)
  "Refresh playlist buffer when it is visible."
  (when-let ((buf (and (empv-playlist--ui-refresh-allowed-p)
                       (get-buffer empv-playlist-buffer-name))))
    (with-current-buffer buf
      (when (eq major-mode 'empv-playlist-mode)
        (empv-playlist-refresh)))))
(defun empv-playlist--refresh-soon-if-visible (&rest _)
  "Refresh playlist buffer on idle when it is visible."
  (when (empv-playlist--ui-refresh-allowed-p)
    (empv-playlist--schedule-idle
     'empv-playlist--refresh-soon-timer 0.1
     #'empv-playlist--refresh-if-visible)))
(defun empv-playlist--playlist-pos-observe-callback (playlist-pos)
  "Handle `playlist-pos' observe update without full playlist rebuild."
  (when-let ((pos (empv-playlist--parse-number playlist-pos)))
    ;; mpv may emit transient negative playlist-pos during reload/switch.
    ;; Ignore this transition to avoid false one-shot completion handling.
    (when (>= pos 0)
      (when (and (numberp empv--video-one-shot-source-pos)
                 (/= pos empv--video-one-shot-source-pos))
        (let ((source-pos empv--video-one-shot-source-pos)
              (source-path empv--video-one-shot-source-path)
              (ended-path (gethash pos empv-playlist--id-to-file)))
          (setq empv--video-one-shot-source-pos nil)
          (setq empv--video-one-shot-source-path nil)
          (empv--video-one-shot-restart-and-resume source-pos source-path ended-path pos)))
      (empv-playlist--runtime-observe-callback 'playlist-pos pos))))
(defun empv-playlist--cancel-timers ()
  "Cancel pending playlist UI timers."
  (empv-playlist--cancel-refresh-build)
  (empv-playlist--clear-pending-jump)
  (dolist (timer-var '(empv-playlist--refresh-timer
                       empv-playlist--refresh-soon-timer
                       empv-playlist--render-progress-timer
                       empv-playlist--metadata-refresh-timer
                       empv-playlist--header-refresh-timer
                       empv-playlist--progress-poll-timer
                       empv-playlist--fetch-scheduler-timer
                       empv-playlist--runtime-refresh-timer
                       empv-playlist--metadata-db-upsert-timer))
    (when (timerp (symbol-value timer-var))
      (cancel-timer (symbol-value timer-var)))
    (set timer-var nil))
  (clrhash empv-playlist--metadata-db-upsert-pending))
(defun empv-playlist--clear-observers ()
  "Unregister playlist-view mpv observers and clear local observer state."
  (dolist (observer-id empv-playlist--observer-ids)
    (empv-unobserve observer-id))
  (empv-playlist--clear-runtime-observers)
  (setq empv-playlist--observer-ids nil
        empv-playlist--observers-registered nil
        empv-playlist--runtime-pending-updates nil))
(defun empv-playlist--clear-runtime-observers ()
  "Unregister high-frequency playlist runtime observers."
  (maphash (lambda (_prop observer-id)
             (empv-unobserve observer-id))
           empv-playlist--runtime-observer-ids)
  (setq empv-playlist--runtime-observed-properties nil
        empv-playlist--runtime-pending-updates nil)
  (clrhash empv-playlist--runtime-observer-ids))
(defun empv-playlist--runtime-observers-allowed-p ()
  "Return non-nil when playlist runtime observers should be active."
  (and (get-buffer empv-playlist-buffer-name)
       (empv-playlist--ui-refresh-allowed-p)))
(defun empv-playlist--metadata-fetch-allowed-p ()
  "Return non-nil when background playlist metadata fetch may run."
  (and (get-buffer empv-playlist-buffer-name)
       (empv-playlist--ui-refresh-allowed-p)))
(defun empv-playlist--sync-runtime-observers ()
  "Register or unregister runtime observers according to UI visibility."
  (if (not (empv-playlist--runtime-observers-allowed-p))
      (empv-playlist--clear-runtime-observers)
    (let ((desired (empv-playlist--runtime-trigger-properties-for-playlist-view)))
      (let (stale)
        (maphash
         (lambda (prop observer-id)
           (unless (memq prop desired)
             (push (cons prop observer-id) stale)))
         empv-playlist--runtime-observer-ids)
        (dolist (entry stale)
          (empv-unobserve (cdr entry))
          (remhash (car entry) empv-playlist--runtime-observer-ids)
          (setq empv-playlist--runtime-observed-properties
                (delq (car entry) empv-playlist--runtime-observed-properties))))
      (dolist (prop desired)
        (unless (memq prop empv-playlist--runtime-observed-properties)
          (let ((callback
                 (or (gethash prop empv-playlist--runtime-observer-callbacks)
                     (let ((cb (lambda (value)
                                 (empv-playlist--runtime-observe-callback prop value))))
                       (puthash prop cb empv-playlist--runtime-observer-callbacks)
                       cb))))
            (puthash prop (empv-observe prop callback)
                     empv-playlist--runtime-observer-ids))
          (push prop empv-playlist--runtime-observed-properties))))))
(defun empv-playlist--ensure-observers ()
  "Ensure playlist-view refresh observers are registered once."
  (when (empv--running?)
    (unless empv-playlist--observers-registered
      (setq empv-playlist--observer-ids
            (list
             (empv-observe 'playlist #'empv-playlist--refresh-soon-if-visible)
             (empv-observe 'playlist-pos #'empv-playlist--playlist-pos-observe-callback)
             (empv-observe 'playlist-count #'empv-playlist--refresh-soon-if-visible)))
      (setq empv-playlist--observers-registered t))
    (empv-playlist--sync-runtime-observers)
    (empv-playlist--sync-progress-poll)))
(defun empv-playlist-stop-fetch-workers (&optional clear-queue)
  "Stop active ffprobe workers.
When CLEAR-QUEUE is non-nil, also clear pending fetch queue."
  (when (timerp empv-playlist--fetch-scheduler-timer)
    (cancel-timer empv-playlist--fetch-scheduler-timer)
    (setq empv-playlist--fetch-scheduler-timer nil))
  (dolist (proc (copy-sequence empv-playlist--ffprobe-workers))
    (when (not clear-queue)
      (when-let* ((file (process-get proc 'empv-file))
                  (probe-file (process-get proc 'empv-probe-file)))
        (push (cons file probe-file) empv-playlist--fetch-queue)))
	    (when (process-live-p proc)
	      (when-let ((timer (process-get proc 'empv-timeout-timer)))
	        (when (timerp timer)
	          (cancel-timer timer)))
	      (set-process-sentinel proc nil)
	      (delete-process proc))
    (when-let ((buf (process-buffer proc)))
      (when (buffer-live-p buf)
        (kill-buffer buf))))
  (setq empv-playlist--ffprobe-workers nil)
  (when clear-queue
    (setq empv-playlist--fetch-queue nil
          empv-playlist--fetch-paused nil
          empv-playlist--fetch-total 0
          empv-playlist--fetch-done 0)
    (clrhash empv-playlist--probe-file-to-files)
    (clrhash empv-playlist--ffprobe-fail-cache))
  (empv-playlist--update-header-line))
(defun empv-playlist--on-buffer-kill ()
  "Cleanup playlist workers when playlist buffer is closed."
  (when (equal (buffer-name) empv-playlist-buffer-name)
    (empv-playlist--clear-row-markers)
    (empv-playlist--cancel-timers)
    (empv-playlist--clear-observers)
    (empv-playlist-stop-fetch-workers t)
    (empv-playlist--clear-view-caches)
    (empv-playlist--uninstall-window-hooks)))
(defun empv-playlist--sync-observers-on-focus-change (&rest _)
  "Sync playlist runtime observers after focus or window changes."
  (when (get-buffer empv-playlist-buffer-name)
    (if (not (empv-playlist--visible-buffer))
        (progn
          (empv-playlist--clear-runtime-observers)
          (empv-playlist--stop-progress-poll)
          (empv-playlist-stop-fetch-workers nil)
          (empv-playlist--uninstall-window-hooks))
      (if (empv--running?)
        (progn
          (empv-playlist--ensure-observers)
          (empv-playlist--sync-progress-poll)
          (if (empv-playlist--metadata-fetch-allowed-p)
              (empv-playlist--fetch-next-worker)
            (empv-playlist-stop-fetch-workers nil)))
        (empv-playlist--clear-runtime-observers)
        (empv-playlist--stop-progress-poll)
        (empv-playlist-stop-fetch-workers nil)))))
(defun empv-playlist--install-window-hooks ()
  "Install playlist window/focus hooks while playlist UI is in use."
  (unless empv-playlist--window-hooks-installed
    (add-hook 'window-selection-change-functions
              #'empv-playlist--maybe-flush-ui-on-focus)
    (add-hook 'window-selection-change-functions
              #'empv-playlist--sync-observers-on-focus-change)
    (when (boundp 'after-focus-change-function)
      (remove-function after-focus-change-function
                       #'empv-playlist--sync-observers-on-focus-change)
      (add-function :after after-focus-change-function
                    #'empv-playlist--sync-observers-on-focus-change))
    (setq empv-playlist--window-hooks-installed t)))
(defun empv-playlist--uninstall-window-hooks ()
  "Uninstall playlist window/focus hooks when playlist UI is not in use."
  (remove-hook 'window-selection-change-functions
               #'empv-playlist--maybe-flush-ui-on-focus)
  (remove-hook 'window-selection-change-functions
               #'empv-playlist--sync-observers-on-focus-change)
  (when (boundp 'after-focus-change-function)
    (remove-function after-focus-change-function
                     #'empv-playlist--sync-observers-on-focus-change))
  (setq empv-playlist--window-hooks-installed nil))
(empv-playlist--uninstall-window-hooks)
(defun empv-playlist--fetch-progress-reset (total)
  "Reset ffprobe fetch progress with TOTAL jobs."
  (setq empv-playlist--fetch-total (max 0 (or total 0))
        empv-playlist--fetch-done 0
        empv-playlist--fetch-progress-last-header-update 0.0)
  (empv-playlist--update-header-line))
(defun empv-playlist--fetch-progress-step ()
  "Mark one ffprobe fetch job as completed."
  (when (> empv-playlist--fetch-total 0)
    (setq empv-playlist--fetch-done
          (min empv-playlist--fetch-total (1+ empv-playlist--fetch-done))))
  (let* ((now (float-time))
         (done (>= empv-playlist--fetch-done empv-playlist--fetch-total)))
    (when (or done
              (>= (- now empv-playlist--fetch-progress-last-header-update) 0.1))
      (setq empv-playlist--fetch-progress-last-header-update now)
      (empv-playlist--update-header-line))))
(defun empv-playlist--ffprobe-worker-limit ()
  "Return effective ffprobe worker concurrency."
  (if (and (integerp empv-playlist-ffprobe-max-workers)
           (> empv-playlist-ffprobe-max-workers 0))
      empv-playlist-ffprobe-max-workers
    1))
(defun empv-playlist--update-files-by-probe-file (probe-file info &optional fallback-file)
  "Apply INFO update to files mapped from PROBE-FILE.
When mapping is unavailable, update FALLBACK-FILE when provided."
  (let ((files (or (gethash probe-file empv-playlist--probe-file-to-files)
                   (and (stringp fallback-file) (list fallback-file)))))
    (dolist (file files)
      (empv-playlist--update-entry-quiet file info))))
(defun empv-playlist--fetch-batch-exhausted-p (start-time processed)
  "Return non-nil when metadata fetch scheduling should yield."
  (or (and (integerp empv-playlist-fetch-cache-batch-size)
           (>= processed (max 1 empv-playlist-fetch-cache-batch-size)))
      (and (numberp empv-playlist-fetch-cache-batch-duration)
           (> (- (float-time) start-time)
              (max 0 empv-playlist-fetch-cache-batch-duration)))))
(defun empv-playlist--schedule-fetch-next-worker ()
  "Schedule deferred metadata fetch queue processing."
  (when (and empv-playlist--fetch-queue
             (not empv-playlist--fetch-paused)
             (not (timerp empv-playlist--fetch-scheduler-timer)))
    (setq empv-playlist--fetch-scheduler-timer
          (run-with-idle-timer
           (max 0 empv-playlist-fetch-cache-batch-delay)
           nil
           (lambda ()
             (setq empv-playlist--fetch-scheduler-timer nil)
             (empv-playlist--fetch-next-worker))))))
(defun empv-playlist--probe-file-live-p (probe-file)
  "Return non-nil when PROBE-FILE currently exists."
  (and (stringp probe-file)
       (file-exists-p probe-file)))
(defun empv-playlist--start-ffprobe-worker (file probe-file)
  "Start one async ffprobe worker for FILE using PROBE-FILE."
  (let ((proc nil))
    (setq proc
          (make-process
           :name "empv-ffprobe"
           :buffer (generate-new-buffer " *empv-ffprobe*")
           :command (list "ffprobe" "-v" "quiet" "-print_format" "json"
                          "-show_format" "-show_streams" probe-file)
           :noquery t
           :sentinel
           (lambda (proc _event)
             (unwind-protect
                 (when (eq (process-status proc) 'exit)
                   (let ((empv-playlist--defer-ui-refresh t))
                     (condition-case err
                         (with-current-buffer (process-buffer proc)
                           (if-let* ((parsed (empv-playlist--parse-ffprobe-buffer t))
                                     (incoming (plist-get parsed :info))
                                     (info (empv-playlist--merge-entry-info
                                            (gethash probe-file empv-playlist-metadata-cache)
                                            incoming)))
                               (progn
                                 (remhash probe-file empv-playlist--ffprobe-fail-cache)
                                 (empv--bounded-puthash
                                  probe-file info
                                  empv-playlist-metadata-cache
                                  empv-playlist-metadata-cache-max-size)
                                 (empv-playlist--db-upsert probe-file info (plist-get parsed :json))
                                 (empv-playlist--update-files-by-probe-file probe-file info file))
                             (empv-playlist--mark-ffprobe-failure probe-file)
                             (empv--dbg "ffprobe returned no usable metadata for `%s'" probe-file)))
                       (error
                        (empv-playlist--mark-ffprobe-failure probe-file)
                        (empv--dbg "ffprobe async parse failed (%s): %S" probe-file err)))))
                       (setq empv-playlist--ffprobe-workers
                             (delq proc empv-playlist--ffprobe-workers))
                       (when-let ((timer (process-get proc 'empv-timeout-timer)))
                         (when (timerp timer)
                           (cancel-timer timer)))
                       (when-let ((buf (process-buffer proc)))
                         (when (buffer-live-p buf)
                           (kill-buffer buf)))
               (empv-playlist--fetch-progress-step)
               (empv-playlist--fetch-next-worker)))))
    (push proc empv-playlist--ffprobe-workers)
    (process-put proc 'empv-file file)
    (process-put proc 'empv-probe-file probe-file)
    (when (and (numberp empv-playlist-ffprobe-async-timeout)
               (> empv-playlist-ffprobe-async-timeout 0))
      (process-put
       proc 'empv-timeout-timer
       (run-with-timer
        empv-playlist-ffprobe-async-timeout nil
        (lambda (worker target)
          (when (and (processp worker)
                     (process-live-p worker))
            (empv-playlist--mark-ffprobe-failure target)
            (empv--dbg "ffprobe async timed out (%s)" target)
            (delete-process worker)))
        proc probe-file)))
    (set-process-query-on-exit-flag proc nil)))
(defun empv-playlist--fetch-next-worker ()
  "Background ffprobe scheduler with configurable concurrency."
  (cond
   ((not (empv-playlist--metadata-fetch-allowed-p))
    (empv-playlist-stop-fetch-workers nil))
   ((not (empv-playlist--ffprobe-available-p))
    (empv-playlist-stop-fetch-workers t))
   (t
    (unless empv-playlist--fetch-paused
      (let ((limit (empv-playlist--ffprobe-worker-limit))
            (start-time (float-time))
            (processed 0))
        (while (and empv-playlist--fetch-queue
                    (< (length empv-playlist--ffprobe-workers) limit)
                    (not (empv-playlist--fetch-batch-exhausted-p start-time processed)))
          (let* ((job (pop empv-playlist--fetch-queue))
                 (file (car job))
                 (probe-file (cdr job)))
            (setq processed (1+ processed))
            (cond
             ((not (empv-playlist--probe-file-live-p probe-file))
              (empv-playlist--mark-ffprobe-failure probe-file)
              (empv-playlist--fetch-progress-step))
             ((empv-playlist--ffprobe-failed-recently-p probe-file)
              (empv--dbg "Skip ffprobe retry for `%s' due to failure TTL" probe-file)
              (empv-playlist--fetch-progress-step))
             ((let ((cached (empv-playlist--get-cached-info probe-file)))
                (when cached
                  (empv-playlist--update-files-by-probe-file probe-file cached file)
                  (empv-playlist--fetch-progress-step)
                  t)))
             (t
              (empv-playlist--start-ffprobe-worker file probe-file)))))
        (when (and empv-playlist--fetch-queue
                   (< (length empv-playlist--ffprobe-workers) limit))
          (empv-playlist--schedule-fetch-next-worker)))))))
(defun empv-playlist--delete-marked-ids (ids count)
  "Delete marked playlist IDS asynchronously and refresh after COUNT deletions."
  (if (null ids)
      (progn
        (setq empv-playlist--marked-ids nil)
        (empv-playlist-refresh)
        (message "empv: Deleted %d marked entries" count))
    (empv--send-command
     (list "playlist-remove" (car ids))
     (lambda (_)
       (empv-playlist--delete-marked-ids (cdr ids) count)))))
(defun empv-playlist--render-entries ()
  "Render cached playlist entries in playlist buffer."
  (when-let ((buf (get-buffer empv-playlist-buffer-name)))
    (when (timerp empv-playlist--render-progress-timer)
      (cancel-timer empv-playlist--render-progress-timer)
      (setq empv-playlist--render-progress-timer nil))
    (let ((limit (empv-playlist--render-window-limit)))
      (empv-playlist--reset-ui-caches)
      (setq empv-playlist--render-progress-count limit)
      (empv-playlist--with-window-state-preserved
       buf
       (lambda ()
         (empv-playlist--setup-columns)
         (setq tabulated-list-entries
               (empv-playlist--visible-entries-window limit))
         (tabulated-list-print t)
         (empv-playlist--index-visible-row-markers)))
      (setq empv-playlist--render-stale nil)
      (empv-playlist--complete-pending-jump
       (empv-playlist--render-progress-complete-p))
      (empv-playlist--schedule-render-progress))))
(defun empv-playlist--entry-sort-value (entry column)
  "Return sort value for ENTRY at COLUMN."
  (let* ((file (empv-playlist--entry-file (cadr entry)))
         (info (and file (gethash file empv-playlist--file-to-info))))
    (pcase column
      ('id (or (alist-get 'id info) -1))
      ('duration (or (empv-playlist--parse-number (alist-get 'duration info)) -1))
      ('track (let* ((track (alist-get 'track info))
                     (track-num (empv-playlist--parse-number track)))
                (or track-num (downcase (format "%s" (or track ""))))))
      (_ (downcase (format "%s" (or (alist-get column info) "")))))))
(defun empv-playlist--sort-value-less-p (left right)
  "Whether LEFT should appear before RIGHT."
  (cond
   ((and (numberp left) (numberp right)) (< left right))
   ((numberp left) t)
   ((numberp right) nil)
   (t (string-lessp (format "%s" left) (format "%s" right)))))
(defun empv-playlist--sort-entries (entries column direction)
  "Sort ENTRIES by COLUMN and DIRECTION."
  (let ((value-cache (make-hash-table :test 'eql)))
    (cl-labels
        ((value-of (entry)
           (let* ((id (car entry))
                  (cached (gethash id value-cache empv-playlist--sort-cache-miss)))
             (if (eq cached empv-playlist--sort-cache-miss)
                 (let ((value (empv-playlist--entry-sort-value entry column)))
                   (puthash id value value-cache)
                   value)
               cached))))
      (sort (copy-sequence entries)
            (lambda (left right)
              (let ((left-value (value-of left))
                    (right-value (value-of right)))
                (if (eq direction 'desc)
                    (empv-playlist--sort-value-less-p right-value left-value)
                  (empv-playlist--sort-value-less-p left-value right-value))))))))
(defun empv-playlist--large-sort-p (count)
  "Return non-nil when COUNT should be protected by large sort safeguard."
  (and (integerp empv-playlist-sort-large-threshold)
       (> empv-playlist-sort-large-threshold 0)
       (>= count empv-playlist-sort-large-threshold)))
(defun empv-playlist--apply-sort-if-needed ()
  "Apply remembered sort options to `empv-playlist--entries-cache'."
  (when empv-playlist--sort-column
    (let ((count (length empv-playlist--entries-cache)))
      (if (empv-playlist--large-sort-p count)
          (let ((signature (list empv-playlist--sort-column
                                 empv-playlist--sort-direction
                                 count)))
            (unless (equal signature empv-playlist--sort-large-skip-reported)
              (setq empv-playlist--sort-large-skip-reported signature)
              (empv--display-event
               "Skip automatic playlist sort for large playlist (%d items)"
               count)))
        (setq empv-playlist--sort-large-skip-reported nil)
        (setq empv-playlist--entries-cache
              (empv-playlist--sort-entries empv-playlist--entries-cache
                                           empv-playlist--sort-column
                                           empv-playlist--sort-direction))
        (empv-playlist--invalidate-visible-cache)))))
(defun empv-playlist--vector-move! (items pos-map from to)
  "Move ITEMS element from FROM to TO and refresh POS-MAP in-place."
  (unless (= from to)
    (let ((moved (aref items from)))
      (if (< from to)
          (cl-loop for i from from below to
                   do (aset items i (aref items (1+ i)))
                   do (puthash (aref items i) i pos-map))
        (cl-loop for i downfrom from above to
                 do (aset items i (aref items (1- i)))
                 do (puthash (aref items i) i pos-map)))
      (aset items to moved)
      (puthash moved to pos-map))))
(defun empv-playlist--list-move (items from to)
  "Move element in ITEMS from FROM index to TO index."
  (if (= from to)
      items
    (let* ((item (nth from items))
           (without (append (cl-subseq items 0 from)
                            (cl-subseq items (1+ from)))))
      (append (cl-subseq without 0 to)
              (list item)
              (cl-subseq without to)))))
(defun empv-playlist--sync-order-to-mpv (ordered-ids)
  "Sync ORDERED-IDS as the new mpv playlist order."
  (let* ((count (length ordered-ids))
         (current (if (> count 0) (vconcat (number-sequence 0 (1- count))) []))
         (pos-map (make-hash-table :test 'eql))
         (moves 0))
    (dotimes (i count)
      (puthash (aref current i) i pos-map))
    (cl-loop for target-pos from 0
             for wanted-id in ordered-ids
             do (let ((from-pos (gethash wanted-id pos-map)))
                  (when (and (numberp from-pos) (/= from-pos target-pos))
                    (setq moves (1+ moves))
                    (empv--cmd 'playlist-move `(,from-pos ,target-pos))
                    (empv--maybe-yield moves empv-playlist-sort-sync-yield-step)
                    (empv-playlist--vector-move! current pos-map from-pos target-pos))))))
(defun empv-playlist--large-playlist-for-sort-sync-p ()
  "Whether current playlist should skip sort sync due to large size."
  (let ((threshold empv-playlist-sort-sync-large-threshold))
    (and (integerp threshold)
         (> threshold 0)
         (>= (length empv-playlist--entries-cache) threshold))))
(defun empv-playlist--should-sync-sort-to-mpv (&optional ask-sync)
  "Whether current sorting action should sync to mpv.
When ASK-SYNC is non-nil and `empv-playlist-sort-sync-to-mpv' is nil, ask user."
  (let* ((count (length empv-playlist--entries-cache))
         (large? (empv-playlist--large-playlist-for-sort-sync-p)))
    (cond
     ((and large? ask-sync)
      (y-or-n-p (format "Playlist has %d items; sync sorted order to mpv anyway? " count)))
     (large?
      (empv--display-event "Skip syncing sort to mpv for large playlist (%d items)" count)
      nil)
     ((eq empv-playlist-sort-sync-to-mpv t) t)
     ((eq empv-playlist-sort-sync-to-mpv 'ask)
      (y-or-n-p "Sync sorting result to mpv playlist? "))
     (ask-sync
      (y-or-n-p "Sync sorting result to mpv playlist? "))
     (t nil))))
(defun empv-playlist--visible-ordered-ids ()
  "Return current visible row IDs in buffer order."
  (let (ids)
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((id (tabulated-list-get-id)))
          (when (numberp id)
            (push id ids)))
        (forward-line 1)))
    (nreverse ids)))
(defun empv-playlist--reorder-cache-by-ids (ordered-ids)
  "Reorder `empv-playlist--entries-cache' according to ORDERED-IDS."
  (let ((id-map (make-hash-table :test 'eql))
        (new-cache nil)
        (seen (make-hash-table :test 'eql)))
    (dolist (entry empv-playlist--entries-cache)
      (puthash (car entry) entry id-map))
    (dolist (id ordered-ids)
      (when-let ((entry (gethash id id-map)))
        (puthash id t seen)
        (push entry new-cache)))
    (dolist (entry empv-playlist--entries-cache)
      (unless (gethash (car entry) seen)
        (push entry new-cache)))
    (setq empv-playlist--entries-cache (nreverse new-cache))
    (empv-playlist--invalidate-visible-cache)))
(defun empv-playlist--tabulated-list-col-sort-around (orig-fn &rest args)
  "Around advice for `tabulated-list-col-sort' in `empv-playlist-mode'."
  (let ((empv-playlist? (eq major-mode 'empv-playlist-mode)))
    (prog1
        (apply orig-fn args)
      (when empv-playlist?
        (let ((ordered-ids (empv-playlist--visible-ordered-ids)))
          (when ordered-ids
            (empv-playlist--reorder-cache-by-ids ordered-ids)
            (when (empv-playlist--should-sync-sort-to-mpv)
              (empv-playlist--sync-order-to-mpv ordered-ids)
              (setq empv-playlist--sort-column nil)
              (setq empv-playlist--sort-direction 'asc)
              (empv-playlist-refresh))))))))
(defun empv-playlist--manual-move-to-index (target-index)
  "Move current entry to TARGET-INDEX in displayed order."
  (let* ((id (tabulated-list-get-id))
         (entries empv-playlist--entries-cache)
         (from-index (cl-position id entries :key #'car :test #'eql))
         (needs-full-sync (or empv-playlist--sort-column
                              empv-playlist--filter-text)))
    (unless (numberp from-index)
      (user-error "Current entry not found"))
    (unless (and (>= target-index 0) (< target-index (length entries)))
      (user-error "Target position out of range"))
    (setq empv-playlist--entries-cache
          (empv-playlist--list-move entries from-index target-index))
    (empv-playlist--invalidate-visible-cache)
    (setq empv-playlist--sort-column nil)
    (setq empv-playlist--sort-direction 'asc)
    (if needs-full-sync
        (when (empv-playlist--should-sync-sort-to-mpv t)
          (empv-playlist--sync-order-to-mpv (mapcar #'car empv-playlist--entries-cache)))
      (empv--cmd 'playlist-move `(,from-index ,target-index)))
    (empv-playlist-refresh)))
(defun empv-playlist--setup-columns ()
  "Set tabulated columns for playlist buffer."
  (setq empv-playlist--active-columns (empv-playlist--active-columns-computed))
  (setq empv-playlist--column-index-map (make-hash-table :test 'eq))
  (cl-loop for column in empv-playlist--active-columns
           for index from 0
           do (puthash column index empv-playlist--column-index-map))
  (unless (and tabulated-list-format
               (equal empv-playlist--active-columns empv-playlist--column-layout-signature))
    (setq tabulated-list-format
          (apply
           #'vector
           (mapcar
            (lambda (column)
              (pcase-let ((`(,_ ,name ,width) (assq column empv-playlist--column-specs)))
                (list name width t)))
            empv-playlist--active-columns)))
    (setq tabulated-list-padding 2
          empv-playlist--column-layout-signature
          (copy-sequence empv-playlist--active-columns))
    (tabulated-list-init-header)))
;;;; Modes
(define-derived-mode empv-playlist-mode tabulated-list-mode "empv-Playlist"
  "Major mode for managing empv playlist."
  (empv-playlist--setup-columns)
  (add-hook 'kill-buffer-hook #'empv-playlist--on-buffer-kill nil t))
;;;; Setup
(add-hook 'empv-player-state-changed-hook #'empv--save-resume-state-on-stop)
(add-hook 'kill-emacs-hook #'empv--save-resume-state)
(add-hook 'kill-emacs-hook #'empv--flush-event-log)
(unless (advice-member-p #'empv-playlist--tabulated-list-col-sort-around 'tabulated-list-col-sort)
  (advice-add 'tabulated-list-col-sort :around #'empv-playlist--tabulated-list-col-sort-around))
;;;; Interactive Functions
;;;; Essential functions
;;;###autoload
(defun empv-play-or-enqueue (uri)
  "Play or enqueue the URI based on user input.
URI might be a string or a list of strings."
  (interactive "sEnter an URI to play: ")
  (let ((playlist-like?
         (or (listp uri)
             (and (stringp uri) (empv--playlist-file-p uri)))))
    (if (not (empv--running?))
        ;; Fresh start behavior: enqueue target and play immediately.
        (empv--play-uri uri)
      (if playlist-like?
          (empv--select-action _
            "Play" → (empv-enqueue-next uri t)
            "Enqueue last" → (empv-enqueue uri)
            "Enqueue first" → (empv-enqueue-next uri)
            "Replace playlist and play" → (empv-play uri))
        (empv--select-action _
          "Play" → (empv-enqueue-next uri t)
          "Enqueue last" → (empv-enqueue uri)
          "Enqueue first" → (empv-enqueue-next uri))))))
(defun empv-start (&rest uris)
  "Start mpv using `empv-mpv-command' with given URIS."
  (interactive)
  (unless (empv--running?)
    (empv--dbg "Starting MPV.")
    (setq empv--shutting-down nil)
    (empv--cleanup-stale-socket)
    (apply #'empv--make-process uris)
    (empv--make-network-process)
    (unless (and empv--process
                 (process-live-p empv--process)
                 empv--network-process
                 (process-live-p empv--network-process))
      (let* ((process-status (and (processp empv--process)
                                  (process-status empv--process)))
             (exit-status (and (processp empv--process)
                               (memq process-status '(exit signal))
                               (process-exit-status empv--process))))
        (setq empv--process nil
              empv--network-process nil)
        (user-error
         "Failed to start mpv IPC process; check `%s' and `empv-mpv-args' (status: %s%s)"
         empv-mpv-binary
         (or process-status 'unknown)
         (if exit-status
             (format ", exit=%s" exit-status)
           ""))))
    (pcase-dolist (`(,prop . ,handler) empv--core-observers)
      (empv-observe prop handler))
    (empv-event 'file-loaded #'empv--video-one-shot-on-file-loaded)
    (run-hooks 'empv-init-hook)))
;;;###autoload
(defun empv-play (path &optional interactive?)
  "Play PATH or URI.
When PATH is a local directory, delegate to `empv-play-directory'.
When PATH is a local file, delegate to `empv-play-file'.
Otherwise, play it as a raw URI.
PATH also might be a list of URIs.  In that case all items are enqueued
and the first one starts playing.
When called from `dired-mode', use selected items from current buffer.
Rectangle-mark selection takes priority over normal marks.  With prefix
argument, marked directories are scanned recursively."
  (interactive
   (empv--interactive-play-targets))
  (cond
   ((listp path)
    (if interactive?
        (empv-play-or-enqueue path)
      (empv--play-uri path)))
   ((and (stringp path) (file-directory-p path))
    (empv-play-directory path))
   ((and (stringp path) (file-exists-p path))
    (empv-play-file path))
   (t
    (empv--play-uri path))))
(defun empv-seek (target &optional type)
  "Change the playback position according to TARGET.
TYPE is `(\"relative\")' by default.  It can be one of the
following or combination of them (like `(\"absolute\"
\"keyframes\")'):
relative (default)
    Seek relative to current position (a negative value seeks backwards).
absolute
    Seek to a given time (a negative value starts from the end of the file).
absolute-percent
    Seek to a given percent position.
relative-percent
    Seek relative to current position in percent.
keyframes
    Always restart playback at keyframe boundaries (fast).
exact
    Always do exact/hr/precise seeks (slow).
Some examples:
    (empv-seek \"33:27\" \\='(\"absolute\")) -> Jump exactly to 33:27.
    (empv-seek \"40\" \\='(\"relative\"))    -> Seek +40 seconds
See this[1] for more information.
[1]: https://mpv.io/manual/master/#command-interface-seek-%3Ctarget%3E-[%3Cflags%3E]"
  (interactive
   (let ((type (list (empv--select-action "How? " ("relative" "absolute" "relative-percent" "absolute-percent" "keyframes" "exact"))))
         (target (read-string "Target: ")))
     (list target type)))
  (empv--cmd 'seek `(,target ,(string-join (or type '("relative")) "+"))))
;;;###autoload
(defun empv-play-file (path)
  "Play given PATH.
If PATH is a video file, ask whether to play as video immediately
or continue as audio."
  (interactive "fPlay file: ")
  (setq path (expand-file-name path))
  (cond
   ((empv--video-file-p path)
    (empv--select-action _
      "Play as video now" → (empv--with-video-enabled
                              (empv--play-uri path))
      "Play as audio" → (empv-play-or-enqueue path)))
   (t
    (empv-play-or-enqueue path))))
;;;###autoload
(defun empv-play-directory (path &optional recursively?)
  "Enqueue given files under PATH.
If called interactively, shows a prompt to select a directory.  By
default this directory is `default-directory'.  If you want this
function to start the prompt in same directory everytime, please
see `empv-base-directory'."
  (interactive
   (let ((directory (read-directory-name "Select directory to enqueue: " empv-base-directory nil t))
         (recursively (y-or-n-p "Include files from subdirectories? ")))
     (list directory recursively)))
  (thread-last
    (empv--find-files
     path
     (empv--playable-extensions)
     (if recursively? empv-max-directory-search-depth 1))
    (mapcar (lambda (it) (expand-file-name it path)))
    (empv-play-or-enqueue)))
;;;###autoload
(defun empv-play-video ()
  "Interactively select and play a video file from `empv-video-dir'."
  (interactive)
  (empv--with-video-enabled
   (empv-play-or-enqueue
    (empv--select-file "Select a video file:" empv-video-dir empv-video-file-extensions))))
;;;###autoload
(defun empv-play-audio ()
  "Interactively select and play an audio file from `empv-audio-dir'."
  (interactive)
  (empv-play-or-enqueue
   (empv--select-file "Select an audio file:" empv-audio-dir empv-audio-file-extensions)))
;;;###autoload
(defun empv-resume ()
  "Resume last saved session, fallback to `empv-play' when unavailable."
  (interactive)
  (let* ((state (empv--resume-state-read))
         (playlist-raw (and state (alist-get 'playlist state)))
         (playlist (and (listp playlist-raw)
                        (seq-filter
                         (lambda (it)
                           (and (stringp it)
                                (not (string-empty-p (string-trim it)))))
                         playlist-raw))))
    (if (not playlist)
        (call-interactively #'empv-play)
      (let ((target-index (empv--resume-state-target-index state playlist))
            (saved-loop-file (alist-get 'loop-file state))
            (saved-loop-playlist (alist-get 'loop-playlist state))
            (saved-random-mode (alist-get 'random-mode state)))
        (setq empv-playlist-random-mode (eq saved-random-mode t))
        (empv--replace-playlist-from-list playlist)
        ;; Wait briefly so mpv receives playlist replacement before jumping index.
        (run-with-timer
         0.2 nil
         (lambda (index loop-file loop-playlist)
           (when (and (numberp index) (>= index 0))
             (empv--cmd 'set_property `(playlist-pos ,index)))
           (when loop-file
             (empv--cmd 'set_property `(loop-file ,loop-file)))
           (when loop-playlist
             (empv--cmd 'set_property `(loop-playlist ,loop-playlist)))
           (empv--cmd 'set_property '(pause :json-false))
           (empv-playlist--refresh-soon-if-visible))
         target-index saved-loop-file saved-loop-playlist)
        (empv--display-event
         "Resumed saved session (%d items, item %d)"
         (length playlist)
         (1+ target-index))))))
;;;###autoload
(empv-defcmd empv-pause set_property '(pause t) "Pause the playback.")
;;;###autoload
(empv-defcmd empv-toggle cycle '(pause)
  "Toggle the playback."
  :refresh-runtime t)
;;;###autoload
(empv-defcmd empv-current-loop-on
    (('set_property '(loop-playlist no))
     ('set_property '(loop-file inf)))
  nil
  "Turn on loop for current file."
  :msg "↻ File loop on.")
;;;###autoload
(empv-defcmd empv-current-loop-off set_property '(loop-file no)
  "Turn off loop for current file."
  :msg "File loop off.")
(defun empv-toggle-current-loop ()
  "Turn on or off the loop for current file."
  (interactive)
  (empv--let-properties '(loop-file)
    (if (equal .loop-file "inf")
        (empv--cmd 'set_property '(loop-file no))
      (empv--cmd 'set_property '(loop-playlist no))
      (empv--cmd 'set_property '(loop-file inf)))))
;;;###autoload
(defun empv-volume-up ()
  "Up the volume to a max of 100%."
  (interactive)
  (empv--let-properties '(volume-max)
    (empv--transform-property 'volume
      (lambda (current) (min (floor (+ current empv-volume-step)) (or .volume-max 100))))))
;;;###autoload
(defun empv-volume-down ()
  "Down the volume to a min of 0%."
  (interactive)
  (empv--transform-property 'volume (lambda (current) (max (floor (- current empv-volume-step)) 0))))
;;;###autoload
(defun empv-set-volume ()
  "Set the exact volume."
  (interactive)
  (empv--let-properties '(volume-max)
    (empv--transform-property 'volume
      (lambda (current)
        (max 0 (min (or .volume-max 100) (floor (read-number (format "Volume (0-%s, current %s): " (floor (or .volume-max 100)) (floor current))))))))))
;;;###autoload
(empv-defcmd empv-toggle-mute cycle '(mute)
  "Toggle mute state."
  :refresh-runtime t)
;;;###autoload
(defun empv-set-playback-speed ()
  "Set the exact playback speed."
  (interactive)
  (empv--transform-property 'speed
    (lambda (speed)
      (read-string (format "Speed (current %s): " speed)))))
;;;###autoload
(empv-defcmd empv-playback-speed-down add '(speed -0.25)
  "Lower the playback speed by `0.25'."
  :refresh-runtime t)
;;;###autoload
(empv-defcmd empv-playback-speed-up add '(speed 0.25)
  "Increase the playback speed by `0.25'."
  :refresh-runtime t)
;;;###autoload
(defun empv-toggle-video ()
  "Toggle the video display.
You can press \"_\" to hide it again when you are focused on
MPV."
  (interactive)
  (empv--cmd
   'get_property 'vid
     (if (or (eq it :json-false)
             (equal it "no")
             (equal it 0))
         (progn
           (empv--cmd 'set_property '(force-window immediate))
           (empv--cmd 'set_property '(vid auto)))
     (empv--cmd 'set_property '(vid no))
     (empv--cmd 'set_property '(force-window no)))))
;;;###autoload
(defun empv-exit ()
  "Shut down mpv."
  (interactive)
  (unless empv--shutting-down
    (setq empv--shutting-down t)
    (unwind-protect
	(progn
	  (empv--save-resume-state)
	  (when (timerp empv--resume-save-timer)
	    (cancel-timer empv--resume-save-timer)
	    (setq empv--resume-save-timer nil))
		  (when (timerp empv--filter-continuation-timer)
            (cancel-timer empv--filter-continuation-timer)
            (setq empv--filter-continuation-timer nil))
          (when (timerp empv--filter-large-line-timer)
            (cancel-timer empv--filter-large-line-timer)
            (setq empv--filter-large-line-timer nil
                  empv--filter-large-line-pending nil))
	          (when (timerp empv--metadata-change-timer)
	            (cancel-timer empv--metadata-change-timer)
	            (setq empv--metadata-change-timer nil
                  empv--metadata-change-pending nil))
          (empv-playlist--cancel-timers)
          (empv-playlist--clear-observers)
          (dolist (variable '(empv--network-process empv--process))
            (when-let ((process (symbol-value variable)))
              (set-process-sentinel process nil)
              (set variable (delete-process process))))
          (setq empv--callback-table (make-hash-table :test 'equal)
                empv--media-title-cache (make-hash-table :test 'equal))
          (clrhash empv-playlist--runtime-observer-callbacks)
          (clrhash empv-playlist--runtime-observer-ids)
	          (clrhash empv-playlist--ffprobe-fail-cache)
	          (empv-playlist-stop-fetch-workers t)
	          (empv-playlist--uninstall-window-hooks)
          (empv-playlist--clear-view-caches)
          (empv-playlist--clear-buffer-content)
          (empv--flush-event-log)
	          (dolist (binding empv--exit-reset-variables)
	            (set (car binding) (cdr binding)))
          (setq empv--process-buffer "")
          (empv--set-media-title nil)
          (empv--set-player-state nil)
          (when empv-playlist--metadata-db
            (ignore-errors
              (sqlite-close empv-playlist--metadata-db))
            (setq empv-playlist--metadata-db nil)))
      (setq empv--shutting-down nil))))
;;;###autoload
(defun empv-save-and-exit ()
  "Exit and save the current playing position.
Playing that file later will seek to the previous position on
start.  This is equivalent to doing `Shift + q' on an mpv
window."
  (interactive)
  (empv--cmd
   'quit-watch-later '()
   (empv-exit)))
;;;###autoload
(defun empv-toggle-event-display ()
  "Toggle displaying events.
See `empv-display-events' for details."
  (interactive)
  (setq empv-display-events (not empv-display-events))
  (empv--display-event "Display event mode is %s" empv-display-events))
;;;###autoload
(defun empv-toggle-debug ()
  "Toggle debug mode."
  (interactive)
  (setq empv--dbg (not empv--dbg))
  (empv--display-event  "Debug mode is %s" empv--dbg))
;;;###autoload
(defun empv-doctor ()
  "Run basic runtime diagnostics for empv dependencies and state."
  (interactive)
  (let* ((mpv-path (executable-find empv-mpv-binary))
         (ffprobe-path (executable-find "ffprobe"))
         (sqlite-ready (empv-playlist--sqlite-available-p))
         (running (empv--running?))
         (process-live (and empv--process (process-live-p empv--process)))
         (network-live (and empv--network-process (process-live-p empv--network-process)))
         (socket-exists (and (stringp empv-socket-file) (file-exists-p empv-socket-file)))
         (db-file (expand-file-name empv-playlist-metadata-db-file))
         (db-dir (file-name-directory db-file))
         (db-dir-ok (and db-dir (or (file-directory-p db-dir)
                                    (file-writable-p (directory-file-name db-dir)))))
         (buf (get-buffer-create "*empv-doctor*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "empv doctor\n\n")
        (dolist (line
                 `(("mpv binary:" . ,(or mpv-path "NOT FOUND"))
                   ("ffprobe binary:" . ,(or ffprobe-path "NOT FOUND"))
                   ("sqlite support:" . ,(if sqlite-ready "OK" "UNAVAILABLE"))
                   ("empv running:" . ,(if running "YES" "NO"))
                   ("player process:" . ,(if process-live "LIVE" "NOT LIVE"))
                   ("network process:" . ,(if network-live "LIVE" "NOT LIVE"))
                   ("ipc socket:" . ,(format "%s (%s)" (or empv-socket-file "-") (if socket-exists "exists" "missing")))
                   ("metadata db file:" . ,db-file)
                   ("db dir writable:" . ,(if db-dir-ok "YES" "NO"))
                   ("scan cache ttl:" . ,(or empv-file-scan-cache-ttl "disabled"))
                   ("scan workers:" . ,(format "%d max / %d live" (empv-playlist--ffprobe-worker-limit) (length empv-playlist--ffprobe-workers)))
                   ("scan progress:" . ,(format "%d/%d%s" empv-playlist--fetch-done empv-playlist--fetch-total (if empv-playlist--fetch-paused " (paused)" "")))))
          (insert (format "%-17s %s\n" (car line) (cdr line))))
        (goto-char (point-min)))
      (special-mode))
    (pop-to-buffer buf)))
;;;; Interactive - Playlist
;;;###autoload
(defun empv-enqueue (uri)
  "Like `empv-play' but add the given URI to end of the playlist.
URI might be a list of URIs, then they are all enqueued in order."
  (interactive "sEnter an URI to play: ")
  (if (listp uri)
      (dolist (u uri)
        (empv-enqueue u))
    (when (string-prefix-p "~/" uri)
      (setq uri (expand-file-name uri)))
    (empv--cmd 'loadfile `(,uri append-play))
    (empv--display-event "Enqueued %s" uri)))
(defun empv-enqueue-next (uri &optional play-now?)
  "Like `empv-enqueue' but insert URI(s) right after current item.
When PLAY-NOW? is non-nil, jump to the first inserted URI immediately."
  (interactive "sEnter an URI to play: ")
  (let ((uris (if (listp uri) uri (list uri))))
    (setq uris (seq-filter
                (lambda (it)
                  (and (stringp it)
                       (not (string-empty-p (string-trim it)))))
                uris))
    (when uris
      (empv--let-properties '(playlist playlist-pos)
        (let* ((len (length .playlist))
               (idx (empv-playlist--parse-number .playlist-pos))
               (insert-at (if (and (numberp idx) (>= idx 0))
                              (1+ idx)
                            len))
               (first-index insert-at))
          (dolist (u uris)
            (empv-enqueue u))
          ;; Keep insertion order stable when moving appended items.
          (cl-loop for i from 0 below (length uris)
                   do (empv--cmd 'playlist-move
                                 `(,(+ len i) ,(+ insert-at i))))
          (when play-now?
            (empv--cmd 'playlist-play-index first-index)
            (empv--cmd 'set_property '(pause :json-false)))
          (empv-playlist--refresh-soon-if-visible))))))
(defun empv-playlist--random-next-index (count current)
  "Return a random index in COUNT, avoiding CURRENT when possible."
  (cond
   ((<= count 0) nil)
   ((= count 1) 0)
   ((and (numberp current) (>= current 0) (< current count))
    (let ((pick (random (1- count))))
      (if (>= pick current) (1+ pick) pick)))
   (t
    (random count))))
(defun empv-playlist--play-random-next ()
  "Jump to a random next playlist item."
  (empv--let-properties '(playlist playlist-pos)
    (let* ((count (length .playlist))
           (current (empv-playlist--parse-number .playlist-pos))
           (target (empv-playlist--random-next-index count current)))
      (when (numberp target)
        (empv--cmd 'set_property `(playlist-pos ,target))
        (empv-playlist--refresh-soon-if-visible)))))
;;;###autoload
(defun empv-playlist-next ()
  "Play next in the playlist."
  (interactive)
  (when (numberp empv--video-one-shot-source-pos)
    (setq empv--video-one-shot-source-pos nil)
    (setq empv--video-one-shot-source-path nil)
    (empv--disable-video-output))
  (if empv-playlist-random-mode
      (empv-playlist--play-random-next)
    (empv--cmd 'playlist-next))
  (empv-playlist--refresh-soon-if-visible))
;;;###autoload
(empv-defcmd empv-playlist-prev playlist-prev nil
  "Play previous in the playlist."
  :refresh t)
;;;###autoload
(empv-defcmd empv-playlist-clear playlist-clear nil
  "Clear the current playlist."
  :msg "Playlist cleared.")
;;;###autoload
(empv-defcmd empv-playlist-shuffle playlist-shuffle nil
  "Shuffle the current playlist order once."
  :refresh t :msg "Playlist shuffled.")
(defun empv-playlist-toggle-random-mode ()
  "Toggle random mode for `empv-playlist-next'."
  (interactive)
  (setq empv-playlist-random-mode (not empv-playlist-random-mode))
  (empv--display-event "Playlist random mode %s"
                       (if empv-playlist-random-mode "on" "off"))
  (empv-playlist--update-header-line))
;;;###autoload
(defun empv-playlist-select ()
  "Select a playlist entry and play it."
  (interactive)
  (empv--playlist-select-item-and
   (empv-playlist-play item)))
;;;###autoload
(defun empv-playlist-select-video ()
  "Select a playlist entry, play it and force video mode on."
  (interactive)
  (empv--playlist-select-item-and
   (let* ((id (empv-playlist--parse-number (alist-get 'index item)))
          (path (alist-get 'filename item)))
     (setq empv--video-one-shot-source-pos (and (numberp id) id))
     (setq empv--video-one-shot-source-path (and (stringp path) path)))
   (setq empv--video-one-shot-force-vid-auto-once t)
   (empv--with-video-enabled
    (empv-playlist-play item))))
;;;###autoload
(empv-defcmd empv-playlist-loop-on
    (('set_property '(loop-file no))
     ('set_property '(loop-playlist inf)))
  nil
  "Turn on loop for playlist."
  :msg "↻ Playlist loop on.")
;;;###autoload
(empv-defcmd empv-playlist-loop-off set_property '(loop-playlist no)
  "Turn off loop for playlist."
  :msg "Playlist loop off.")
(defun empv-toggle-playlist-loop ()
  "Turn on or off the loop for current file."
  (interactive)
  (empv--let-properties '(loop-playlist)
    (if (equal .loop-playlist "inf")
        (empv--cmd 'set_property '(loop-playlist no))
      (empv--cmd 'set_property '(loop-file no))
      (empv--cmd 'set_property '(loop-playlist inf)))))
;;;###autoload
(defun empv-playlist-save-to-file (&optional filename)
  "Save the current playlist to FILENAME."
  (interactive
   (list
    (let ((fname (read-file-name "Save playlist to (extension must be .m3u): " (file-name-as-directory empv-playlist-dir) "")))
      (when (and fname (not (string-empty-p fname)))
        fname))))
  (empv--playlist-apply #'empv--playlist-save-to-file filename))
;;;###autoload
(defun empv-playlist-load-from-file ()
  "Load a playlist from `empv-playlist-dir'."
  (interactive)
  (empv-play-or-enqueue
   (empv--select-file "Select a playlist file:" empv-playlist-dir '("m3u"))))
;;;###autoload
(defun empv-display-current (arg)
  "Display currently playing item's title and media player state.
If ARG is non-nil, then also put the title to `kill-ring'.
The display format is determined by the
`empv-display-current-format' variable, see it's documentation"
  (interactive "P")
  (empv--let-properties '(playlist-pos-1
                          playlist-count
                          time-pos percent-pos duration
                          metadata media-title path
                          pause paused-for-cache loop-file loop-playlist
                          chapter chapter-list
                          volume option-info/volume/default-value
                          speed option-info/speed/default-value
                          file-format)
    (let ((title (string-trim (empv--create-media-summary-for-notification .metadata .path .media-title)))
          (state (cond
                  ((eq .paused-for-cache t) (propertize "Buffering..." 'face '(:foreground "gold")))
                  ((eq .pause t) (propertize "Paused" 'face '(:foreground "grey")))
                  (t (propertize "Playing" 'face '(:foreground "green")))))
          (empv-display-events t))
      (empv--display-event
       "%s"
       (seq-reduce
        (lambda (output replacement)
          (replace-regexp-in-string
           (regexp-quote (car replacement))
           (cdr replacement)
           output
           t
           t))
        `(("#{state}" . ,state)
          ("#{item-loop-indicator}" . ,(if (eq :json-false .loop-file) "" " ↻"))
          ("#{time-pos}" . ,(format "%s" (empv--format-clock (or .time-pos 0))))
          ("#{duration}" . ,(format "%s" (empv--format-clock (or .duration 0))))
          ("#{percent-pos}" . ,(format "%d" (or .percent-pos 0)))
          ("#{playlist-pos}" . ,(format "%s" .playlist-pos-1))
          ("#{playlist-count}" . ,(format "%s" .playlist-count))
          ("#{playlist-loop-indicator}" . ,(if (eq :json-false .loop-playlist) "" " ↻"))
          ("#{volume}" . ,(if (not (= .volume (or .option-info/volume/default-value 100)))
                              (concat ", " (propertize (format "🔊 %s" (floor .volume)) 'face 'bold))
                            ""))
          ("#{speed}" . ,(if (not (= .speed (or .option-info/speed/default-value 1)))
                             (concat ", " (propertize (format "⏩ %s" .speed) 'face 'bold))
                           ""))
          ("#{title}" . ,(propertize title 'face 'bold))
          ("#{chapter}" . ,(if .chapter
                               (empv--format-chapter .chapter-list .chapter .time-pos .duration)
                             "")))
        (if (stringp empv-display-current-format)
            empv-display-current-format
          (cdr (or (seq-find (lambda (it)
                               (when (stringp (car it))
                                 (seq-some
                                  (lambda (format)
                                    (string-search format (or .file-format "")))
                                  (mapcar #'string-trim
                                          (split-string (car it) "," t)))))
                             empv-display-current-format)
                   (assoc 't empv-display-current-format))))))
      (when arg
        (kill-new title)))))
;;;###autoload
(defun empv-display-current-compact (arg)
  "Display current track with compact template.
If ARG is non-nil, also copy title to `kill-ring'."
  (interactive "P")
  (let ((empv-display-current-format empv-display-current-format-compact))
    (empv-display-current arg)))
(defun empv-copy-path ()
  "Copy the path of currently playing item."
  (interactive)
  (empv--let-properties '(path)
    (if (not .path)
        (user-error "Nothing is currently playing")
      (empv--display-event "URI copied: %s" (empv--clean-uri .path))
      (kill-new (empv--clean-uri .path)))))
(defun empv-get-current-path ()
  "Return the path of the currently playing item."
  (interactive)
  (let ((path (when (empv--running?)
                (condition-case nil
                    (empv--clean-uri
                     (empv--send-command-sync '("get_property" "path")
                                              empv-resume-state-sync-timeout nil))
                  (error nil)))))
    (when (called-interactively-p 'interactive)
      (let ((empv-display-events t))
        (if path
            (empv--display-event "%s" path)
          (empv--display-event "Nothing is playing"))))
    path))
;;;; Interactive - Chapters
(empv-defcmd empv-chapter-prev add '(chapter -1)
  "Seek to previous chapter in current media file.")
(empv-defcmd empv-chapter-next add '(chapter 1)
  "Seek to next chapter in current media file.")
(defun empv-chapter-select ()
  "Select a chapter to seek in current media file."
  (interactive)
  (empv--let-properties '(chapter chapter-list)
    (let* ((chapters (seq-map-indexed (lambda (it it-index) `(,@it (id . ,it-index))) .chapter-list))
           (result (alist-get
                    'id
                    (empv--completing-read-object
                     "Select chapter: "
                     chapters
                     :formatter (lambda (it)
                                  (let ((id (alist-get 'id it)))
                                    (format "%s %s"
                                            (alist-get 'title it id)
                                            (or (and (= .chapter id) empv--playlist-current-indicator) ""))))
:sort? nil))))
       (empv--cmd 'set_property `(chapter ,result)))))
;;;###autoload
(defun empv-playlist-metadata-db-update ()
  "Update metadata rows already stored in sqlite cache.
When ffprobe is unavailable, update title/artist by filename rules."
  (interactive)
  (when (and (called-interactively-p 'interactive)
             (empv--running?))
    (condition-case err
        (empv--send-command-sync '("get_property" "playlist-count")
                                 empv-resume-state-sync-timeout t)
      (error
       (user-error "Metadata DB 更新前检查失败（mpv IPC 超时）: %s"
                   (error-message-string err)))))
  (let ((db (empv-playlist--db-ensure-open))
        (ffprobe-available (empv-playlist--ffprobe-available-p))
        (cleanup nil))
    (unless db
      (user-error "SQLite metadata cache is unavailable"))
    (setq cleanup (empv-playlist--metadata-db-cleanup db))
    (let* ((rows (condition-case err
                     (sqlite-select db "SELECT basename, last_path FROM empv_ffprobe_cache")
	                   (error
	                    (empv--dbg "SQLite list rows failed: %S" err)
	                    nil)))
	           (row-count (length rows))
	           (updated 0)
	           (skipped 0)
	           (failed 0)
	           (processed 0))
	      (when (and (called-interactively-p 'interactive)
	                 (integerp empv-playlist-metadata-db-update-large-threshold)
	                 (> empv-playlist-metadata-db-update-large-threshold 0)
	                 (>= row-count empv-playlist-metadata-db-update-large-threshold)
	                 (not (y-or-n-p
	                       (format "Update %d metadata DB rows synchronously? "
	                               row-count))))
	        (user-error "Metadata DB update canceled"))
	      (dolist (row rows)
        (setq processed (1+ processed))
        (empv--maybe-yield processed empv-playlist-metadata-db-yield-step)
        (let* ((basename (empv-playlist--db-row-ref row 0))
               (last-path (empv-playlist--db-row-ref row 1)))
          (cond
           ((not (stringp last-path))
            (setq skipped (1+ skipped))
            (empv--dbg "Skip DB row `%s`: missing last_path" basename))
           (t
            (pcase (empv-playlist--metadata-reconcile-one
                    last-path ffprobe-available db)
              ('updated (setq updated (1+ updated)))
              ('failed (setq failed (1+ failed)))
              (_ (setq skipped (1+ skipped))))))))
      (empv--display-event
       "Metadata DB updated: %d updated, %d skipped, %d failed, cleanup removed %d"
       updated skipped failed (alist-get 'removed cleanup 0))
      (message "empv: Metadata DB updated: %d updated, %d skipped, %d failed, cleanup removed %d"
               updated skipped failed (alist-get 'removed cleanup 0))
      `((updated . ,updated)
        (skipped . ,skipped)
        (failed . ,failed)
        (cleanup . ,cleanup)))))
(defun empv-playlist-toggle-fetch-pause ()
  "Pause or resume background ffprobe fetch scheduling internally."
  (setq empv-playlist--fetch-paused (not empv-playlist--fetch-paused))
  (if empv-playlist--fetch-paused
      (message "empv: Metadata fetch paused")
      (message "empv: Metadata fetch resumed")
      (empv-playlist--fetch-next-worker))
  (empv-playlist--update-header-line))
(empv-defcmd empv-playlist-toggle-pause cycle '(pause)
  "Toggle playback pause from `empv-playlist-mode'."
  :refresh-runtime t)
(defun empv-playlist--current-tabulated-id ()
  "Return current `tabulated-list-mode' entry id."
  (funcall (symbol-function 'tabulated-list-get-id)))
(defun empv-playlist--row-id-at-point (&optional error-if-missing)
  "Return numeric playlist row id at point.
When ERROR-IF-MISSING is non-nil, signal a `user-error'."
  (let ((id (empv-playlist--current-tabulated-id)))
    (cond
     ((numberp id) id)
     (error-if-missing
      (user-error "No playlist item at point")))))
(defun empv-playlist--set-marked-at-point (marked)
  "Mark or unmark the playlist row at point according to MARKED."
  (when-let ((id (empv-playlist--row-id-at-point)))
    (if marked
        (cl-pushnew id empv-playlist--marked-ids :test #'eql)
      (setq empv-playlist--marked-ids (delq id empv-playlist--marked-ids)))
    (when (empv-playlist--set-row-marked id marked)
      (empv-playlist--mark-rows-dirty (list id))
      (empv-playlist--soft-refresh))
    (forward-line 1)))
(defun empv-playlist--prepare-one-shot-video (id &optional source-path)
  "Prime one-shot video replay state for playlist entry ID."
  (setq empv--video-one-shot-force-vid-auto-once t
        empv--video-one-shot-source-pos id
        empv--video-one-shot-source-path
        (or source-path
            (and (numberp id) (gethash id empv-playlist--id-to-file)))))
(defun empv-playlist--switch-to-index-as-video (id &optional time-pos)
  "Play playlist entry ID in video mode, optionally seek to TIME-POS."
  (empv-playlist--prepare-one-shot-video id)
  (empv--with-video-enabled
   (empv--cmd
    'set_property `(playlist-pos ,id)
    (empv--cmd 'set_property '(vid auto))
    (when (numberp time-pos)
      (empv--cmd 'seek `(,time-pos "absolute")))
    (empv-playlist--refresh-soon-if-visible))))
(defun empv-playlist-play-at-point ()
  "Play the item at point in the playlist buffer."
  (interactive)
  (when-let ((id (empv-playlist--row-id-at-point)))
    (empv--cmd 'set_property `(playlist-pos ,id))
    (empv-playlist--refresh-soon-if-visible)))
;;;###autoload
(defun empv-playlist-current-play-as-video ()
  "Replay current track as video from current position."
  (interactive)
  (empv--let-properties '(playlist-pos time-pos path)
    (let ((id (empv-playlist--parse-number .playlist-pos))
          (position (and (numberp .time-pos) .time-pos))
          (source-path (and (stringp .path) .path)))
      (unless (and (numberp id) (>= id 0))
        (user-error "No current track is playing"))
      (empv-playlist--prepare-one-shot-video id source-path)
      (empv--with-video-enabled
       ;; Use explicit restart to force unloading/reloading current entry,
       ;; otherwise setting the same playlist-pos can be a no-op.
       (empv--cmd 'playlist-play-index "current"
         (empv--cmd 'set_property '(vid auto))
         (when (numberp position)
           (empv--cmd 'seek `(,position "absolute")))
         (empv-playlist--refresh-soon-if-visible))))))
;;;###autoload
(defun empv-playlist-play-at-point-as-video ()
  "Play the item at point in video mode."
  (interactive)
  (empv-playlist--switch-to-index-as-video
   (empv-playlist--row-id-at-point t)))
(defun empv-playlist--jump-to-entry (target-buffer entry-id &optional silent retries)
  "Jump to ENTRY-ID in TARGET-BUFFER and center it.
When SILENT is non-nil, suppress user messages.
When RETRIES is positive, retry after a short delay if entry is not visible yet."
  (if (not (buffer-live-p target-buffer))
      nil
    (with-current-buffer target-buffer
      (if (not (eq major-mode 'empv-playlist-mode))
          nil
        (cond
         ((and (not empv-playlist--render-stale)
               (empv-playlist--goto-row-id entry-id))
          (empv-playlist--recenter-row-at-point)
          (empv-playlist--clear-pending-jump)
          t)
         ((and (not empv-playlist--render-stale)
               (empv-playlist--render-progress-complete-p))
          (unless silent
            (message "empv: Current entry is not visible in this view"))
          (empv-playlist--clear-pending-jump)
          nil)
         (t
          ;; The row may exist in `empv-playlist--entries-cache' but not yet
          ;; be printed into the buffer because playlist rendering is chunked.
          (empv-playlist--queue-jump-to-entry entry-id silent)
          (when (and (integerp retries) (> retries 0)
                     (not empv-playlist--render-progress-timer))
            (run-with-timer
             0.05 nil
             #'empv-playlist--jump-to-entry
             target-buffer entry-id silent (1- retries)))
          nil))))))
(defun empv-playlist-jump-to-current (&optional silent retries)
  "Jump to currently playing playlist entry and center it.
When SILENT is non-nil, suppress user messages.
When RETRIES is positive, retry if entry is not visible yet."
  (interactive)
  (let ((target-buffer (current-buffer)))
    (empv--let-properties '(playlist-pos)
      (let ((current-pos (empv-playlist--parse-number .playlist-pos)))
        (with-current-buffer target-buffer
          (if (not (and (numberp current-pos) (>= current-pos 0)))
              (unless silent
                (message "empv: No current playlist entry"))
            (empv-playlist--jump-to-entry
             target-buffer current-pos silent (or retries 0))))))))
(defun empv-playlist-delete-at-point ()
  "Remove the item at point from the playlist."
  (interactive)
  (when-let ((id (empv-playlist--row-id-at-point)))
    (empv--cmd 'playlist-remove id
      (empv-playlist--refresh-soon-if-visible))))
(defun empv-playlist-filter (&optional query)
  "Filter visible playlist rows by QUERY."
  (interactive)
  (let* ((input (or query
                    (read-string "Filter playlist (empty clears): "
                                 (or empv-playlist--filter-text ""))))
         (text (and (stringp input) (string-trim input))))
    (setq empv-playlist--filter-text (unless (string-empty-p (or text "")) text))
    (empv-playlist--reset-ui-caches)
    (empv-playlist--render-entries)
    (empv-playlist--update-header-line)
    (message "empv: Filter %s (%d/%d)"
             (if empv-playlist--filter-text
                 (format "\"%s\"" empv-playlist--filter-text)
               "cleared")
             (empv-playlist--visible-entry-count)
             (length empv-playlist--entries-cache))))
(defun empv-playlist-clear-filter ()
  "Clear current playlist filter."
  (interactive)
  (setq empv-playlist--filter-text nil)
  (empv-playlist--reset-ui-caches)
  (empv-playlist--render-entries)
  (empv-playlist--update-header-line)
  (message "empv: Filter cleared"))
(defun empv-playlist-mark-at-point ()
  "Mark playlist row at point."
  (interactive)
  (empv-playlist--set-marked-at-point t))
(defun empv-playlist-unmark-at-point ()
  "Unmark playlist row at point."
  (interactive)
  (empv-playlist--set-marked-at-point nil))
(defun empv-playlist-unmark-all ()
  "Clear all marks in playlist buffer."
  (interactive)
  (let ((ids (copy-sequence empv-playlist--marked-ids)))
    (setq empv-playlist--marked-ids nil)
    (dolist (id ids)
      (empv-playlist--set-row-marked id nil))
    (empv-playlist--soft-refresh)))
(defun empv-playlist-delete-marked ()
  "Delete all marked items from mpv playlist."
  (interactive)
  (unless empv-playlist--marked-ids
    (user-error "No marked playlist entries"))
  (let* ((ids (sort (copy-sequence empv-playlist--marked-ids) #'>))
         (count (length ids)))
    (empv-playlist--delete-marked-ids ids count)))
(defun empv-playlist-sort-interactive (&optional ask-sync)
  "Interactively sort playlist view by a selected column.
With prefix argument ASK-SYNC, ask whether to sync sorting to mpv."
  (interactive "P")
  (unless empv-playlist--entries-cache
    (user-error "Current playlist is empty"))
  (let* ((columns (or empv-playlist--active-columns
                      (empv-playlist--active-columns-computed)))
         (count (length empv-playlist--entries-cache))
         (choices (mapcar
                   (lambda (column)
                     (pcase-let ((`(,_ ,name ,_) (assq column empv-playlist--column-specs)))
                       (cons (format "%s (%s)" name column) column)))
                   columns))
         (column (cdr (assoc (completing-read "Sort column: " choices nil t) choices)))
         (direction (intern
                     (completing-read "Sort direction: " '("asc" "desc") nil t nil nil "asc")))
         (sync? (empv-playlist--should-sync-sort-to-mpv (and ask-sync t))))
    (unless column
      (user-error "No sort column selected"))
    (when (and (empv-playlist--large-sort-p count)
               (not (y-or-n-p
                     (format "Sort %d playlist items locally? " count))))
      (user-error "Sort canceled"))
    (setq empv-playlist--sort-column column)
    (setq empv-playlist--sort-direction direction)
    (setq empv-playlist--sort-large-skip-reported nil)
    (setq empv-playlist--entries-cache
          (empv-playlist--sort-entries empv-playlist--entries-cache column direction))
    (empv-playlist--invalidate-visible-cache)
    (empv-playlist--reset-ui-caches)
    (if sync?
        (progn
          (empv-playlist--sync-order-to-mpv (mapcar #'car empv-playlist--entries-cache))
          (setq empv-playlist--sort-column nil)
          (setq empv-playlist--sort-direction 'asc)
          (empv-playlist-refresh))
      (empv-playlist--render-entries)
      (empv-playlist--update-header-line))))
(defun empv-playlist-sort-clear ()
  "Clear current playlist view sorting state and refresh."
  (interactive)
  (setq empv-playlist--sort-column nil)
  (setq empv-playlist--sort-direction 'asc)
  (setq empv-playlist--sort-large-skip-reported nil)
  (if empv-playlist--entries-cache
      (progn
        (setq empv-playlist--entries-cache
              (sort (copy-sequence empv-playlist--entries-cache)
                    (lambda (left right) (< (car left) (car right)))))
        (empv-playlist--invalidate-visible-cache)
        (empv-playlist--reset-ui-caches)
        (empv-playlist--render-entries)
        (empv-playlist--update-header-line))
    (empv-playlist-refresh)))
(defun empv-playlist-move-up ()
  "Move current playlist entry one step up."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (from-index (cl-position id empv-playlist--entries-cache :key #'car :test #'eql)))
    (unless (numberp from-index)
      (user-error "Current entry not found"))
    (if (<= from-index 0)
        (user-error "Already at first item")
      (empv-playlist--manual-move-to-index (1- from-index)))))
(defun empv-playlist-move-down ()
  "Move current playlist entry one step down."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (from-index (cl-position id empv-playlist--entries-cache :key #'car :test #'eql))
         (last-index (1- (length empv-playlist--entries-cache))))
    (unless (numberp from-index)
      (user-error "Current entry not found"))
    (if (>= from-index last-index)
        (user-error "Already at last item")
      (empv-playlist--manual-move-to-index (1+ from-index)))))
(defun empv-playlist-move-to-index ()
  "Move current playlist entry to a target index (1-based)."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (from-index (cl-position id empv-playlist--entries-cache :key #'car :test #'eql))
         (len (length empv-playlist--entries-cache)))
    (unless (numberp from-index)
      (user-error "Current entry not found"))
    (when (<= len 0)
      (user-error "Current playlist is empty"))
    (let* ((target-1-based (read-number (format "Target position (1-%d): " len)
                                        (1+ from-index)))
           (target-index (1- (max 1 (min len target-1-based)))))
      (empv-playlist--manual-move-to-index target-index))))
(defun empv-playlist--refresh-init-state (columns)
  "Initialize playlist refresh state for COLUMNS.
Return marked id lookup table."
  (let ((marked-id-set (make-hash-table :test 'eql)))
    (dolist (marked-id empv-playlist--marked-ids)
      (puthash marked-id t marked-id-set))
    (setq empv-playlist--active-columns columns)
    (setq empv-playlist--column-index-map (make-hash-table :test 'eq))
    (cl-loop for column in columns
             for index from 0
             do (puthash column index empv-playlist--column-index-map))
    (clrhash empv-playlist--file-to-vec)
    (clrhash empv-playlist--file-to-info)
    (clrhash empv-playlist--id-to-file)
    (clrhash empv-playlist--probe-file-to-files)
    marked-id-set))
(defun empv-playlist--entry-build-data (item idx playlist-pos marked-id-set)
  "Return persistent row info and transient build metadata
for playlist ITEM at IDX."
  (let* ((file (alist-get 'filename item))
         (path-metadata (empv--extract-empv-metadata-from-path file))
         (clean-file (plist-get path-metadata :uri))
         (base-name (file-name-nondirectory (or clean-file file)))
         (probe-file (empv-playlist--probe-file file clean-file t))
         (cached-info (and probe-file
                           (empv-playlist--get-memory-cached-info probe-file)))
         (cached-title (alist-get 'title cached-info))
         (cached-artist (alist-get 'artist cached-info))
         (cached-album (alist-get 'album cached-info))
         (cached-track (alist-get 'track cached-info))
         (cached-duration (alist-get 'duration cached-info))
         (parsed-from-name
          (and (or (not cached-title)
                   (not cached-artist))
               (empv-playlist--parse-info-from-filename base-name)))
         (parsed-title (alist-get 'title parsed-from-name))
         (parsed-artist (alist-get 'artist parsed-from-name))
         (item-duration (empv-playlist--parse-number (alist-get 'duration item)))
         (duration (or cached-duration item-duration))
         (track cached-track)
         (item-current (alist-get 'current item))
         (current (or (and (numberp playlist-pos)
                           (>= playlist-pos 0)
                           (= idx playlist-pos))
                      item-current))
         (fallback-title (empv-playlist--extract-magic-title file))
         (title (or cached-title parsed-title fallback-title))
         (artist (or cached-artist parsed-artist))
         (info `((id . ,idx)
                 (current . ,current)
                 (marked . ,(gethash idx marked-id-set))
                 (title . ,title)
                 (artist . ,artist)
                 (album . ,cached-album)
                 (filename . ,base-name)
                 (duration . ,duration)
                 (track . ,track)
                 (search-text . ,(empv-playlist--make-search-text
                                  title artist cached-album base-name track)))))
    (list :info info
          :file file
          :probe-file probe-file
          :cached-info cached-info)))
(defun empv-playlist--refresh-build-entry (item idx playlist-pos marked-id-set columns probe-file-file-seen)
  "Build one playlist entry from ITEM at IDX and update lookup caches."
  (let* ((build (empv-playlist--entry-build-data item idx playlist-pos marked-id-set))
         (info (plist-get build :info))
         (file (plist-get build :file))
         (current (alist-get 'current info))
         (probe-file (plist-get build :probe-file))
         (face (if current empv-playlist-current-line-face nil))
         (vec (make-vector (length columns) nil)))
    (cl-loop for column in columns
             for col-idx from 0
             do (let ((text (empv-playlist--format-column-value column info)))
                  (aset vec col-idx (empv-playlist--cell text face file))))
    (puthash file vec empv-playlist--file-to-vec)
    (puthash file info empv-playlist--file-to-info)
    (puthash idx file empv-playlist--id-to-file)
    (when probe-file
      (let ((probe-file-key (cons probe-file file)))
        (unless (gethash probe-file-key probe-file-file-seen)
          (puthash probe-file-key t probe-file-file-seen)
          (puthash probe-file
                   (cons file (gethash probe-file empv-playlist--probe-file-to-files))
                   empv-playlist--probe-file-to-files))))
    (list :entry (list idx vec)
          :file file
          :probe-file probe-file
          :cached-info (plist-get build :cached-info))))
(defun empv-playlist--refresh-build-exhausted-p (start-time processed)
  "Return non-nil when playlist entry building should yield."
  (or (and (integerp empv-playlist-refresh-build-chunk-size)
           (>= processed (max 1 empv-playlist-refresh-build-chunk-size)))
      (and (> processed 0)
           (numberp empv-playlist-refresh-build-chunk-duration)
           (> (- (float-time) start-time)
              (max 0 empv-playlist-refresh-build-chunk-duration)))))
(defun empv-playlist--refresh-build-entries
    (playlist playlist-pos columns marked-id-set metadata-fetch-enabled runtime runtime-apply-keys
              path metadata duration start-time)
  "Build playlist entries from PLAYLIST in idle chunks, then finalize refresh."
  (let ((generation empv-playlist--refresh-build-generation)
        (items playlist)
        (new-entries nil)
        (q nil)
        (queued-probe-files (make-hash-table :test 'equal))
        (probe-file-file-seen (make-hash-table :test 'equal))
        (idx 0))
    (cl-labels
        ((schedule-next
          ()
          (setq empv-playlist--refresh-build-timer
                (run-with-idle-timer
                 (max 0 (if (numberp empv-playlist-refresh-build-chunk-delay)
                            empv-playlist-refresh-build-chunk-delay
                          0))
                 nil #'process-next)))
         (process-next
          ()
          (setq empv-playlist--refresh-build-timer nil)
          (when (= generation empv-playlist--refresh-build-generation)
            (let ((chunk-start (float-time))
                  (processed 0))
              (while (and items
                          (not (empv-playlist--refresh-build-exhausted-p
                                chunk-start processed)))
                (let* ((item (pop items))
                       (built (empv-playlist--refresh-build-entry
                               item idx playlist-pos marked-id-set columns
                               probe-file-file-seen))
                       (file (plist-get built :file))
                       (probe-file (plist-get built :probe-file))
                       (cached-info (plist-get built :cached-info)))
                  (push (plist-get built :entry) new-entries)
                  (when (and metadata-fetch-enabled probe-file (not cached-info)
                             (not (gethash probe-file queued-probe-files)))
                    (puthash probe-file t queued-probe-files)
                    (push (cons file probe-file) q))
                  (setq idx (1+ idx))
                  (setq processed (1+ processed))))
              (if items
                  (schedule-next)
                (empv-playlist--refresh-finalize
                 new-entries q runtime runtime-apply-keys
                 path metadata duration start-time columns))))))
      (process-next))))
(defun empv-playlist--refresh-finalize (new-entries queue runtime runtime-apply-keys path metadata duration start-time columns)
  "Finalize playlist refresh with NEW-ENTRIES and probe QUEUE."
  (setq empv-playlist--marked-ids
        (seq-filter (lambda (id) (gethash id empv-playlist--id-to-file))
                    empv-playlist--marked-ids))
  (setq empv-playlist--entries-cache (nreverse new-entries)
        empv-playlist--fetch-queue (nreverse queue)
        empv-playlist--duration-summary-dirty t)
  (empv-playlist--invalidate-visible-cache)
  (empv-playlist--fetch-progress-reset (length empv-playlist--fetch-queue))
  (empv-playlist--apply-sort-if-needed)
  (empv-playlist--reset-ui-caches)
  (empv-playlist--render-entries)
  (empv-playlist--sync-current-metadata path metadata duration)
  (empv-playlist--apply-runtime-state runtime runtime-apply-keys)
  (empv-playlist--fetch-next-worker)
  (setq empv-playlist--initializing nil
        empv-playlist--initialized t)
  (empv-playlist--profile-log 'full-refresh start-time
                              :entries (length empv-playlist--entries-cache)
                              :queued (length empv-playlist--fetch-queue)
                              :columns columns))
(defun empv-playlist-refresh (&optional fetch-metadata)
  "Rebuild playlist view entries.
When FETCH-METADATA is non-nil, schedule metadata fetch even during the
initial playlist buffer creation.  Without it, the initial render avoids
starting background metadata fetch; later refreshes still fetch missing
metadata."
  (interactive "P")
  (let* ((buf (get-buffer empv-playlist-buffer-name))
         (first-init? (not empv-playlist--initialized))
         (start-time (float-time))
         (runtime-query-properties (empv-playlist--runtime-query-properties-for-playlist-view))
         (runtime-apply-keys (delete-dups
                              (append '(playlist-pos)
                                      runtime-query-properties)))
         (props (delete-dups
                 (append '(playlist path metadata playlist-pos)
                         runtime-query-properties)))
         (metadata-fetch-enabled (and (empv-playlist--ffprobe-available-p)
                                      (or fetch-metadata (not first-init?)))))
    (empv-playlist--cancel-refresh-build)
    (when empv-playlist--render-progress-timer
      (cancel-timer empv-playlist--render-progress-timer)
      (setq empv-playlist--render-progress-timer nil))
    (setq empv-playlist--render-stale t
          empv-playlist--render-progress-count nil)
    (when first-init?
      (setq empv-playlist--initializing t))
    (when buf
      (with-current-buffer buf
        ;; Mode Guard: Ensure we are still in the correct mode.
        (unless (eq major-mode 'empv-playlist-mode)
          (empv-playlist-mode))
        ;; Cleanup transient: If a menu was left open, it might block keys.
        (when (and (featurep 'transient)
                   (fboundp 'transient--prefix))
          (when (transient-prefix-p (transient--prefix))
            (transient-quit-all)))
        ;; Loading feedback
        (when (= (buffer-size) 0)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "Loading playlist entries from mpv...")
            (setq header-line-format "Loading...")))))
    (empv-playlist--ensure-observers)
    (setq empv-playlist--runtime-pending-updates nil)
    (empv--let-properties props
      (let* ((columns (empv-playlist--active-columns-computed))
             (marked-id-set (empv-playlist--refresh-init-state columns))
             (runtime (empv-playlist--runtime-from-values
                       .playlist-pos .pause .paused-for-cache .time-pos .duration .percent-pos
                       .shuffle .loop-playlist .loop-file .volume .volume-max .mute)))
        (empv-playlist--refresh-build-entries
         .playlist .playlist-pos columns marked-id-set metadata-fetch-enabled
         runtime runtime-apply-keys
         .path .metadata .duration
         start-time)))))
;;;###autoload
(defun empv-playlist-view ()
  "Open the playlist view instantly."
  (interactive)
  (let ((buf (get-buffer empv-playlist-buffer-name)))
    (unless buf
      (setq buf (get-buffer-create empv-playlist-buffer-name)))
    (empv-playlist--install-window-hooks)
    (empv-playlist--ensure-observers)
    (switch-to-buffer buf)
    (with-current-buffer buf
      (unless (eq major-mode 'empv-playlist-mode)
        (empv-playlist-mode))
      (empv-playlist-refresh)
      (empv-playlist-jump-to-current t 20))))
;;;; Aliases
(defalias 'empv-file-loop-on #'empv-current-loop-on)
(defalias 'empv-file-loop-off #'empv-current-loop-off)
(defalias 'empv-toggle-file-loop #'empv-toggle-current-loop)
(defalias 'empv-enqueue-last #'empv-enqueue)
(provide 'empv)
;;; empv.el ends here
