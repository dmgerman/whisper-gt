;;; whisper-gt.el --- Speech input through local whisper servers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@turingmachine.org>
;; Maintainer: Daniel M. German <dmg@turingmachine.org>
;; Assisted-by: Claude:claude-opus-5-5
;; Keywords: convenience, multimedia
;; URL: https://github.com/dmgerman/whisper-gt
;; Version: 0.1
;; Package-Requires: ((emacs "30.1") (websocket "1.15"))

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Emacs talks directly to two local servers, without Hammerspoon:
;;
;; - The recording server, `whisper_stream.py' from the hs_whisper-gt
;;   Spoon, at `whisper-gt-recorder-url'.  It records from the
;;   microphone and writes the recording as audio files ("chunks"),
;;   cutting at pauses.  Emacs sends it JSON commands over a WebSocket,
;;   {"command": "start_recording", ...}, and receives JSON events,
;;   {"type": "chunk_ready", ...}.  Each event is passed to the
;;   functions in `whisper-gt-event-functions'.
;;
;; - The transcription server, whisper.cpp's `whisper-server', at
;;   `whisper-gt-transcriber-url'.  `whisper-gt-transcribe-file' sends
;;   it one audio file with curl and gives the text to a callback.
;;
;; Both servers are expected to be running already.  This file never
;; starts or stops them; when one does not answer, the command signals a
;; `user-error' that names its address.
;;
;; This file is the low-level client only.  What happens to the text
;; (insertion, commands) is built on top of it.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'websocket)

(defgroup whisper-gt nil
  "Speech input through the local recording and whisper.cpp servers."
  :group 'convenience)

(defcustom whisper-gt-recorder-url "ws://127.0.0.1:12341"
  "WebSocket address of the recording server, whisper_stream.py."
  :type 'string
  :group 'whisper-gt)

(defcustom whisper-gt-transcriber-url "http://127.0.0.1:8080/inference"
  "Address of the whisper.cpp server's transcription endpoint."
  :type 'string
  :group 'whisper-gt)

(defcustom whisper-gt-connect-timeout 5
  "Seconds to wait for the recording server to accept the connection."
  :type 'number
  :group 'whisper-gt)

(defcustom whisper-gt-curl-program "curl"
  "The curl program used to send audio to the transcription server."
  :type 'string
  :group 'whisper-gt)

(defcustom whisper-gt-event-functions (list #'whisper-gt-event-log)
  "Functions called with each event from the recording server.
Each function receives one argument, the event as a plist with
keyword keys, for example (:type \"chunk_ready\" :chunk_num 1
:audio_file \"/path\" :is_final nil :peak 0.4 :speech t).  The event
types are server_ready, status, recording_started, chunk_ready,
complete_file, recording_stopped, silence_warning and error, and
connection_closed, which whisper-gt sends itself when the connection to
the server closes: the server ends a recording when its client goes."
  :type 'hook
  :group 'whisper-gt)

(defconst whisper-gt-log-buffer " *whisper-gt log*"
  "Name of the buffer `whisper-gt-event-log' appends to.")

(defvar whisper-gt--socket nil
  "The WebSocket connection to the recording server, or nil.")

;;;; Recording server

(defun whisper-gt--command-json (command &optional settings)
  "Return the JSON text for COMMAND with SETTINGS.
COMMAND is a string such as \"start_recording\".  SETTINGS is an alist
of (KEY . VALUE) with symbol keys, as ((min_chunk_duration . 1.0));
pairs whose VALUE is nil are left out, so the server uses its default."
  (json-encode
   (cons (cons 'command command)
         (seq-remove (lambda (pair) (null (cdr pair))) settings))))

(defun whisper-gt--event-parse (text)
  "Return the event in TEXT, a JSON object, as a plist with keyword keys.
JSON false and null become nil."
  (json-parse-string text :object-type 'plist
                     :null-object nil :false-object nil))

(defun whisper-gt--event-receive (text)
  "Pass the event in TEXT to each function in `whisper-gt-event-functions'.
TEXT that is not a JSON object is reported and otherwise ignored."
  (condition-case err
      (run-hook-with-args 'whisper-gt-event-functions
                          (whisper-gt--event-parse text))
    (json-error
     (message "Whisper: the recording server sent text that is not JSON: %s"
              (error-message-string err)))))

(defun whisper-gt-event-log (event)
  "Append EVENT, with the time, to the buffer `whisper-gt-log-buffer'."
  (with-current-buffer (get-buffer-create whisper-gt-log-buffer)
    (goto-char (point-max))
    (insert (format-time-string "%H:%M:%S ") (prin1-to-string event) "\n")))

(defun whisper-gt-connected-p ()
  "Return non-nil when Emacs is connected to the recording server."
  (and whisper-gt--socket (websocket-openp whisper-gt--socket)))

(defun whisper-gt--open (url)
  "Open a WebSocket to URL and wait until the server accepts it.
Return the connection.  Signal a `user-error' naming URL when the
server does not answer within `whisper-gt-connect-timeout' seconds."
  (let ((socket (condition-case err
                    (websocket-open
                     url
                     :on-message (lambda (_socket frame)
                                   (whisper-gt--event-receive
                                    (websocket-frame-text frame)))
                     :on-close (lambda (socket)
                                 (when (eq socket whisper-gt--socket)
                                   (setq whisper-gt--socket nil)
                                   (run-hook-with-args 'whisper-gt-event-functions
                                                       '(:type "connection_closed")))))
                  (error
                   (user-error "Whisper: the recording server at %s does not answer: %s"
                               url (error-message-string err))))))
    (with-timeout (whisper-gt-connect-timeout
                   (websocket-close socket)
                   (user-error "Whisper: the recording server at %s did not accept the connection within %s s"
                               url whisper-gt-connect-timeout))
      (while (eq (websocket-ready-state socket) 'connecting)
        (accept-process-output (websocket-conn socket) 0.05)))
    (unless (websocket-openp socket)
      (user-error "Whisper: the recording server at %s closed the connection" url))
    socket))

(defun whisper-gt-connect ()
  "Connect to the recording server, unless already connected.
Return the connection.  The server answers a new connection with a
server_ready event."
  (interactive)
  (if (whisper-gt-connected-p)
      whisper-gt--socket
    (setq whisper-gt--socket (whisper-gt--open whisper-gt-recorder-url))))

(defun whisper-gt-disconnect ()
  "Close the connection to the recording server, if there is one.
The server ends a recording in progress when its client goes away."
  (interactive)
  (when (whisper-gt-connected-p)
    (websocket-close whisper-gt--socket))
  (setq whisper-gt--socket nil))

(defun whisper-gt-send (command &optional settings)
  "Send COMMAND with SETTINGS to the recording server, connecting first.
See `whisper-gt--command-json' for COMMAND and SETTINGS."
  (websocket-send-text (whisper-gt-connect)
                       (whisper-gt--command-json command settings)))

(defun whisper-gt-recording-start (&optional settings)
  "Ask the recording server to start recording, with SETTINGS.
SETTINGS is an alist that may contain filename_prefix, output_dir,
audio_input, silence_threshold, min_chunk_duration,
max_chunk_duration and perfect_silence_duration; any left out take
the server's defaults, not the previous recording's."
  (whisper-gt-send "start_recording" settings))

(defun whisper-gt-recording-stop ()
  "Ask the recording server to stop recording.
The rest of the audio arrives as chunk_ready events, followed by
complete_file and recording_stopped."
  (whisper-gt-send "stop_recording"))

(defun whisper-gt-status-request ()
  "Ask the recording server for its status, which arrives as a status event."
  (whisper-gt-send "status"))

;;;; Transcription server

(defun whisper-gt--curl-arguments (file language translate &optional format fields)
  "Return the curl arguments that send FILE to the transcription server.
LANGUAGE is a language code such as \"ja\", \"auto\", or nil for the
server's default; TRANSLATE non-nil asks for English.  FORMAT is the
response_format, \"text\" by default.  FIELDS is an alist of further
form fields, (NAME . VALUE) with strings."
  (append (list "--silent" "--show-error" "--fail-with-body"
                "--form" (concat "file=@" file)
                "--form" (concat "response_format=" (or format "text"))
                "--form" (concat "translate=" (if translate "true" "false")))
          (and language (list "--form" (concat "language=" language)))
          (mapcan (lambda (field) (list "--form" (concat (car field) "=" (cdr field))))
                  fields)
          (list whisper-gt-transcriber-url)))

(defun whisper-gt--transcription-result (status output)
  "Return (TEXT . nil) or (nil . ERROR) for curl's exit STATUS and OUTPUT."
  (cond
   ((eq status 7)
    (cons nil (format "the transcription server at %s does not answer"
                      whisper-gt-transcriber-url)))
   ((not (eq status 0))
    (cons nil (format "curl exited with %s: %s" status (string-trim output))))
   ((string-match-p "\\`[ \t\n]*{[ \t\n]*\"error\"" output)
    (cons nil (format "the transcription server reported: %s" (string-trim output))))
   (t (cons (string-trim output) nil))))

(defun whisper-gt-transcribe-file (file callback &optional language translate fields)
  "Send the audio FILE to the transcription server; return the process.
When it has answered, call CALLBACK with two arguments: the text and
nil, or nil and a message saying what went wrong.  LANGUAGE, TRANSLATE
and FIELDS are as in `whisper-gt--curl-arguments'.  The request does
not ask for the VAD.  Emacs does not wait for the answer."
  (unless (file-readable-p file)
    (user-error "Whisper: cannot read the audio file %s" file))
  (let ((buffer (generate-new-buffer " *whisper-gt transcribe*")))
    (make-process
     :name "whisper-gt-transcribe"
     :buffer buffer
     :command (cons whisper-gt-curl-program
                    (whisper-gt--curl-arguments file language translate nil fields))
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((result (whisper-gt--transcription-result
                        (process-exit-status process)
                        (with-current-buffer buffer (buffer-string)))))
           (kill-buffer buffer)
           (funcall callback (car result) (cdr result))))))))

(defcustom whisper-gt-server-vad t
  "Non-nil when the transcription server has a VAD model.
Then each request asks for it (vad=true): the server removes the
silence before transcribing, and the segment times leave it out.  A
server without a VAD model answers such a request with an error, so
set this to nil for one."
  :type 'boolean
  :group 'whisper-gt)

(defun whisper-gt--segments-parse (json)
  "Return the segments of JSON, a verbose_json answer, as plists.
Each is (:start SECONDS :end SECONDS :text TEXT), the text trimmed;
segments without text are left out."
  (let ((answer (json-parse-string json :object-type 'plist :array-type 'list
                                   :null-object nil :false-object nil)))
    (seq-remove
     (lambda (segment) (string-empty-p (plist-get segment :text)))
     (mapcar (lambda (segment)
               (list :start (plist-get segment :start)
                     :end (plist-get segment :end)
                     :text (string-trim (or (plist-get segment :text) ""))))
             (plist-get answer :segments)))))

(defun whisper-gt--segments-result (status output)
  "Return (SEGMENTS . nil) or (nil . ERROR) for curl's exit STATUS and OUTPUT."
  (let ((result (whisper-gt--transcription-result status output)))
    (cond
     ((cdr result) result)
     ((string-empty-p (car result)) (cons nil nil))
     (t (condition-case err
            (cons (whisper-gt--segments-parse (car result)) nil)
          (json-error
           (cons nil (format "the transcription server's answer is not JSON: %s"
                             (error-message-string err)))))))))

(defun whisper-gt-transcribe-segments (file callback &optional language translate)
  "Send the audio FILE to the transcription server for its segments.
Return the process.  When the server has answered, call CALLBACK with
two arguments: the segments, as `whisper-gt--segments-parse' returns
them (nil when nothing was said), and nil; or nil and a message saying
what went wrong.  LANGUAGE and TRANSLATE are as in
`whisper-gt--curl-arguments'.  The request asks for the VAD when
`whisper-gt-server-vad' is non-nil.  Emacs does not wait."
  (unless (file-readable-p file)
    (user-error "Whisper: cannot read the audio file %s" file))
  (let ((buffer (generate-new-buffer " *whisper-gt transcribe*")))
    (make-process
     :name "whisper-gt-transcribe"
     :buffer buffer
     :command (cons whisper-gt-curl-program
                    (whisper-gt--curl-arguments
                     file language translate "verbose_json"
                     (and whisper-gt-server-vad '(("vad" . "true")))))
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((result (whisper-gt--segments-result
                        (process-exit-status process)
                        (with-current-buffer buffer (buffer-string)))))
           (kill-buffer buffer)
           (funcall callback (car result) (cdr result))))))))

;;;; Layout of the text

(defconst whisper-gt--sentence-end-cjk "。？！"
  "Characters that end a sentence wherever they appear.")

(defconst whisper-gt--sentence-end ".?!"
  "Characters that end a sentence before a space or the end of the text.
Not before a word in lowercase, so that \"3.5\" and \"e.g. this\" do not.")

(defconst whisper-gt--sentence-closers "\"'”’)]」』"
  "Closing quotes and brackets that stay with the sentence they end.")

(defun whisper-gt--sentence-end-at (text i)
  "Return where the sentence ending at position I of TEXT ends, or nil.
The end includes following sentence-ending characters and closers."
  (let ((c (aref text i)))
    (when (or (seq-contains-p whisper-gt--sentence-end-cjk c)
              (seq-contains-p whisper-gt--sentence-end c))
      (let ((end (named-let skip ((j (1+ i)))
                   (if (and (< j (length text))
                            (or (seq-contains-p whisper-gt--sentence-end (aref text j))
                                (seq-contains-p whisper-gt--sentence-end-cjk (aref text j))
                                (seq-contains-p whisper-gt--sentence-closers (aref text j))))
                       (skip (1+ j))
                     j))))
        (if (and (not (seq-contains-p whisper-gt--sentence-end-cjk c))
                 (< end (length text))
                 (or (not (string-match-p "[[:space:]]" (string (aref text end))))
                     ;; Without this binding [[:lower:]] matches capitals too.
                     (let ((case-fold-search nil))
                       (string-match-p "\\`[[:space:]]*[[:lower:]]"
                                       (substring text end)))))
            nil
          end)))))

(defun whisper-gt--sentences (text)
  "Return the sentences of TEXT, trimmed, in order."
  (seq-remove
   #'string-empty-p
   (named-let split ((start 0) (i 0) (sentences '()))
     (cond
      ((>= i (length text))
       (reverse (cons (string-trim (substring text start)) sentences)))
      ((whisper-gt--sentence-end-at text i)
       (let ((end (whisper-gt--sentence-end-at text i)))
         (split end end (cons (string-trim (substring text start end)) sentences))))
      (t (split start (1+ i) sentences))))))

(defun whisper-gt--text-join (left right)
  "Join LEFT and RIGHT with a space, except next to Chinese or Japanese."
  (cond
   ((string-empty-p left) right)
   ((string-empty-p right) left)
   ((or (string-match-p "[\u3000-\u9fff\uff00-\uffef]\\'" left)
        (string-match-p "\\`[\u3000-\u9fff\uff00-\uffef]" right))
    (concat left right))
   (t (concat left " " right))))

(defun whisper-gt-paragraphs-format (segments pause)
  "Write SEGMENTS as sentences, one to a line, in paragraphs.
SEGMENTS are plists (:start :end :text), in order.  A pause of at least
PAUSE seconds between the end of one segment and the start of the next
ends a paragraph; paragraphs are separated by an empty line.  The text
of a paragraph is joined and split again at the end of each sentence,
because segments do not follow sentences."
  (let* ((paragraphs
          (reverse
           (car (seq-reduce
                 (lambda (acc segment)
                   (let ((paragraphs (car acc)) (previous (cdr acc)))
                     (cons (if (and previous
                                    (>= (- (plist-get segment :start)
                                           (plist-get previous :end))
                                        pause))
                               (cons (plist-get segment :text) paragraphs)
                             (cons (whisper-gt--text-join (car paragraphs)
                                                          (plist-get segment :text))
                                   (cdr paragraphs)))
                           segment)))
                 segments
                 (cons (list "") nil))))))
    (string-join
     (seq-remove #'string-empty-p
                 (mapcar (lambda (p) (string-join (whisper-gt--sentences p) "\n"))
                         paragraphs))
     "\n\n")))

(defun whisper-gt--time-format (seconds)
  "Return SECONDS as \"mm:ss\", or \"h:mm:ss\" from an hour on."
  (let* ((total (max 0 (floor seconds)))
         (hours (/ total 3600)))
    (if (> hours 0)
        (format "%d:%02d:%02d" hours (/ (% total 3600) 60) (% total 60))
      (format "%02d:%02d" (/ total 60) (% total 60)))))

(defun whisper-gt-timestamped-format (segments offset)
  "Write SEGMENTS of a chunk recorded OFFSET seconds after the start.
Return a heading \"[C START END]\", from the start of the first segment
to the end of the last, followed by one line \"[START END] TEXT\" per
segment; times are from the start of the recording.  Return \"\" when
there are no segments."
  (if (null segments)
      ""
    (let ((span (lambda (segment key)
                  (whisper-gt--time-format (+ offset (plist-get segment key))))))
      (string-join
       (cons (format "[C %s %s]" (funcall span (car segments) :start)
                     (funcall span (car (last segments)) :end))
             (mapcar (lambda (segment)
                       (format "[%s %s] %s" (funcall span segment :start)
                               (funcall span segment :end) (plist-get segment :text)))
                     segments))
       "\n"))))

;;;; Dictation

(defcustom whisper-gt-chunk-separator "\n\n"
  "Text inserted between the texts of two consecutive chunks.
The default, an empty line, makes each chunk a paragraph of its own."
  :type 'string
  :group 'whisper-gt)

(defcustom whisper-gt-cleanup-function #'whisper-gt-clean-text
  "Function applied to the text of each chunk before it is inserted.
It receives the text and returns the text to insert."
  :type 'function
  :group 'whisper-gt)

(defun whisper-gt-clean-text (text)
  "Return TEXT without spaces or tabs at the start of its lines.
The line breaks, empty lines included, are kept, and the text is
trimmed at both ends."
  (string-trim
   (replace-regexp-in-string "\n[ \t]+" "\n" text)))

(defcustom whisper-gt-paragraph-pause 2.0
  "Seconds of pause between two segments that start a new paragraph."
  :type 'number
  :group 'whisper-gt)

(defcustom whisper-gt-drop-silence t
  "Non-nil to ask the recording server to drop long pauses.
Then each stretch of speech is a chunk of its own, sent with its offset
from the start of the recording, which a timestamped dictation needs."
  :type 'boolean
  :group 'whisper-gt)

(defcustom whisper-gt-silence-threshold 1.0
  "Seconds of silence that end a chunk, or nil for the server's default.
With `whisper-gt-drop-silence', the recording server counts the silence
after speech in blocks of half a second, and the block in which speech
ends counts as speech, so a chunk ends after a pause of this value to
half a second more.  Without it, the server starts counting only after
about one second of silence."
  :type '(choice (const :tag "The server's default" nil) number)
  :group 'whisper-gt)

(defcustom whisper-gt-command-silence-threshold 0.5
  "Seconds of silence that end an utterance in command mode.
Commands are short, so this is shorter than
`whisper-gt-silence-threshold'; the shorter it is, the sooner a
command is transcribed after it is said."
  :type 'number
  :group 'whisper-gt)

(defcustom whisper-gt-command-prompt nil
  "Text sent to the transcription server as a prompt in command mode.
For example the command vocabulary, \"undo, next line, previous line\",
which makes Whisper more likely to write those words.  Nil sends none."
  :type '(choice (const :tag "None" nil) string)
  :group 'whisper-gt)

(defcustom whisper-gt-command-delete-chunks t
  "Non-nil to delete each chunk file in command mode once transcribed."
  :type 'boolean
  :group 'whisper-gt)

(defvar whisper-gt--listener nil
  "The listening session in progress (processor test or commands), or nil.
A plist:
  :name      shown in messages;
  :handler   called with each utterance's result, in chunk order;
  :stopping  non-nil once it has been asked to stop;
  :stopped   non-nil once the server has sent recording_stopped;
  :count     how many chunks have been announced;
  :next      the number of the next chunk to hand to :handler;
  :pending   an alist (NUMBER . RESULT-OR-NIL) of results not handled yet;
  :state     `command', `dictating' or `stopping' (the command listener;
             in `stopping' results are ignored);
  :warnings  the command listener's `whisper-gt-command-warnings';
  :start, :marker, :last-text  where dictated text goes, while dictating;
  :overlay   shows that text, while dictating.
A result is a plist (:text TEXT :segments SEGMENTS-OR-NIL :seconds S).")

(defvar whisper-gt--dictation nil
  "The dictation in progress, or nil.
A plist with these keys:
  :id       a fresh object identifying this dictation;
  :start    where the text goes, staying before it;
  :marker   where the text goes, moving past each insertion;
  :count    how many chunks have been announced;
  :next     the number of the next chunk whose text is to be inserted;
  :pending  an alist (NUMBER . TEXT-OR-NIL) of results not yet inserted;
  :inserted non-nil once some text has been inserted;
  :stopped  non-nil once the server has sent recording_stopped;
  :mode     `plain' or `timestamped';
  :overlay  shows where the text goes, see `whisper-gt--insertion-overlay'.")

(defface whisper-gt-inserting
  '((t :inherit highlight))
  "Face of the text a dictation in progress has inserted so far."
  :group 'whisper-gt)

(defcustom whisper-gt-insertion-indicator " 🎤 "
  "Text shown where the next dictated text will go, while dictating.
It is shown in the face `whisper-gt-mode-line-listening', not inserted.
Nil shows nothing there; the text inserted so far is still shown in the
face `whisper-gt-inserting'."
  :type '(choice (string :tag "Text") (const :tag "None" nil))
  :group 'whisper-gt)

(defun whisper-gt--insertion-overlay (start end)
  "Return an overlay showing the dictation from START to END, two markers.
The overlay grows with the text inserted at its end, and ends with
`whisper-gt-insertion-indicator'.  Remove it with `delete-overlay'."
  (let ((overlay (make-overlay start end (marker-buffer start) nil t)))
    (overlay-put overlay 'face 'whisper-gt-inserting)
    (when whisper-gt-insertion-indicator
      (overlay-put overlay 'after-string
                   (propertize whisper-gt-insertion-indicator
                               'face 'whisper-gt-mode-line-listening)))
    overlay))

(defun whisper-gt--plist-with (plist &rest pairs)
  "Return a copy of PLIST with the KEY VALUE PAIRS set."
  (if pairs
      (apply #'whisper-gt--plist-with
             (plist-put (copy-sequence plist) (car pairs) (cadr pairs))
             (cddr pairs))
    plist))

(defun whisper-gt--ready-texts (next pending)
  "Return (TEXTS . NEW-NEXT) for the results in PENDING that can be inserted.
TEXTS are the texts of chunks NEXT, NEXT+1, ... as long as PENDING has
each of them, in that order; a nil text (a chunk without speech, or a
failed transcription) is left out.  NEW-NEXT is the first number not
found."
  (let ((cell (assq next pending)))
    (if (null cell)
        (cons nil next)
      (let ((rest (whisper-gt--ready-texts (1+ next) pending)))
        (cons (if (and (cdr cell) (not (string-empty-p (cdr cell))))
                  (cons (cdr cell) (car rest))
                (car rest))
              (cdr rest))))))

(defun whisper-gt--insert (marker text)
  "Insert TEXT at MARKER, in MARKER's buffer, without moving point there.
When the buffer has been killed or cannot be changed, put TEXT on the
kill ring instead and say so."
  (if (not (buffer-live-p (marker-buffer marker)))
      (progn (kill-new text)
             (message "Whisper: the buffer is gone; the text is on the kill ring"))
    (condition-case err
        (with-current-buffer (marker-buffer marker)
          (save-excursion
            (goto-char marker)
            (insert text)))
      ((buffer-read-only text-read-only)
       (kill-new text)
       (message "Whisper: %s; the text is on the kill ring"
                (error-message-string err))))))

(defun whisper-gt--dictation-current-p (id)
  "Return non-nil when ID identifies the dictation in progress."
  (and whisper-gt--dictation (eq id (plist-get whisper-gt--dictation :id))))

(defun whisper-gt--dictation-finish ()
  "End the dictation in progress: stop listening to the server's events."
  (remove-hook 'whisper-gt-event-functions #'whisper-gt--dictation-event)
  (when whisper-gt--dictation
    (delete-overlay (plist-get whisper-gt--dictation :overlay))
    (set-marker (plist-get whisper-gt--dictation :marker) nil)
    (set-marker (plist-get whisper-gt--dictation :start) nil))
  (setq whisper-gt--dictation nil))

(defun whisper-gt--select-inserted (start end)
  "Make the text from START to END, two markers, the active region.
Point goes to END, in the buffer and in every window showing it."
  (let ((buffer (marker-buffer end)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char end)
        (push-mark start t t))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window end)))))

(defun whisper-gt--dictation-maybe-finish ()
  "Finish the dictation when it has stopped and every chunk has been inserted.
When text was inserted, it becomes the active region, with point at
its end."
  (let ((d whisper-gt--dictation))
    (when (and d (plist-get d :stopped)
               (> (plist-get d :next) (plist-get d :count)))
      (when (plist-get d :inserted)
        (whisper-gt--select-inserted (plist-get d :start) (plist-get d :marker)))
      (whisper-gt--dictation-finish)
      (message "Whisper: dictation done"))))

(defun whisper-gt--dictation-report-remaining ()
  "Say how many chunks are still being transcribed, once recording has stopped."
  (let ((d whisper-gt--dictation))
    (when (and d (plist-get d :stopped))
      (let ((remaining (- (1+ (plist-get d :count)) (plist-get d :next))))
        (when (> remaining 0)
          (message "Whisper: recording stopped; transcribing %d chunk%s..."
                   remaining (if (= remaining 1) "" "s")))))))

(defun whisper-gt--dictation-result (id number text error)
  "Record the result of chunk NUMBER of dictation ID, and insert what is ready.
TEXT is the transcription, or nil; ERROR, when non-nil, says why there
is no text.  Results for a dictation that is no longer in progress are
ignored."
  (when (whisper-gt--dictation-current-p id)
    (when error
      (message "Whisper: chunk %d: %s" number error))
    (let* ((d whisper-gt--dictation)
           (pending (cons (cons number (and text (funcall whisper-gt-cleanup-function text)))
                          (plist-get d :pending)))
           (ready (whisper-gt--ready-texts (plist-get d :next) pending))
           (texts (car ready))
           (next (cdr ready)))
      (when texts
        (whisper-gt--insert
         (plist-get d :marker)
         (concat (if (plist-get d :inserted) whisper-gt-chunk-separator "")
                 (string-join texts whisper-gt-chunk-separator))))
      (setq whisper-gt--dictation
            (whisper-gt--plist-with
             d
             :next next
             :pending (seq-remove (lambda (cell) (< (car cell) next)) pending)
             :inserted (or (plist-get d :inserted) (and texts t))))
      (whisper-gt--dictation-maybe-finish)
      (whisper-gt--dictation-report-remaining))))

(defun whisper-gt--chunk-text (mode segments offset)
  "Return the text of a chunk's SEGMENTS for a dictation in MODE.
MODE is `plain' or `timestamped'; OFFSET is the chunk's offset from
the start of the recording, needed only for `timestamped'."
  (pcase mode
    ('timestamped (whisper-gt-timestamped-format segments offset))
    (_ (whisper-gt-paragraphs-format segments whisper-gt-paragraph-pause))))

(defun whisper-gt--chunk-transcribe (id number mode event)
  "Transcribe the chunk of EVENT, number NUMBER of dictation ID in MODE."
  (let ((offset (plist-get event :offset)))
    (if (and (eq mode 'timestamped) (null offset))
        (whisper-gt--dictation-result
         id number nil
         "the recording server sent no offset; is drop_silence on, and is it up to date?")
      (whisper-gt-transcribe-segments
       (plist-get event :audio_file)
       (lambda (segments error)
         (whisper-gt--dictation-result
          id number (and segments (whisper-gt--chunk-text mode segments offset)) error))))))

(defun whisper-gt--dictation-event (event)
  "Act on EVENT from the recording server for the dictation in progress."
  (let ((d whisper-gt--dictation))
    (when d
      (pcase (plist-get event :type)
        ("recording_started"
         (message "Whisper: recording; run the same command again to stop"))
        ("chunk_ready"
         (let ((number (1+ (plist-get d :count)))
               (id (plist-get d :id)))
           (setq whisper-gt--dictation (whisper-gt--plist-with d :count number))
           (if (plist-get event :speech)
               (whisper-gt--chunk-transcribe id number (plist-get d :mode) event)
             (whisper-gt--dictation-result id number nil nil))))
        ((and type (or "recording_stopped" "connection_closed"))
         (when (equal type "connection_closed")
           (message "Whisper: the connection to the recording server closed"))
         (setq whisper-gt--dictation (whisper-gt--plist-with d :stopped t))
         (whisper-gt--dictation-maybe-finish)
         (whisper-gt--dictation-report-remaining))
        ("silence_warning"
         (message "Whisper: %s" (plist-get event :message)))
        ("error"
         (message "Whisper: the recording server reported: %s"
                  (plist-get event :error)))))))

;; The settings each recording sends; see `whisper-gt-recording-start'.
(defun whisper-gt--recording-settings ()
  "Return the start_recording settings that follow from the options."
  (append (and whisper-gt-drop-silence '((drop_silence . t)))
          (and whisper-gt-silence-threshold
               `((silence_threshold . ,whisper-gt-silence-threshold)))))

(defun whisper-gt--dictation-toggle (mode)
  "Start a dictation in MODE at point, or stop the one in progress.
MODE is `plain' or `timestamped'.  A dictation in progress is stopped
whichever command started it."
  (cond
   ((and (null whisper-gt--dictation) whisper-gt--listener)
    (user-error "Whisper: the %s is running; stop it first"
                (plist-get whisper-gt--listener :name)))
   ((null whisper-gt--dictation)
    (whisper-gt-connect)
    (let ((start (copy-marker (point) nil))
          (marker (copy-marker (point) t)))
      (setq whisper-gt--dictation
            (list :id (list 'dictation) :mode mode
                  :start start :marker marker
                  :overlay (whisper-gt--insertion-overlay start marker)
                  :count 0 :next 1 :pending nil :inserted nil :stopped nil)))
    (add-hook 'whisper-gt-event-functions #'whisper-gt--dictation-event)
    (condition-case err
        (whisper-gt-recording-start (whisper-gt--recording-settings))
      (error (whisper-gt--dictation-finish)
             (signal (car err) (cdr err))))
    (message "Whisper: starting the recording..."))
   ((plist-get whisper-gt--dictation :stopped)
    (message "Whisper: still transcribing the last chunks"))
   ((not (whisper-gt-connected-p))
    ;; No server to send recording_stopped: the recording has ended.
    (setq whisper-gt--dictation (whisper-gt--plist-with whisper-gt--dictation :stopped t))
    (whisper-gt--dictation-maybe-finish)
    (whisper-gt--dictation-report-remaining))
   (t
    (whisper-gt-recording-stop)
    (message "Whisper: stopping; the rest is being transcribed"))))

;;;###autoload
(defun whisper-gt-transcribe ()
  "Start dictating, or stop the dictation in progress.
When starting, the text of the dictation is inserted at point in the
current buffer: each piece goes after the text inserted before it,
even if point moves or another buffer is selected in the meantime.
The text is written one sentence to a line, and a pause of at least
`whisper-gt-paragraph-pause' seconds, or the end of a chunk, starts a
new paragraph.
When stopping, the rest of the audio is transcribed and inserted, and
the dictation ends once all of it has been.  Then the inserted text is
the active region, and point is at its end."
  (interactive)
  (whisper-gt--dictation-toggle 'plain))

;;;###autoload
(defun whisper-gt-transcribe-timestamped ()
  "Start a timestamped dictation, or stop the dictation in progress.
Like `whisper-gt-transcribe', but each chunk is written as a line
\"[C START END]\" followed by one line \"[START END] TEXT\" per segment,
with times counted from the start of the recording (mm:ss, or h:mm:ss
from an hour on).  The times leave out the silence around the speech
only when the transcription server has a VAD model; see
`whisper-gt-server-vad'.  Needs `whisper-gt-drop-silence'."
  (interactive)
  (unless (or whisper-gt--dictation whisper-gt-drop-silence)
    (user-error "Whisper: a timestamped dictation needs `whisper-gt-drop-silence'"))
  (whisper-gt--dictation-toggle 'timestamped))

;;;###autoload
(defun whisper-gt-transcribe-abort ()
  "Abandon the dictation in progress.
The recording stops, and text not inserted yet is discarded; text
already inserted stays."
  (interactive)
  (if (null whisper-gt--dictation)
      (message "Whisper: no dictation in progress")
    (unless (plist-get whisper-gt--dictation :stopped)
      ;; A server that has gone away cannot be told to stop; abort anyway.
      (condition-case err
          (whisper-gt-recording-stop)
        (user-error (message "%s" (error-message-string err)))))
    (whisper-gt--dictation-finish)
    (message "Whisper: dictation aborted")))

;;;; Listening: each utterance goes to a handler

(defun whisper-gt--command-recording-settings ()
  "Return the start_recording settings of command mode.
keep_full_recording asks the server not to write the full recording,
so that the silence between commands is not stored; a server that
does not know the setting ignores it."
  `((drop_silence . t)
    (silence_threshold . ,whisper-gt-command-silence-threshold)
    (keep_full_recording . :json-false)))

(defun whisper-gt--listener-finish ()
  "End the listening session: stop listening to the server's events.
A dictation in progress inside it is ended first."
  (when (eq (plist-get whisper-gt--listener :state) 'dictating)
    (whisper-gt--listener-dictation-end))
  (remove-hook 'whisper-gt-event-functions #'whisper-gt--listener-event)
  (setq whisper-gt--listener nil)
  (force-mode-line-update t))

(defun whisper-gt--listener-maybe-finish ()
  "Finish the session when it has stopped and every chunk has been handled."
  (let ((listener whisper-gt--listener))
    (when (and listener (plist-get listener :stopped)
               (> (plist-get listener :next) (plist-get listener :count)))
      (whisper-gt--listener-finish)
      (message "Whisper: %s stopped" (plist-get listener :name)))))

(defun whisper-gt--ready-results (next pending)
  "Return (RESULTS . NEW-NEXT): the results in PENDING from NEXT on, in order.
RESULTS stops at the first number missing from PENDING; nil results (a
chunk without speech, a failed transcription) are left out."
  (let ((cell (assq next pending)))
    (if (null cell)
        (cons nil next)
      (let ((rest (whisper-gt--ready-results (1+ next) pending)))
        (cons (if (cdr cell) (cons (cdr cell) (car rest)) (car rest))
              (cdr rest))))))

(defun whisper-gt--listener-result (listener number result)
  "Record RESULT for chunk NUMBER of LISTENER; hand on what is ready, in order.
Results for a session that is no longer in progress are ignored."
  (when (and whisper-gt--listener (eq listener (plist-get whisper-gt--listener :id)))
    (let* ((pending (cons (cons number result) (plist-get whisper-gt--listener :pending)))
           (ready (whisper-gt--ready-results (plist-get whisper-gt--listener :next) pending)))
      (setq whisper-gt--listener
            (whisper-gt--plist-with
             whisper-gt--listener
             :next (cdr ready)
             :pending (seq-remove (lambda (cell) (< (car cell) (cdr ready))) pending)))
      ;; Each result can change the state the next one is handled in.
      (dolist (each (car ready))
        (when whisper-gt--listener
          (funcall (plist-get whisper-gt--listener :handler) each)))
      (whisper-gt--listener-maybe-finish))))

(defun whisper-gt--listener-transcribe (listener number file dictating)
  "Transcribe chunk NUMBER of LISTENER from FILE.
While DICTATING, ask for segments (for the layout of dictation);
otherwise for text, which is faster.  The chunk file is deleted
afterwards when `whisper-gt-command-delete-chunks' is non-nil."
  (let ((sent (float-time))
        (done (lambda (result error)
                (when (and whisper-gt-command-delete-chunks (file-exists-p file))
                  (delete-file file))
                (when error (message "Whisper: %s" error))
                (whisper-gt--listener-result listener number result))))
    (if dictating
        (whisper-gt-transcribe-segments
         file
         (lambda (segments error)
           (funcall done
                    (and segments
                         (list :text (string-join (mapcar (lambda (s) (plist-get s :text))
                                                          segments)
                                                  " ")
                               :segments segments :seconds (- (float-time) sent)))
                    error)))
      (whisper-gt-transcribe-file
       file
       (lambda (text error)
         (funcall done
                  (and text (not (string-empty-p text))
                       (list :text text :segments nil :seconds (- (float-time) sent)))
                  error))
       nil nil
       (and whisper-gt-command-prompt `(("prompt" . ,whisper-gt-command-prompt)))))))

(defun whisper-gt--listener-event (event)
  "Act on EVENT from the recording server for the listening session."
  (let ((listener whisper-gt--listener))
    (when listener
      (pcase (plist-get event :type)
        ("chunk_ready"
         (let ((number (1+ (plist-get listener :count)))
               (id (plist-get listener :id)))
           (setq whisper-gt--listener (whisper-gt--plist-with listener :count number))
           (if (plist-get event :speech)
               (whisper-gt--listener-transcribe
                id number (plist-get event :audio_file)
                (eq (plist-get listener :state) 'dictating))
             (whisper-gt--listener-result id number nil))))
        ((and type (or "recording_stopped" "connection_closed"))
         (when (equal type "connection_closed")
           (message "Whisper: the connection to the recording server closed"))
         (setq whisper-gt--listener (whisper-gt--plist-with listener :stopped t))
         (whisper-gt--listener-maybe-finish))
        ("error"
         (message "Whisper: the recording server reported: %s"
                  (plist-get event :error)))))))

(defun whisper-gt--listener-toggle (name handler)
  "Start a listening session called NAME with HANDLER, or stop it.
HANDLER is called with the result of each utterance, in the order the
utterances were said; see `whisper-gt--listener'.  Only one session or
dictation runs at a time."
  (let ((running (and whisper-gt--listener (plist-get whisper-gt--listener :name))))
    (cond
     (whisper-gt--dictation
      (user-error "Whisper: a dictation is in progress"))
     ((and running (not (equal running name)))
      (user-error "Whisper: the %s is running; stop it first" running))
     ((null running)
      (whisper-gt-connect)
      (setq whisper-gt--listener
            (list :id (list 'listener) :name name :handler handler
                  :stopping nil :stopped nil :count 0 :next 1 :pending nil
                  :state 'command))
      (force-mode-line-update t)
      (add-hook 'whisper-gt-event-functions #'whisper-gt--listener-event)
      (condition-case err
          (whisper-gt-recording-start (whisper-gt--command-recording-settings))
        (error (whisper-gt--listener-finish)
               (signal (car err) (cdr err))))
      (message "Whisper: %s listening; run the same command again to stop" name))
     ((plist-get whisper-gt--listener :stopping)
      (message "Whisper: the %s is stopping" name))
     ((not (whisper-gt-connected-p))
      ;; No server to send recording_stopped: the recording has ended.
      (setq whisper-gt--listener
            (whisper-gt--plist-with whisper-gt--listener :stopping t :stopped t))
      (whisper-gt--listener-maybe-finish))
     (t
      (setq whisper-gt--listener (whisper-gt--plist-with whisper-gt--listener :stopping t))
      (whisper-gt-recording-stop)
      (message "Whisper: stopping the %s" name)))))

;;;###autoload
(defun whisper-gt-processor-test ()
  "Start listening, showing the text of each stretch of speech; or stop.
While it runs, every chunk with speech is transcribed as in command
mode and its text shown with `message', followed by the seconds the
transcription took.  It runs until this command is called again.  It
cannot run while a dictation or another listening session is in
progress.  See `whisper-gt-command-silence-threshold',
`whisper-gt-command-prompt' and `whisper-gt-command-delete-chunks'."
  (interactive)
  (whisper-gt--listener-toggle
   "processor test"
   (lambda (result)
     (message "%s (whisper %.2f s)" (plist-get result :text) (plist-get result :seconds)))))

;;;; Mode-line indicator

(defcustom whisper-gt-mode-line-listening " 🎤 "
  "Text at the left of the mode line while whisper-gt is listening.
Shown by `whisper-gt-indicator-mode' while the command listener or the
processor test runs, in the face `whisper-gt-mode-line-listening'."
  :type 'string
  :group 'whisper-gt)

(defcustom whisper-gt-mode-line-dictating " 🎤 ✍ "
  "Text at the left of the mode line while the command listener dictates."
  :type 'string
  :group 'whisper-gt)

(defface whisper-gt-mode-line-listening
  '((t :inherit error :inverse-video t))
  "Face of the microphone in the mode line while whisper-gt is listening.
By default the colour of the face `error', which every theme sets to
stand out, becomes the background, so the tint follows the theme."
  :group 'whisper-gt)

(defconst whisper-gt--mode-line-entry '(:eval (whisper-gt--mode-line-indicator))
  "The entry `whisper-gt-indicator-mode' puts in `mode-line-format'.")

(defun whisper-gt--mode-line-indicator ()
  "Return the mode-line text for the listening session, or nil."
  (when whisper-gt--listener
    (let ((dictating (eq (plist-get whisper-gt--listener :state) 'dictating)))
      (concat (propertize (if dictating whisper-gt-mode-line-dictating
                            whisper-gt-mode-line-listening)
                          'face 'whisper-gt-mode-line-listening
                          'help-echo (format "whisper-gt: %s %s"
                                             (plist-get whisper-gt--listener :name)
                                             (if dictating "dictating" "listening")))
              " "))))

;;;###autoload
(define-minor-mode whisper-gt-indicator-mode
  "Show a microphone at the left of the mode line while whisper-gt listens.
The text is `whisper-gt-mode-line-listening'.  The mode adds one entry
at the front of the default value of `mode-line-format', so it shows in
every buffer that uses the default mode line; turning the mode off
removes the entry."
  :global t
  :group 'whisper-gt
  (let ((format (default-value 'mode-line-format)))
    (setq-default mode-line-format
                  (if whisper-gt-indicator-mode
                      (if (member whisper-gt--mode-line-entry format)
                          format
                        (cons whisper-gt--mode-line-entry format))
                    (remove whisper-gt--mode-line-entry format))))
  (force-mode-line-update t))

;;;; Commands

(defcustom whisper-gt-command-keywords '("computer")
  "Words that start a spoken command; any of them can be used.
An utterance is KEYWORD COMMAND [PAYLOAD].  Several keywords help when
Whisper writes one of them differently.  They are compared without
case or punctuation."
  :type '(repeat string)
  :group 'whisper-gt)

(defcustom whisper-gt-commands nil
  "The spoken commands: a list of (FUNCTION PHRASE...).
FUNCTION is called with one argument, the payload: the text said after
the phrase, a string, possibly empty.  Each PHRASE is one or more words
that select FUNCTION; when several phrases match, the longest wins.
Phrases are compared without case or punctuation."
  :type '(repeat (cons function (repeat string)))
  :group 'whisper-gt)

(defcustom whisper-gt-command-warnings 'commands
  "Which utterances `whisper-gt-command-dispatch' warns about.
  `commands'  a keyword followed by no command it understands (the default);
  `all'       also an utterance that does not start with a keyword;
  nil         none.
With a prefix argument, `whisper-gt-listen-commands' warns about all for
that session."
  :type '(choice (const :tag "Commands not understood" commands)
                 (const :tag "Also utterances without a keyword" all)
                 (const :tag "None" nil))
  :group 'whisper-gt)

(defun whisper-gt--command-warnings ()
  "Return the warnings in force: the command listener's, else the option's."
  (if (plist-member whisper-gt--listener :warnings)
      (plist-get whisper-gt--listener :warnings)
    whisper-gt-command-warnings))

(defun whisper-gt--command-warn (level format &rest args)
  "Show FORMAT with ARGS, prefixed by \"Whisper: \", when LEVEL is warned about.
LEVEL is `commands' or `all', see `whisper-gt-command-warnings'."
  (let ((warnings (whisper-gt--command-warnings)))
    (when (or (eq warnings 'all) (and (eq warnings 'commands) (eq level 'commands)))
      (apply #'message (concat "Whisper: " format) args))))

(defvar whisper-gt--command-retry nil
  "The words after the keyword of the last unrecognized command, or nil.
A list of the words as Whisper wrote them; see
`whisper-gt-command-dispatch'.")

(defun whisper-gt--words (text)
  "Return the words of TEXT as a list of (NORMALIZED . ORIGINAL).
NORMALIZED is the word in lowercase without punctuation; words that are
only punctuation are left out."
  (seq-remove
   (lambda (word) (string-empty-p (car word)))
   (mapcar (lambda (original)
             (cons (replace-regexp-in-string "[^[:alnum:]'-]" "" (downcase original))
                   original))
           (split-string text))))

(defun whisper-gt--command-match (words)
  "Return (FUNCTION . LENGTH) for the longest phrase that starts WORDS, or nil.
WORDS are normalized words; LENGTH is the number of words of the phrase."
  (car (sort (seq-mapcat
              (lambda (entry)
                (seq-keep
                 (lambda (phrase)
                   (let ((phrase-words (mapcar #'car (whisper-gt--words phrase))))
                     (and phrase-words
                          (equal phrase-words (seq-take words (length phrase-words)))
                          (cons (car entry) (length phrase-words)))))
                 (cdr entry)))
              whisper-gt-commands)
             (lambda (a b) (> (cdr a) (cdr b))))))

(defun whisper-gt--payload (words)
  "Return WORDS, (NORMALIZED . ORIGINAL) pairs, as a payload string.
The original words are joined by spaces, without the punctuation
Whisper puts at the end of a sentence."
  (replace-regexp-in-string "[.,!?。、！？]+\\'" ""
                            (string-join (mapcar #'cdr words) " ")))

(defun whisper-gt-command-parse (text)
  "Parse TEXT, one utterance, as KEYWORD COMMAND [PAYLOAD].
Return a plist whose :status is one of
  `empty'       TEXT has no words;
  `no-keyword'  the first word is not in `whisper-gt-command-keywords';
  `no-command'  the keyword is alone;
  `unknown'     no phrase of `whisper-gt-commands' follows the keyword;
                :words are the words after it, (NORMALIZED . ORIGINAL);
  `command'     :function is the command, :length the number of words
                of its phrase, :payload the text after it."
  (let ((words (whisper-gt--words text))
        (keywords (mapcar (lambda (k) (car (car (whisper-gt--words k))))
                          whisper-gt-command-keywords)))
    (cond
     ((null words) (list :status 'empty))
     ((not (member (car (car words)) keywords)) (list :status 'no-keyword))
     ((null (cdr words)) (list :status 'no-command))
     (t
      (let ((match (whisper-gt--command-match (mapcar #'car (cdr words)))))
        (if (null match)
            (list :status 'unknown :words (cdr words))
          (list :status 'command :function (car match) :length (cdr match)
                :payload (whisper-gt--payload (nthcdr (cdr match) (cdr words))))))))))

(defun whisper-gt-command-dispatch (text)
  "Run the command spoken in TEXT, or warn that there is none.
Which utterances are warned about is set by `whisper-gt-command-warnings'.
When the command is not recognized, the words after the keyword are
remembered: the next command said without a payload gets them, less as
many leading words as its phrase has (so \"computer srch foo\" then
\"computer search\" runs search with \"foo\").  They are used once.
The command runs from a timer, as soon as Emacs is idle, so that it can
prompt and be interrupted like any other command."
  (let ((parse (whisper-gt-command-parse text)))
    (pcase (plist-get parse :status)
      ('empty nil)
      ('no-keyword
       (whisper-gt--command-warn 'all "not a command (no keyword): %s" text))
      ('no-command
       (whisper-gt--command-warn 'commands "a keyword without a command: %s" text))
      ('unknown
       (setq whisper-gt--command-retry (plist-get parse :words))
       (whisper-gt--command-warn
        'commands "unknown command: %s (say the keyword and a command to use its words)"
        text))
      ('command
       (let* ((payload (plist-get parse :payload))
              (retry whisper-gt--command-retry)
              (payload (if (and (string-empty-p payload) retry)
                           (whisper-gt--payload (nthcdr (plist-get parse :length) retry))
                         payload)))
         (setq whisper-gt--command-retry nil)
         ;; Run from a timer, not from the transcription's process sentinel:
         ;; there `inhibit-quit' is t, so a command that prompts could not be
         ;; interrupted with C-g.
         (run-at-time 0 nil #'whisper-gt--command-run
                      (plist-get parse :function) payload))))))

(defcustom whisper-gt-command-focus-frame t
  "Non-nil to bring Emacs to the front before each spoken command runs.
The most recently selected frame gets the focus, so that the command's
effect is visible; on macOS Emacs comes in front of the other
applications.  This applies to the commands of `whisper-gt-commands'
and to the listen, stop and help phrases, not to speech that is not a
command or to dictated text."
  :type 'boolean
  :group 'whisper-gt)

(defun whisper-gt--command-focus ()
  "Bring Emacs to the front if `whisper-gt-command-focus-frame' is non-nil."
  (when whisper-gt-command-focus-frame
    (select-frame-set-input-focus (selected-frame))))

(defun whisper-gt--command-run (function payload)
  "Call FUNCTION with PAYLOAD, reporting an error instead of signalling it.
Emacs is brought to the front first; see `whisper-gt-command-focus-frame'."
  (condition-case err
      (progn
        (whisper-gt--command-focus)
        (funcall function payload))
    (error (message "Whisper: %s failed: %s" function (error-message-string err)))))

(defcustom whisper-gt-listen-phrases '("listen")
  "Phrases that, after a keyword, start dictating in the command listener.
From then on each utterance is inserted at the point where the phrase
was heard, until a phrase of `whisper-gt-stop-phrases'."
  :type '(repeat string)
  :group 'whisper-gt)

(defcustom whisper-gt-stop-phrases '("stop")
  "Phrases that, after a keyword, stop dictating in the command listener.
The whole utterance must be the keyword and the phrase."
  :type '(repeat string)
  :group 'whisper-gt)

(defcustom whisper-gt-help-phrases '("help")
  "Phrases that, after a keyword, show the help of the command listener.
The whole utterance must be the keyword and the phrase; see
`whisper-gt-help'."
  :type '(repeat string)
  :group 'whisper-gt)

(defun whisper-gt--keyword-phrase-p (text phrases)
  "Return non-nil when TEXT is a keyword followed by exactly one of PHRASES.
Case and punctuation are ignored."
  (let ((words (mapcar #'car (whisper-gt--words text)))
        (keywords (mapcar (lambda (k) (car (car (whisper-gt--words k))))
                          whisper-gt-command-keywords)))
    (and words (member (car words) keywords)
         (seq-some (lambda (phrase)
                     (equal (cdr words) (mapcar #'car (whisper-gt--words phrase))))
                   phrases))))

(defun whisper-gt--listener-dictation-begin ()
  "Start dictating into the selected window's buffer, at its point."
  (let* ((window (selected-window))
         (buffer (window-buffer window))
         (point (window-point window))
         (start (with-current-buffer buffer (copy-marker point nil)))
         (marker (with-current-buffer buffer (copy-marker point t))))
    (setq whisper-gt--listener
          (whisper-gt--plist-with
           whisper-gt--listener
           :state 'dictating
           :start start
           :marker marker
           :overlay (whisper-gt--insertion-overlay start marker)
           :last-text nil))
    (force-mode-line-update t)
    (message "Whisper: dictating into %s; say a keyword and %s to stop"
             (buffer-name buffer) (car whisper-gt-stop-phrases))))

(defun whisper-gt--listener-dictation-end ()
  "Stop dictating: the inserted text becomes the region, point at its end."
  (let ((start (plist-get whisper-gt--listener :start))
        (end (plist-get whisper-gt--listener :marker)))
    (delete-overlay (plist-get whisper-gt--listener :overlay))
    (when (plist-get whisper-gt--listener :last-text)
      (whisper-gt--select-inserted start end))
    (set-marker start nil)
    (set-marker end nil)
    (setq whisper-gt--listener
          (whisper-gt--plist-with whisper-gt--listener
                                  :state 'command :start nil :marker nil
                                  :overlay nil :last-text nil))
    (force-mode-line-update t)
    (message "Whisper: dictation ended")))

(defun whisper-gt--dictated-text (result)
  "Return the text of RESULT laid out as dictation is.
With segments, as `whisper-gt-paragraphs-format' lays them out;
otherwise one sentence to a line."
  (funcall whisper-gt-cleanup-function
           (if (plist-get result :segments)
               (whisper-gt-paragraphs-format (plist-get result :segments)
                                             whisper-gt-paragraph-pause)
             (string-join (whisper-gt--sentences (plist-get result :text)) "\n"))))

(defun whisper-gt--dictation-join (previous)
  "Return what goes between PREVIOUS, the text inserted last, and the next.
A new line after a finished sentence, otherwise a space, so that a short
pause in the middle of a sentence does not break it."
  (cond
   ((null previous) "")
   ;; In a character class `]' is literal only first.
   ((string-match-p "[.?!。？！][]\"'”’)」』]*\\'" previous) "\n")
   (t " ")))

(defun whisper-gt--listener-insert (result)
  "Insert the text of RESULT where the command listener is dictating."
  (let ((text (whisper-gt--dictated-text result)))
    (unless (string-empty-p text)
      (whisper-gt--insert
       (plist-get whisper-gt--listener :marker)
       (concat (whisper-gt--dictation-join (plist-get whisper-gt--listener :last-text))
               text))
      (setq whisper-gt--listener
            (whisper-gt--plist-with whisper-gt--listener :last-text text)))))

(defun whisper-gt--help-spoken ()
  "Show the help for the spoken help phrase, bringing Emacs to the front."
  (whisper-gt--command-focus)
  (whisper-gt-help))

(defun whisper-gt--listen-commands-handle (result)
  "Handle RESULT, one utterance, in the command listener's current state."
  (let ((text (plist-get result :text)))
    (pcase (plist-get whisper-gt--listener :state)
      ('stopping nil)
      ('dictating
       (if (whisper-gt--keyword-phrase-p text whisper-gt-stop-phrases)
           (progn (whisper-gt--command-focus)
                  (whisper-gt--listener-dictation-end))
         (whisper-gt--listener-insert result)))
      (_
       (cond
        ((whisper-gt--keyword-phrase-p text whisper-gt-listen-phrases)
         (whisper-gt--command-focus)
         (whisper-gt--listener-dictation-begin))
        ((whisper-gt--keyword-phrase-p text whisper-gt-help-phrases)
         ;; From a timer, as commands run: see `whisper-gt-command-dispatch'.
         (run-at-time 0 nil #'whisper-gt--help-spoken))
        (t (whisper-gt-command-dispatch text)))))))

;;;###autoload
(defun whisper-gt-listen-commands (&optional warn-all)
  "Start listening for spoken commands, or stop.
Each utterance is KEYWORD COMMAND [PAYLOAD], see
`whisper-gt-command-keywords' and `whisper-gt-commands'; it is run by
`whisper-gt-command-dispatch' in the window selected when its
transcription arrives.  A keyword and a phrase of
`whisper-gt-listen-phrases' (\"Emacs listen\") start dictating at the
point of the selected window: what is said is inserted there, as
`whisper-gt-transcribe' inserts it, until a keyword and a phrase of
`whisper-gt-stop-phrases' (\"Emacs stop\").  Utterances are handled in
the order they were said.  It runs until this command is called again.
Stopping it ends a dictation in progress first, as
`whisper-gt-listen-stop-dictating' does, and then ignores what is
still being transcribed: no command runs and no text is inserted.
`whisper-gt-command-warnings' says which utterances are warned about;
with a prefix argument WARN-ALL, all those not understood, including
those without a keyword."
  (interactive "P")
  (let ((starting (null whisper-gt--listener)))
    (when (and (eq (plist-get whisper-gt--listener :handler) #'whisper-gt--listen-commands-handle)
               (not (plist-get whisper-gt--listener :stopping)))
      (whisper-gt--listen-commands-stopping))
    (whisper-gt--listener-toggle "command listener" #'whisper-gt--listen-commands-handle)
    (when (and starting whisper-gt--listener)
      (setq whisper-gt--listener
            (whisper-gt--plist-with whisper-gt--listener
                                    :warnings (if warn-all 'all whisper-gt-command-warnings))))))

(defun whisper-gt--listen-commands-stopping ()
  "Put the command listener in the `stopping' state, ending any dictation first."
  (when (eq (plist-get whisper-gt--listener :state) 'dictating)
    (whisper-gt--listener-skip-unhandled)
    (whisper-gt--listener-dictation-end))
  (setq whisper-gt--listener (whisper-gt--plist-with whisper-gt--listener :state 'stopping)))

(defun whisper-gt--command-listener-check ()
  "Signal a `user-error' unless the command listener is running."
  (unless (eq (plist-get whisper-gt--listener :handler) #'whisper-gt--listen-commands-handle)
    (user-error "Whisper: the command listener is not running (M-x whisper-gt-listen-commands)"))
  (when (eq (plist-get whisper-gt--listener :state) 'stopping)
    (user-error "Whisper: the command listener is stopping")))

(defun whisper-gt--listener-skip-unhandled ()
  "Drop the chunks announced but not handled yet.
They were said before the state was switched by hand."
  (setq whisper-gt--listener
        (whisper-gt--plist-with whisper-gt--listener
                                :next (1+ (plist-get whisper-gt--listener :count))
                                :pending nil)))

;;;###autoload
(defun whisper-gt-listen-start-dictating ()
  "Make the command listener dictate, as saying \"Emacs listen\" does.
For when the listen phrase is not recognized, as in a noisy room.
Chunks said before this command and not handled yet are dropped."
  (interactive)
  (whisper-gt--command-listener-check)
  (if (eq (plist-get whisper-gt--listener :state) 'dictating)
      (message "Whisper: already dictating")
    (whisper-gt--listener-skip-unhandled)
    (whisper-gt--listener-dictation-begin)))

;;;###autoload
(defun whisper-gt-listen-stop-dictating ()
  "Return the command listener to commands, as saying \"Emacs stop\" does.
For when the stop phrase is not recognized, as in a noisy room.
Chunks said before this command and not handled yet are dropped,
neither inserted nor run as commands."
  (interactive)
  (whisper-gt--command-listener-check)
  (if (not (eq (plist-get whisper-gt--listener :state) 'dictating))
      (message "Whisper: not dictating")
    (whisper-gt--listener-skip-unhandled)
    (whisper-gt--listener-dictation-end)))

;;;###autoload
(defun whisper-gt-reset ()
  "End everything whisper-gt is doing and close the connection.
A dictation or listener in progress ends (text not inserted yet is
discarded), the recording server is asked to stop recording, the
connection to it is closed, and the transcription requests in progress
are stopped.  Use it when whisper-gt is in a state it does not leave."
  (interactive)
  (when whisper-gt--dictation
    (whisper-gt--dictation-finish))
  (when whisper-gt--listener
    (whisper-gt--listener-finish))
  (when (whisper-gt-connected-p)
    (ignore-errors (whisper-gt-recording-stop)))
  (whisper-gt-disconnect)
  (dolist (process (process-list))
    (when (string-prefix-p "whisper-gt-transcribe" (process-name process))
      (set-process-sentinel process #'ignore)
      (delete-process process)
      (when (buffer-live-p (process-buffer process))
        (kill-buffer (process-buffer process)))))
  (setq whisper-gt--command-retry nil)
  (force-mode-line-update t)
  (message "Whisper: reset"))

;;;; Command functions
;; Functions for `whisper-gt-commands'; each takes the payload.  They act
;; on the selected window, which the command runs in.

(defun whisper-gt-command-front (_payload)
  "Bring Emacs's most recently selected frame to the front and focus it.
On macOS this also brings Emacs in front of the other applications.
The payload is ignored."
  (select-frame-set-input-focus (selected-frame)))

(defun whisper-gt-command-ctrl-c-ctrl-c (_payload)
  "Run the command bound to Control-c Control-c in the selected buffer.
For example `org-capture-finalize' in a capture buffer.  The payload is
ignored."
  (with-selected-window (selected-window)
    (let ((command (key-binding (kbd "C-c C-c"))))
      (if (commandp command)
          (call-interactively command)
        (message "Whisper: C-c C-c runs no command in %s" (buffer-name))))))

(defconst whisper-gt--number-words
  '(("one" . 1) ("two" . 2) ("three" . 3) ("four" . 4) ("five" . 5)
    ("six" . 6) ("seven" . 7) ("eight" . 8) ("nine" . 9) ("ten" . 10)
    ("eleven" . 11) ("twelve" . 12) ("thirteen" . 13) ("fourteen" . 14)
    ("fifteen" . 15) ("sixteen" . 16) ("seventeen" . 17) ("eighteen" . 18)
    ("nineteen" . 19) ("twenty" . 20)
    ;; Words Whisper writes for a number after a command.
    ("won" . 1) ("to" . 2) ("too" . 2) ("for" . 4) ("ate" . 8))
  "Words read as a count by `whisper-gt-command-count'.")

(defun whisper-gt-command-count (payload)
  "Return the count at the start of PAYLOAD, or 1.
The count is a number in digits or a word of
`whisper-gt--number-words'; anything else, or nothing, is 1."
  (let ((word (car (car (whisper-gt--words payload)))))
    (cond
     ((null word) 1)
     ((string-match-p "\\`[0-9]+\\'" word) (max 1 (string-to-number word)))
     (t (alist-get word whisper-gt--number-words 1 nil #'equal)))))

(defun whisper-gt-command-down (payload)
  "Move point down one line, or as many as the count in PAYLOAD.
See `whisper-gt-command-count'."
  (with-selected-window (selected-window)
    (line-move (whisper-gt-command-count payload) t)))

(defun whisper-gt-command-up (payload)
  "Move point up one line, or as many as the count in PAYLOAD.
See `whisper-gt-command-count'."
  (with-selected-window (selected-window)
    (line-move (- (whisper-gt-command-count payload)) t)))

(defun whisper-gt--scroll (function count)
  "Call FUNCTION, a scroll command, COUNT times in the selected window.
At the end or the start of the buffer, say so and stop."
  (with-selected-window (selected-window)
    (condition-case err
        (dotimes (_ count) (funcall function))
      ((beginning-of-buffer end-of-buffer)
       (message "Whisper: %s" (error-message-string err))))))

(defun whisper-gt-command-page-down (payload)
  "Scroll the selected window one screen forward, or as many as the count.
See `whisper-gt-command-count' for the count in PAYLOAD."
  (whisper-gt--scroll #'scroll-up-command (whisper-gt-command-count payload)))

(defun whisper-gt-command-page-up (payload)
  "Scroll the selected window one screen back, or as many as the count.
See `whisper-gt-command-count' for the count in PAYLOAD."
  (whisper-gt--scroll #'scroll-down-command (whisper-gt-command-count payload)))

(defcustom whisper-gt-execute-functions '((message . t))
  "The functions `whisper-gt-command-execute' may run: (FUNCTION . ARGUMENT).
ARGUMENT non-nil means FUNCTION is called with the rest of the spoken
text, a string; nil means it is called with no argument, interactively
when it is a command."
  :type '(repeat (cons function (boolean :tag "Takes the rest of the text")))
  :group 'whisper-gt)

(defun whisper-gt--execute-match (words)
  "Return (ENTRY . LENGTH) for the longest name WORDS start with, or nil.
WORDS are normalized words; the name is the first LENGTH of them joined
by dashes; ENTRY is its element of `whisper-gt-execute-functions'."
  (seq-some (lambda (length)
              (let* ((name (string-join (seq-take words length) "-"))
                     (entry (seq-find (lambda (e) (equal (symbol-name (car e)) name))
                                      whisper-gt-execute-functions)))
                (and entry (cons entry length))))
            (number-sequence (length words) 1 -1)))

(defun whisper-gt-command-execute (payload)
  "Run the function of `whisper-gt-execute-functions' named in PAYLOAD.
The words of PAYLOAD, in lower case and joined by dashes, start with the
function's name (the longest that matches); the rest of PAYLOAD, as
Whisper wrote it, is its argument when it takes one.  So \"execute
message Hello there\" calls (message \"Hello there\")."
  (let* ((words (whisper-gt--words payload))
         (match (whisper-gt--execute-match (mapcar #'car words))))
    (if (null match)
        (message "Whisper: no function to execute in: %s" payload)
      (let ((function (car (car match)))
            (rest (whisper-gt--payload (nthcdr (cdr match) words))))
        (cond
         ((cdr (car match)) (funcall function rest))
         ((commandp function) (call-interactively function))
         (t (funcall function)))))))

;;;; Help

(defconst whisper-gt-help-buffer-name "*whisper-help*"
  "The name of the buffer `whisper-gt-help' shows.")

(defun whisper-gt-help-quit ()
  "Close the help window and kill its buffer."
  (interactive)
  (quit-window t))

(defvar-keymap whisper-gt-help-mode-map
  :parent special-mode-map
  "q" #'whisper-gt-help-quit)

(define-derived-mode whisper-gt-help-mode special-mode "Whisper-Help"
  "Mode of the buffer `whisper-gt-help' shows.
\\{whisper-gt-help-mode-map}")

(defun whisper-gt--quoted-list (strings)
  "Return STRINGS quoted and separated by commas."
  (string-join (mapcar (lambda (s) (format "\"%s\"" s)) strings) ", "))

(defun whisper-gt--function-summary (function)
  "Return the first line of FUNCTION's documentation, or a placeholder."
  (let ((doc (ignore-errors (documentation function t))))
    (if (and doc (not (string-empty-p doc)))
        (car (split-string doc "\n"))
      "(no documentation)")))

(defun whisper-gt--function-name (function)
  "Return FUNCTION's name, or \"an anonymous function\"."
  (if (symbolp function) (symbol-name function) "an anonymous function"))

(defun whisper-gt--listener-state-description ()
  "Return a sentence saying what the command listener is doing now."
  (if (not (eq (plist-get whisper-gt--listener :handler)
               #'whisper-gt--listen-commands-handle))
      "The command listener is off: M-x whisper-gt-listen-commands starts it."
    (pcase (plist-get whisper-gt--listener :state)
      ('dictating "The command listener is dictating.")
      ('stopping "The command listener is stopping.")
      (_ "The command listener is listening for commands."))))

(defun whisper-gt--help-text ()
  "Return the text of the help buffer, from the current options."
  (let ((keyword (or (car whisper-gt-command-keywords) "KEYWORD")))
    (string-join
     (append
      (list "Spoken commands (whisper-gt)"
            ""
            (whisper-gt--listener-state-description)
            ""
            (format "Every command starts with a keyword: %s."
                    (whisper-gt--quoted-list whisper-gt-command-keywords))
            "Then the command's phrase, then (for some commands) more text, the"
            "payload.  Case and punctuation do not matter."
            (if whisper-gt-command-focus-frame
                "Before a command runs, Emacs is brought to the front."
              "")
            ""
            "Commands"
            "")
      (if whisper-gt-commands
          (mapcan (lambda (entry)
                    (list (format "  %s %s" keyword (string-join (cdr entry) " / "))
                          (format "      %s: %s"
                                  (whisper-gt--function-name (car entry))
                                  (whisper-gt--function-summary (car entry)))))
                  whisper-gt-commands)
        (list "  None: set `whisper-gt-commands'."))
      (list ""
            "Dictation"
            ""
            (format "  %s %s" keyword (string-join whisper-gt-listen-phrases " / "))
            "      Start dictating at point in the selected window: from then on"
            "      everything said is inserted there, in the order it was said."
            (format "  %s %s" keyword (string-join whisper-gt-stop-phrases " / "))
            "      Stop dictating (the whole utterance must be just this).  The"
            "      dictated text becomes the region, and commands work again."
            "  M-x whisper-gt-listen-start-dictating"
            "  M-x whisper-gt-listen-stop-dictating"
            "      The same from the keyboard, for when the phrase is not"
            "      recognized, as in a noisy room."
            ""
            "Other"
            ""
            (format "  %s %s" keyword (string-join whisper-gt-help-phrases " / "))
            "  M-x whisper-gt-help"
            "      This buffer."
            "  M-x whisper-gt-listen-commands"
            "      Start the command listener, or stop it (a dictation in progress"
            "      ends first).  With a prefix argument, warn about everything"
            "      not understood, including speech without a keyword."
            "  M-x whisper-gt-reset"
            "      End everything at once (listener, dictation, connection,"
            "      transcriptions in progress), whatever the state."
            ""
            "Press q to close this buffer."))
     "\n")))

;;;###autoload
(defun whisper-gt-help ()
  "Show the spoken commands and how to dictate, in `whisper-gt-help-buffer-name'.
The buffer is read-only and made again from the current options each
time; q closes it and kills it."
  (interactive)
  (let ((buffer (get-buffer-create whisper-gt-help-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (whisper-gt--help-text))
        (goto-char (point-min)))
      (unless (derived-mode-p 'whisper-gt-help-mode)
        (whisper-gt-help-mode)))
    (pop-to-buffer buffer)))

(provide 'whisper-gt)

;;; whisper-gt.el ends here
