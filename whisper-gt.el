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
complete_file, recording_stopped, silence_warning and error."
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
                                   (setq whisper-gt--socket nil))))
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

(defun whisper-gt--curl-arguments (file language translate)
  "Return the curl arguments that send FILE to the transcription server.
LANGUAGE is a language code such as \"ja\", \"auto\", or nil for the
server's default; TRANSLATE non-nil asks for English."
  (append (list "--silent" "--show-error" "--fail-with-body"
                "--form" (concat "file=@" file)
                "--form" "response_format=text"
                "--form" (concat "translate=" (if translate "true" "false")))
          (and language (list "--form" (concat "language=" language)))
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

(defun whisper-gt-transcribe-file (file callback &optional language translate)
  "Send the audio FILE to the transcription server; return the process.
When it has answered, call CALLBACK with two arguments: the text and
nil, or nil and a message saying what went wrong.  LANGUAGE and
TRANSLATE are as in `whisper-gt--curl-arguments'.  Emacs does not
wait for the answer."
  (unless (file-readable-p file)
    (user-error "Whisper: cannot read the audio file %s" file))
  (let ((buffer (generate-new-buffer " *whisper-gt transcribe*")))
    (make-process
     :name "whisper-gt-transcribe"
     :buffer buffer
     :command (cons whisper-gt-curl-program
                    (whisper-gt--curl-arguments file language translate))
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

(provide 'whisper-gt)

;;; whisper-gt.el ends here
