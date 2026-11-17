;;; whisper-gt-live-test.el --- Tests against a real recording server  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; These tests start their own instance of the recording server,
;; whisper_stream.py, with --test-file (audio read from a WAV file in
;; real time instead of the microphone) and --port 0, so they touch
;; neither the server launchd runs nor the microphone.
;;
;; They are opt-in, because they need the server and a Python with its
;; dependencies, and take about half a minute.  Name both explicitly:
;;
;;   WHISPER_GT_STREAM_PYTHON=/path/to/python3 \
;;   WHISPER_GT_STREAM_SCRIPT=/path/to/whisper_stream.py \
;;     make test-live
;;
;; Without both variables every test is skipped.  The dictation test
;; also transcribes, and runs only when WHISPER_GT_TRANSCRIBER_URL names
;; a running whisper.cpp server's /inference.  The fixture is made
;; by make-pause-fixture.py with macOS `say' and `afconvert'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper-gt)

(defconst whisper-gt-live--python (getenv "WHISPER_GT_STREAM_PYTHON")
  "The Python that runs the recording server, or nil.")

(defconst whisper-gt-live--script (getenv "WHISPER_GT_STREAM_SCRIPT")
  "The recording server's whisper_stream.py, or nil.")

(defconst whisper-gt-live--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defun whisper-gt-live--enabled-p ()
  "Return non-nil when both environment variables name existing files."
  (and whisper-gt-live--python whisper-gt-live--script
       (file-executable-p whisper-gt-live--python)
       (file-readable-p whisper-gt-live--script)))

(defun whisper-gt-live--fixture (directory pause &optional phrases)
  "Write a fixture of PHRASES separated by PAUSE seconds into DIRECTORY.
Without PHRASES, two sentences are spoken.  Return (FILE . DURATION)."
  (let ((file (expand-file-name (format "pause-%s.wav" pause) directory)))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "python3" nil t nil "-I"
                            (expand-file-name "make-pause-fixture.py"
                                              whisper-gt-live--directory)
                            file (number-to-string pause) phrases))
        (error "Could not make the fixture: %s" (buffer-string)))
      (cons file (string-to-number (buffer-string))))))

(defun whisper-gt-live--server-start (test-file output-dir)
  "Start a recording server reading TEST-FILE; return (PROCESS . PORT)."
  (let* ((buffer (generate-new-buffer " *whisper-gt live server*"))
         (process (make-process
                   :name "whisper-gt-live-server" :buffer buffer :noquery t
                   :command (list whisper-gt-live--python whisper-gt-live--script
                                  "--port" "0" "--test-file" test-file
                                  "--output-dir" output-dir)))
         (port (with-timeout (120 (kill-process process)
                                  (error "The server did not start: %s"
                                         (with-current-buffer buffer (buffer-string))))
                 (catch 'port
                   (while t
                     (accept-process-output process 0.2)
                     (with-current-buffer buffer
                       (goto-char (point-min))
                       (when (re-search-forward "\"port\": \\([0-9]+\\)" nil t)
                         (throw 'port (string-to-number (match-string 1))))))))))
    (cons process port)))

(defun whisper-gt-live--speech-chunks (pause silence-threshold
                                             &optional phrases min-chunk)
  "Record a fixture of PHRASES with PAUSE-second pauses, with SILENCE-THRESHOLD.
MIN-CHUNK is the min_chunk_duration sent (default 1.0).  Return the
number of chunk_ready events whose chunk contains speech."
  (let* ((directory (make-temp-file "whisper-gt-live" t))
         (fixture (whisper-gt-live--fixture directory pause phrases))
         (server (whisper-gt-live--server-start (car fixture) directory))
         (events '())
         (whisper-gt-recorder-url (format "ws://127.0.0.1:%d" (cdr server)))
         (whisper-gt--socket nil)
         (whisper-gt-event-functions (list (lambda (event) (push event events)))))
    (unwind-protect
        (progn
          (whisper-gt-connect)
          (whisper-gt-recording-start `((silence_threshold . ,silence-threshold)
                                        (min_chunk_duration . ,(or min-chunk 1.0))))
          ;; The file plays in real time; give it its length and a margin.
          (let ((end (+ (float-time) (cdr fixture) 2.0)))
            (while (< (float-time) end)
              (accept-process-output nil 0.1)))
          (whisper-gt-recording-stop)
          (with-timeout (20 (error "No recording_stopped event"))
            (while (not (seq-find (lambda (e) (equal (plist-get e :type) "recording_stopped"))
                                  events))
              (accept-process-output nil 0.1)))
          (seq-count (lambda (e) (and (equal (plist-get e :type) "chunk_ready")
                                      (plist-get e :speech)))
                     events))
      (whisper-gt-disconnect)
      (delete-process (car server))
      (delete-directory directory t))))

(ert-deftest whisper-gt-live-test-pause-longer-than-threshold-cuts ()
  "A 5 s pause with silence_threshold 2.0 gives two chunks with speech.
The server starts its silence timer after about 1 s of silence, so the
cut needs about 3 s."
  (skip-unless (whisper-gt-live--enabled-p))
  (should (= (whisper-gt-live--speech-chunks 5 2.0) 2)))

(ert-deftest whisper-gt-live-test-pause-shorter-than-threshold-does-not-cut ()
  "A 5 s pause with silence_threshold 6.0 gives one chunk with speech."
  (skip-unless (whisper-gt-live--enabled-p))
  (should (= (whisper-gt-live--speech-chunks 5 6.0) 1)))

(defconst whisper-gt-live--phrases
  '("Alpha one." "Bravo two." "Charlie three." "Delta four.")
  "Four short phrases; with 2 s pauses the fixture is about 10 s long.")

(ert-deftest whisper-gt-live-test-several-chunks ()
  "Four phrases with three 2 s pauses give four chunks with speech.
silence_threshold 0.5: a cut needs about 1.5 s of pause."
  (skip-unless (whisper-gt-live--enabled-p))
  (should (= (whisper-gt-live--speech-chunks 2 0.5 whisper-gt-live--phrases 0.5)
             4)))

(defconst whisper-gt-live--transcriber (getenv "WHISPER_GT_TRANSCRIBER_URL")
  "The whisper.cpp /inference address for the dictation test, or nil.")

(defun whisper-gt-live--dictate (settings &optional command)
  "Dictate the four-phrase fixture with segment SETTINGS; return the buffer text.
COMMAND is the dictation command, `whisper-gt-transcribe' by default.
Also check that the inserted text is the active region, point at its end."
  (let* ((directory (make-temp-file "whisper-gt-live" t))
         (fixture (whisper-gt-live--fixture directory 2 whisper-gt-live--phrases))
         (server (whisper-gt-live--server-start (car fixture) directory))
         (whisper-gt-recorder-url (format "ws://127.0.0.1:%d" (cdr server)))
         (whisper-gt-transcriber-url whisper-gt-live--transcriber)
         (whisper-gt--socket nil)
         (whisper-gt--dictation nil)
         (whisper-gt-event-functions '())
         (start (symbol-function 'whisper-gt-recording-start)))
    (unwind-protect
        (with-temp-buffer
          ;; Until the segment settings are options (emacs-0a8.4), send
          ;; them by wrapping the start command.
          (cl-letf (((symbol-function 'whisper-gt-recording-start)
                     (lambda (&optional sent) (funcall start (append sent settings)))))
            (funcall (or command #'whisper-gt-transcribe)))
          ;; The end of the test file ends the recording, as stopping it
          ;; would, so the dictation finishes by itself.
          (with-timeout ((+ (cdr fixture) 60)
                         (error "The dictation did not finish: %S" whisper-gt--dictation))
            (while whisper-gt--dictation
              (accept-process-output nil 0.1)))
          (message "dictated: %S" (buffer-string))
          (should mark-active)
          (should (= (point) (point-max)))
          (buffer-string))
      (whisper-gt-disconnect)
      (delete-process (car server))
      (delete-directory directory t))))

(defun whisper-gt-live--check-phrases (text)
  "Check that TEXT has the four phrases once each, in order, cleaned."
  ;; Whisper may write the numbers as digits, or "two" as "too".
  (should (string-match-p "alpha.*bravo.*charlie.*delta" (downcase (string-replace "\n" " " text))))
  (should (= 1 (with-temp-buffer (insert text) (how-many "alpha" (point-min) (point-max)))))
  (should-not (string-match-p "\\`[ \t]\\|\n[ \t]" text)))

(ert-deftest whisper-gt-live-test-dictation-of-several-chunks ()
  "A dictation cut into four chunks inserts the four phrases, in order.
Needs WHISPER_GT_TRANSCRIBER_URL as well: a running whisper.cpp server."
  (skip-unless (and (whisper-gt-live--enabled-p) whisper-gt-live--transcriber))
  (whisper-gt-live--check-phrases
   (whisper-gt-live--dictate '((silence_threshold . 0.5) (min_chunk_duration . 0.5)))))

(ert-deftest whisper-gt-live-test-dictation-of-one-chunk-is-cleaned ()
  "Without cuts, whisper.cpp returns the phrases on several lines.
The lines stay, without the space whisper.cpp puts at their start."
  (skip-unless (and (whisper-gt-live--enabled-p) whisper-gt-live--transcriber))
  (whisper-gt-live--check-phrases
   (whisper-gt-live--dictate '((silence_threshold . 20.0) (min_chunk_duration . 0.5)))))

(ert-deftest whisper-gt-live-test-timestamped-dictation ()
  "A timestamped dictation writes one [C ...] heading per stretch of speech.
With drop_silence and silence_threshold 0.5, each of the four phrases is a
chunk; its times count from the start of the recording, so they increase."
  (skip-unless (and (whisper-gt-live--enabled-p) whisper-gt-live--transcriber))
  (let* ((text (whisper-gt-live--dictate '((silence_threshold . 0.5))
                                         #'whisper-gt-transcribe-timestamped))
         (headings (let ((case-fold-search nil) (found '()) (start 0))
                     (while (string-match "^\\[C \\([0-9][0-9]\\):\\([0-9][0-9]\\) [0-9:]+\\]$"
                                          text start)
                       (push (+ (* 60 (string-to-number (match-string 1 text)))
                                (string-to-number (match-string 2 text)))
                             found)
                       (setq start (match-end 0)))
                     (nreverse found))))
    (should (= (length headings) 4))
    (should (equal headings (sort (copy-sequence headings) #'<)))
    (should (string-match-p "^\\[[0-9:]+ [0-9:]+\\] Alpha" text))
    (should (string-match-p "^\\[[0-9:]+ [0-9:]+\\] Delta" text))))

(ert-deftest whisper-gt-live-test-processor-test ()
  "The processor test shows one message per phrase, while Emacs keeps running."
  (skip-unless (and (whisper-gt-live--enabled-p) whisper-gt-live--transcriber))
  (let* ((directory (make-temp-file "whisper-gt-live" t))
         (fixture (whisper-gt-live--fixture directory 2 whisper-gt-live--phrases))
         (server (whisper-gt-live--server-start (car fixture) directory))
         (whisper-gt-recorder-url (format "ws://127.0.0.1:%d" (cdr server)))
         (whisper-gt-transcriber-url whisper-gt-live--transcriber)
         (whisper-gt--socket nil)
         (whisper-gt--dictation nil)
         (whisper-gt--processor-test nil)
         (whisper-gt-event-functions '())
         (shown '())
         (start (symbol-function 'whisper-gt-recording-start)))
    (unwind-protect
        (cl-letf (((symbol-function 'whisper-gt-recording-start)
                   (lambda (&optional sent)
                     (funcall start (append sent '((silence_threshold . 0.5))))))
                  ((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (apply #'format-message format args) shown))))
          (whisper-gt-processor-test)
          ;; The end of the test file stops the recording.
          (with-timeout ((+ (cdr fixture) 60) (error "The processor test did not stop"))
            (while whisper-gt--processor-test
              (accept-process-output nil 0.1)))
          ;; Answers can arrive after recording_stopped.
          (with-timeout (30 nil)
            (while (< (seq-count (lambda (m) (not (string-prefix-p "Whisper:" m))) shown) 4)
              (accept-process-output nil 0.1)))
          (let ((texts (reverse (seq-remove (lambda (m) (string-prefix-p "Whisper:" m)) shown))))
            (princ (format "processor test messages: %S\n" texts))
            (should (= (length texts) 4))
            (should (string-match-p "alpha.*bravo.*charlie.*delta"
                                    (downcase (string-join texts " "))))))
      (whisper-gt-disconnect)
      (delete-process (car server))
      (delete-directory directory t))))

(provide 'whisper-gt-live-test)

;;; whisper-gt-live-test.el ends here
