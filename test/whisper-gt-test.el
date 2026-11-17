;;; whisper-gt-test.el --- Tests for whisper-gt  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Run with `make test' (or `make check-ci' for both Emacs versions).
;;
;; No test needs the servers: the "does not answer" tests use port 1,
;; on which nothing listens.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper-gt)

;;;; Commands to the recording server

(ert-deftest whisper-gt-test-command-json-without-settings ()
  (should (equal (json-parse-string (whisper-gt--command-json "stop_recording")
                                    :object-type 'alist)
                 '((command . "stop_recording")))))

(ert-deftest whisper-gt-test-command-json-leaves-out-nil-settings ()
  (should (equal (json-parse-string
                  (whisper-gt--command-json
                   "start_recording"
                   '((min_chunk_duration . 1.0) (audio_input . nil)
                     (silence_threshold . 0.8)))
                  :object-type 'alist)
                 '((command . "start_recording")
                   (min_chunk_duration . 1.0)
                   (silence_threshold . 0.8)))))

;;;; Events from the recording server

(ert-deftest whisper-gt-test-event-parse-chunk-ready ()
  (let ((event (whisper-gt--event-parse
                "{\"type\": \"chunk_ready\", \"chunk_num\": 2, \"audio_file\": \"/tmp/a.wav\", \"is_final\": false, \"peak\": 0.5, \"speech\": true, \"device\": null}")))
    (should (equal (plist-get event :type) "chunk_ready"))
    (should (equal (plist-get event :chunk_num) 2))
    (should (equal (plist-get event :audio_file) "/tmp/a.wav"))
    (should (null (plist-get event :is_final)))
    (should (eq (plist-get event :speech) t))
    (should (null (plist-get event :device)))))

(ert-deftest whisper-gt-test-event-receive-calls-each-function ()
  (let* ((received '())
         (whisper-gt-event-functions
          (list (lambda (event) (push (plist-get event :type) received))
                (lambda (event) (push (plist-get event :chunk_num) received)))))
    (whisper-gt--event-receive "{\"type\": \"chunk_ready\", \"chunk_num\": 7}")
    (should (equal received '(7 "chunk_ready")))))

(ert-deftest whisper-gt-test-event-receive-ignores-text-that-is-not-json ()
  (let* ((called nil)
         (whisper-gt-event-functions (list (lambda (_event) (setq called t)))))
    (whisper-gt--event-receive "not json")
    (should-not called)))

(ert-deftest whisper-gt-test-event-log-appends-a-line ()
  (let ((whisper-gt-log-buffer " *whisper-gt test log*"))
    (unwind-protect
        (progn
          (whisper-gt-event-log '(:type "status" :recording nil))
          (with-current-buffer whisper-gt-log-buffer
            (should (string-match-p "(:type \"status\" :recording nil)\n\\'"
                                    (buffer-string)))))
      (kill-buffer whisper-gt-log-buffer))))

;;;; The transcription server

(ert-deftest whisper-gt-test-curl-arguments ()
  (let ((whisper-gt-transcriber-url "http://127.0.0.1:8080/inference"))
    (should (equal (whisper-gt--curl-arguments "/tmp/a.wav" nil nil)
                   '("--silent" "--show-error" "--fail-with-body"
                     "--form" "file=@/tmp/a.wav"
                     "--form" "response_format=text"
                     "--form" "translate=false"
                     "http://127.0.0.1:8080/inference")))
    (should (equal (whisper-gt--curl-arguments "/tmp/a.wav" "ja" t)
                   '("--silent" "--show-error" "--fail-with-body"
                     "--form" "file=@/tmp/a.wav"
                     "--form" "response_format=text"
                     "--form" "translate=true"
                     "--form" "language=ja"
                     "http://127.0.0.1:8080/inference")))))

(ert-deftest whisper-gt-test-transcription-result ()
  (let ((whisper-gt-transcriber-url "http://127.0.0.1:8080/inference"))
    (should (equal (whisper-gt--transcription-result 0 "  Hello there.\n")
                   '("Hello there." . nil)))
    ;; The raw text keeps whisper.cpp's lines.
    (should (equal (whisper-gt--transcription-result 0 " Alpha 1\n Bravo 2\n")
                   '("Alpha 1\n Bravo 2" . nil)))
    (should (equal (whisper-gt--transcription-result 7 "")
                   '(nil . "the transcription server at http://127.0.0.1:8080/inference does not answer")))
    (should (string-prefix-p "curl exited with 22"
                             (cdr (whisper-gt--transcription-result 22 "bad request\n"))))
    (should (string-prefix-p "the transcription server reported"
                             (cdr (whisper-gt--transcription-result
                                   0 "{\"error\": \"failed to read audio\"}"))))))

(ert-deftest whisper-gt-test-clean-text ()
  "Leading spaces after line feeds go; the line feeds stay."
  (should (equal (whisper-gt-clean-text " Alpha 1\n Bravo 2\n\n \t Charlie 3\n")
                 "Alpha 1\nBravo 2\nCharlie 3"))
  (should (equal (whisper-gt-clean-text "  One line. ") "One line."))
  (should (equal (whisper-gt-clean-text "Inner  spaces stay.") "Inner  spaces stay.")))

(ert-deftest whisper-gt-test-dictation-cleans-each-chunk ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (whisper-gt-test--chunk "/c1.wav" t)
      (whisper-gt-test--answer callbacks "/c1.wav" "Alpha 1\n Bravo 2")
      (should (equal (buffer-string) "Alpha 1\nBravo 2")))))

(ert-deftest whisper-gt-test-transcribe-file-refuses-a-missing-file ()
  (should-error (whisper-gt-transcribe-file "/nonexistent/a.wav" #'ignore)
                :type 'user-error))

(ert-deftest whisper-gt-test-transcribe-file-reports-a-server-that-does-not-answer ()
  (let* ((whisper-gt-transcriber-url "http://127.0.0.1:1/inference")
         (file (make-temp-file "whisper-gt-test" nil ".wav" "not audio"))
         (result nil)
         (process (whisper-gt-transcribe-file
                   file (lambda (text error) (setq result (list text error))))))
    (unwind-protect
        (progn
          (with-timeout (10 (ert-fail "curl did not finish"))
            (while (or (process-live-p process) (null result))
              (accept-process-output process 0.1)))
          (should (null (car result)))
          (should (string-match-p "does not answer" (cadr result))))
      (delete-file file))))

;;;; Dictation

(ert-deftest whisper-gt-test-ready-texts ()
  (should (equal (whisper-gt--ready-texts
                  1 '((3 . "c") (1 . "a") (2 . nil) (5 . "e")))
                 '(("a" "c") . 4)))
  (should (equal (whisper-gt--ready-texts 2 '((1 . "a"))) '(nil . 2)))
  (should (equal (whisper-gt--ready-texts 1 '((1 . ""))) '(nil . 2))))

(ert-deftest whisper-gt-test-plist-with-copies ()
  (let* ((original (list :a 1 :b 2))
         (changed (whisper-gt--plist-with original :b 3 :c 4)))
    (should (equal original '(:a 1 :b 2)))
    (should (equal (plist-get changed :b) 3))
    (should (equal (plist-get changed :c) 4))))

(defmacro whisper-gt-test-with-servers (&rest body)
  "Run BODY with the servers replaced by stubs.
In BODY, `callbacks' is an alist (AUDIO-FILE . CALLBACK) of the
transcriptions requested, most recent first, and `stops' counts the
stop_recording commands sent.  No transcription answers until BODY
calls its callback."
  (declare (indent 0) (debug t))
  `(let ((callbacks '())
         (stops 0)
         (whisper-gt--dictation nil)
         (whisper-gt-event-functions '()))
     (cl-letf (((symbol-function 'whisper-gt-connect) #'ignore)
               ((symbol-function 'whisper-gt-recording-start) #'ignore)
               ((symbol-function 'whisper-gt-recording-stop)
                (lambda () (setq stops (1+ stops))))
               ((symbol-function 'whisper-gt-transcribe-file)
                (lambda (file callback &rest _)
                  (push (cons file callback) callbacks)
                  nil)))
       ,@body)))

(defun whisper-gt-test--chunk (file speech)
  "Send a chunk_ready event for FILE, with SPEECH, to the hook."
  (run-hook-with-args 'whisper-gt-event-functions
                      (list :type "chunk_ready" :audio_file file :speech speech)))

(defun whisper-gt-test--answer (callbacks file text)
  "Answer the transcription of FILE in CALLBACKS with TEXT."
  (funcall (cdr (assoc file callbacks)) text nil))

(ert-deftest whisper-gt-test-dictation-inserts-in-order-where-invoked ()
  "Out-of-order results land in chunk order, at the original point.
The text goes there even after point moved, text was typed before it,
and another buffer became current."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (let ((target (current-buffer)))
        (insert "AB")
        (goto-char 2)
        (whisper-gt-transcribe)
        ;; The command returns without waiting for any transcription.
        (should (null callbacks))
        (whisper-gt-test--chunk "/c1.wav" t)
        (whisper-gt-test--chunk "/c2.wav" t)
        (whisper-gt-test--chunk "/c3.wav" nil)
        (should (equal (mapcar #'car callbacks) '("/c2.wav" "/c1.wav")))
        (whisper-gt-test--answer callbacks "/c2.wav" "two")
        (should (equal (buffer-string) "AB"))
        (goto-char (point-min))
        (insert "X")
        (with-temp-buffer
          (whisper-gt-test--answer callbacks "/c1.wav" "one"))
        (should (equal (with-current-buffer target (buffer-string))
                       "XAone twoB"))
        (run-hook-with-args 'whisper-gt-event-functions
                            '(:type "recording_stopped"))
        (should (null whisper-gt--dictation))
        (should-not (memq #'whisper-gt--dictation-event
                          whisper-gt-event-functions))))))

(ert-deftest whisper-gt-test-dictation-waits-for-the-last-result ()
  "recording_stopped before the last result: the dictation stays open."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (whisper-gt-test--chunk "/c1.wav" t)
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should whisper-gt--dictation)
      (whisper-gt-test--answer callbacks "/c1.wav" "late")
      (should (equal (buffer-string) "late"))
      (should (null whisper-gt--dictation)))))

(ert-deftest whisper-gt-test-dictation-selects-the-inserted-text ()
  "At the end, the dictated text is the active region, point at its end.
That holds even when point was moved and text typed before it."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (insert "AB")
      (goto-char 2)
      (whisper-gt-transcribe)
      (whisper-gt-test--chunk "/c1.wav" t)
      (whisper-gt-test--chunk "/c2.wav" t)
      (whisper-gt-test--answer callbacks "/c1.wav" "one")
      (whisper-gt-test--answer callbacks "/c2.wav" "two")
      (goto-char (point-min))
      (insert "X")
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (equal (buffer-string) "XAone twoB"))
      (should (= (point) 10))
      (should (= (mark) 3))
      (should mark-active)
      (should (equal (buffer-substring (region-beginning) (region-end))
                     "one two")))))

(ert-deftest whisper-gt-test-dictation-abort-leaves-the-region-alone ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (insert "AB")
      (goto-char 2)
      (whisper-gt-transcribe)
      (whisper-gt-test--chunk "/c1.wav" t)
      (whisper-gt-test--answer callbacks "/c1.wav" "one")
      (whisper-gt-transcribe-abort)
      (should (equal (buffer-string) "AoneB"))
      (should-not mark-active))))

(ert-deftest whisper-gt-test-dictation-reports-transcription-after-stop ()
  "After recording stops, Emacs says how many chunks are still transcribing."
  (whisper-gt-test-with-servers
    (let ((messages '()))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (with-temp-buffer
          (whisper-gt-transcribe)
          (whisper-gt-test--chunk "/c1.wav" t)
          (whisper-gt-test--chunk "/c2.wav" t)
          (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
          (should (equal (car messages)
                         "Whisper: recording stopped; transcribing 2 chunks..."))
          (whisper-gt-test--answer callbacks "/c1.wav" "one")
          (should (equal (car messages)
                         "Whisper: recording stopped; transcribing 1 chunk..."))
          (whisper-gt-test--answer callbacks "/c2.wav" "two")
          (should (equal (car messages) "Whisper: dictation done")))))))

(ert-deftest whisper-gt-test-dictation-toggle-stops ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (whisper-gt-transcribe)
      (should (= stops 1))
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null whisper-gt--dictation)))))

(ert-deftest whisper-gt-test-dictation-abort-discards-later-results ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (whisper-gt-test--chunk "/c1.wav" t)
      (let ((pending callbacks))
        (whisper-gt-transcribe-abort)
        (should (= stops 1))
        (should (null whisper-gt--dictation))
        (whisper-gt-test--answer pending "/c1.wav" "too late")
        (should (equal (buffer-string) ""))))))

(ert-deftest whisper-gt-test-dictation-killed-buffer-goes-to-kill-ring ()
  (whisper-gt-test-with-servers
    (let ((kill-ring '())
          (buffer (generate-new-buffer " *whisper-gt test target*")))
      (with-current-buffer buffer (whisper-gt-transcribe))
      (whisper-gt-test--chunk "/c1.wav" t)
      (kill-buffer buffer)
      (whisper-gt-test--answer callbacks "/c1.wav" "saved")
      (should (equal (car kill-ring) "saved")))))

(ert-deftest whisper-gt-test-dictation-read-only-buffer-goes-to-kill-ring ()
  (whisper-gt-test-with-servers
    (let ((kill-ring '()))
      (with-temp-buffer
        (whisper-gt-transcribe)
        (setq buffer-read-only t)
        (whisper-gt-test--chunk "/c1.wav" t)
        (whisper-gt-test--answer callbacks "/c1.wav" "kept")
        (should (equal (car kill-ring) "kept"))
        (should (equal (buffer-string) ""))))))

;;;; Connecting

(ert-deftest whisper-gt-test-connect-reports-a-server-that-does-not-answer ()
  (let ((whisper-gt-recorder-url "ws://127.0.0.1:1")
        (whisper-gt--socket nil))
    (let ((err (should-error (whisper-gt-connect) :type 'user-error)))
      (should (string-match-p "ws://127.0.0.1:1" (cadr err))))
    (should-not whisper-gt--socket)))

(provide 'whisper-gt-test)

;;; whisper-gt-test.el ends here
