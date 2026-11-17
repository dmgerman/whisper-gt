;;; whisper-gt-test.el --- Tests for whisper-gt  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Run with `make test' (or `make check-ci' for both Emacs versions).
;;
;; No test needs the servers: the "does not answer" tests use port 1,
;; on which nothing listens.

;;; Code:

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
    (should (equal (whisper-gt--transcription-result 7 "")
                   '(nil . "the transcription server at http://127.0.0.1:8080/inference does not answer")))
    (should (string-prefix-p "curl exited with 22"
                             (cdr (whisper-gt--transcription-result 22 "bad request\n"))))
    (should (string-prefix-p "the transcription server reported"
                             (cdr (whisper-gt--transcription-result
                                   0 "{\"error\": \"failed to read audio\"}"))))))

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

;;;; Connecting

(ert-deftest whisper-gt-test-connect-reports-a-server-that-does-not-answer ()
  (let ((whisper-gt-recorder-url "ws://127.0.0.1:1")
        (whisper-gt--socket nil))
    (let ((err (should-error (whisper-gt-connect) :type 'user-error)))
      (should (string-match-p "ws://127.0.0.1:1" (cadr err))))
    (should-not whisper-gt--socket)))

(provide 'whisper-gt-test)

;;; whisper-gt-test.el ends here
