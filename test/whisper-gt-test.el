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

(ert-deftest whisper-gt-test-curl-arguments-with-format-and-fields ()
  (let ((whisper-gt-transcriber-url "http://127.0.0.1:8080/inference"))
    (should (equal (whisper-gt--curl-arguments "/tmp/a.wav" nil nil "verbose_json"
                                               '(("vad" . "true")))
                   '("--silent" "--show-error" "--fail-with-body"
                     "--form" "file=@/tmp/a.wav"
                     "--form" "response_format=verbose_json"
                     "--form" "translate=false"
                     "--form" "vad=true"
                     "http://127.0.0.1:8080/inference")))))

(ert-deftest whisper-gt-test-segments-parse ()
  (should (equal (whisper-gt--segments-parse
                  "{\"text\": \" a b\", \"segments\": [{\"id\": 0, \"start\": 0.07, \"end\": 3.1, \"text\": \" Alpha 1,\", \"words\": []}, {\"id\": 1, \"start\": 3.1, \"end\": 3.2, \"text\": \"  \"}, {\"id\": 2, \"start\": 3.2, \"end\": 9.49, \"text\": \" Bravo 2.\"}]}")
                 '((:start 0.07 :end 3.1 :text "Alpha 1,")
                   (:start 3.2 :end 9.49 :text "Bravo 2."))))
  (should (null (whisper-gt--segments-parse "{\"segments\": []}"))))

(ert-deftest whisper-gt-test-segments-result ()
  (should (equal (whisper-gt--segments-result 0 "{\"segments\": [{\"start\": 0, \"end\": 1, \"text\": \" x\"}]}")
                 '(((:start 0 :end 1 :text "x")) . nil)))
  (should (equal (whisper-gt--segments-result 0 "") '(nil . nil)))
  (should (string-prefix-p "the transcription server's answer is not JSON"
                           (cdr (whisper-gt--segments-result 0 "not json"))))
  (should (string-prefix-p "the transcription server reported"
                           (cdr (whisper-gt--segments-result 0 "{\"error\": \"x\"}")))))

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
  "Leading spaces after line feeds go; the line feeds, empty lines too, stay."
  (should (equal (whisper-gt-clean-text " Alpha 1\n Bravo 2\n\n \t Charlie 3\n")
                 "Alpha 1\nBravo 2\n\nCharlie 3"))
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

;;;; Layout (cases from the hs_whisper-gt Spoon's tests/js)

(defun whisper-gt-test--seg (start end text)
  "Return a segment from START to END with TEXT."
  (list :start start :end end :text text))

(ert-deftest whisper-gt-test-paragraphs-format ()
  (dolist (case
           `(("two sentences in two segments"
              (,(whisper-gt-test--seg 1.28 3.22 "And then I want to have a second chunk.")
               ,(whisper-gt-test--seg 3.22 10.05 "But it would be nice to see what I'm saying."))
              "And then I want to have a second chunk.\nBut it would be nice to see what I'm saying.")
             ("a sentence across segments, then a pause"
              (,(whisper-gt-test--seg 0 2 "It was a long") ,(whisper-gt-test--seg 2 4 "day. We went home.")
               ,(whisper-gt-test--seg 6.5 8 "Next morning, rain."))
              "It was a long day.\nWe went home.\n\nNext morning, rain.")
             ("a pause just short of the setting"
              (,(whisper-gt-test--seg 0 2 "One.") ,(whisper-gt-test--seg 3.9 5 "Two."))
              "One.\nTwo.")
             ("an unfinished sentence ends with its paragraph"
              (,(whisper-gt-test--seg 0 2 "It costs 3.5 dollars. Really")
               ,(whisper-gt-test--seg 2.5 3 "cheap") ,(whisper-gt-test--seg 6 7 "Yes."))
              "It costs 3.5 dollars.\nReally cheap\n\nYes.")
             ("quotes, and a lowercase word after an exclamation"
              (,(whisper-gt-test--seg 0 2 "He said \"stop!\" and left. Why?")
               ,(whisper-gt-test--seg 2 3 "Nobody knows..."))
              "He said \"stop!\" and left.\nWhy?\nNobody knows...")
             ("an abbreviation before a lowercase word"
              (,(whisper-gt-test--seg 0 2 "Bring fruit, e.g. apples. Then go."))
              "Bring fruit, e.g. apples.\nThen go.")
             ("Japanese, joined without spaces"
              (,(whisper-gt-test--seg 0 2 "今日は晴れです。明日は") ,(whisper-gt-test--seg 2 3 "雨でしょう。")
               ,(whisper-gt-test--seg 6 7 "はい。"))
              "今日は晴れです。\n明日は雨でしょう。\n\nはい。")
             ("nothing" () "")))
    (ert-info ((car case))
      (should (equal (whisper-gt-paragraphs-format (nth 1 case) 2.0) (nth 2 case))))))

(ert-deftest whisper-gt-test-paragraphs-format-ignores-case-fold-search ()
  "A capital after a full stop starts a sentence even with case folding on."
  (let ((case-fold-search t))
    (should (equal (whisper-gt-paragraphs-format
                    (list (whisper-gt-test--seg 0 1 "One. Two.")) 2.0)
                   "One.\nTwo."))))

(ert-deftest whisper-gt-test-time-format ()
  (should (equal (whisper-gt--time-format 0) "00:00"))
  (should (equal (whisper-gt--time-format 71.9) "01:11"))
  (should (equal (whisper-gt--time-format 3599.5) "59:59"))
  (should (equal (whisper-gt--time-format 3735) "1:02:15"))
  (should (equal (whisper-gt--time-format -2) "00:00")))

(ert-deftest whisper-gt-test-timestamped-format ()
  (should (equal (whisper-gt-timestamped-format
                  (list (whisper-gt-test--seg 0.07 4.0 "The first thing.")
                        (whisper-gt-test--seg 6.0 10.2 "The second."))
                  2.0)
                 "[C 00:02 00:12]\n[00:02 00:06] The first thing.\n[00:08 00:12] The second."))
  (should (equal (whisper-gt-timestamped-format nil 5.0) "")))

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
transcriptions requested, most recent first, `requests' an alist
(AUDIO-FILE . OTHER-ARGUMENTS) of those sent as text, and `stops'
counts the stop_recording commands sent.  No transcription answers until BODY
calls its callback."
  (declare (indent 0) (debug t))
  `(let ((callbacks '())
         (requests '())
         (stops 0)
         (whisper-gt--dictation nil)
         (whisper-gt--listener nil)
         (whisper-gt-event-functions '()))
     (cl-letf (((symbol-function 'whisper-gt-connect) #'ignore)
               ((symbol-function 'whisper-gt-connected-p) (lambda () t))
               ((symbol-function 'whisper-gt-recording-start) #'ignore)
               ((symbol-function 'whisper-gt-recording-stop)
                (lambda () (setq stops (1+ stops))))
               ((symbol-function 'whisper-gt-transcribe-segments)
                (lambda (file callback &rest _)
                  (push (cons file callback) callbacks)
                  nil))
               ((symbol-function 'whisper-gt-transcribe-file)
                (lambda (file callback &rest args)
                  (push (cons file callback) callbacks)
                  (push (cons file args) requests)
                  nil)))
       ,@body)))

(defun whisper-gt-test--chunk (file speech &optional offset)
  "Send a chunk_ready event for FILE, with SPEECH and OFFSET, to the hook."
  (run-hook-with-args 'whisper-gt-event-functions
                      (list :type "chunk_ready" :audio_file file :speech speech
                            :offset offset)))

(defun whisper-gt-test--answer (callbacks file text)
  "Answer the transcription of FILE in CALLBACKS with one segment, TEXT."
  (funcall (cdr (assoc file callbacks))
           (list (list :start 0.0 :end 1.0 :text text)) nil))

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
                       "XAone\n\ntwoB"))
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
      (should (equal (buffer-string) "XAone\n\ntwoB"))
      (should (= (point) 11))
      (should (= (mark) 3))
      (should mark-active)
      (should (equal (buffer-substring (region-beginning) (region-end))
                     "one\n\ntwo")))))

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

(defun whisper-gt-test--insertion-overlays ()
  "Return the overlays in the current buffer that show a dictation."
  (seq-filter (lambda (o) (eq (overlay-get o 'face) 'whisper-gt-inserting))
              (overlays-in (point-min) (point-max))))

(ert-deftest whisper-gt-test-dictation-overlay-shows-the-inserted-text ()
  "While dictating, an overlay covers the text inserted so far and ends
with the indicator; it is removed when the dictation ends."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (insert "AB")
      (goto-char 2)
      (whisper-gt-transcribe)
      (let ((overlay (car (whisper-gt-test--insertion-overlays))))
        (should overlay)
        (should (= (overlay-start overlay) 2))
        (should (= (overlay-end overlay) 2))
        (should (equal (overlay-get overlay 'after-string) whisper-gt-insertion-indicator))
        (whisper-gt-test--chunk "/c1.wav" t)
        (whisper-gt-test--chunk "/c2.wav" t)
        (whisper-gt-test--answer callbacks "/c1.wav" "one")
        (whisper-gt-test--answer callbacks "/c2.wav" "two")
        (should (equal (buffer-substring (overlay-start overlay) (overlay-end overlay))
                       "one\n\ntwo"))
        (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
        (should (null (whisper-gt-test--insertion-overlays)))))))

(ert-deftest whisper-gt-test-dictation-abort-removes-the-overlay ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (should (whisper-gt-test--insertion-overlays))
      (whisper-gt-transcribe-abort)
      (should (null (whisper-gt-test--insertion-overlays))))))

(ert-deftest whisper-gt-test-dictation-overlay-without-indicator ()
  (let ((whisper-gt-insertion-indicator nil))
    (whisper-gt-test-with-servers
      (with-temp-buffer
        (whisper-gt-transcribe)
        (should (null (overlay-get (car (whisper-gt-test--insertion-overlays))
                                   'after-string)))
        (whisper-gt-transcribe-abort)))))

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

(ert-deftest whisper-gt-test-dictation-asks-to-drop-silence ()
  (whisper-gt-test-with-servers
    (let ((sent :none))
      (cl-letf (((symbol-function 'whisper-gt-recording-start)
                 (lambda (&optional settings) (setq sent settings))))
        (with-temp-buffer
          (let ((whisper-gt-drop-silence t) (whisper-gt-silence-threshold 1.0))
            (whisper-gt-transcribe)
            (should (equal sent '((drop_silence . t) (silence_threshold . 1.0))))
            (whisper-gt-transcribe-abort))
          (let ((whisper-gt-drop-silence nil) (whisper-gt-silence-threshold nil))
            (whisper-gt-transcribe)
            (should (null sent))
            (whisper-gt-transcribe-abort)))))))

(ert-deftest whisper-gt-test-dictation-timestamped ()
  "Each chunk is written with times counted from the start of the recording."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe-timestamped)
      (whisper-gt-test--chunk "/c1.wav" t 10.0)
      (whisper-gt-test--chunk "/c2.wav" t 75.0)
      (funcall (cdr (assoc "/c1.wav" callbacks))
               (list (whisper-gt-test--seg 0.5 2.5 "One.")) nil)
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 1.0 3.0 "Two.")
                     (whisper-gt-test--seg 3.0 4.0 "Three.")) nil)
      (should (equal (buffer-string)
                     "[C 00:10 00:12]\n[00:10 00:12] One.\n\n[C 01:16 01:19]\n[01:16 01:18] Two.\n[01:18 01:19] Three.")))))

(ert-deftest whisper-gt-test-dictation-timestamped-needs-an-offset ()
  "A chunk without an offset is reported, and adds no text."
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe-timestamped)
      (whisper-gt-test--chunk "/c1.wav" t nil)
      (should (null callbacks))
      (should (equal (buffer-string) "")))))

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

;;;; Processor test

(defmacro whisper-gt-test-with-messages (&rest body)
  "Run BODY with `message' collecting into `messages', most recent first."
  (declare (indent 0) (debug t))
  `(let ((messages '()))
     (cl-letf (((symbol-function 'message)
                (lambda (format &rest args)
                  (push (apply #'format-message format args) messages))))
       ,@body)))

(ert-deftest whisper-gt-test-processor-test-shows-each-chunk ()
  "Each chunk with speech is shown with its transcription time."
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (let ((whisper-gt-command-delete-chunks nil))
        (whisper-gt-processor-test)
        (whisper-gt-test--chunk "/c1.wav" t 1.0)
        (whisper-gt-test--chunk "/c2.wav" nil 3.0)
        (whisper-gt-test--chunk "/c3.wav" t 5.0)
        (should (equal (mapcar #'car callbacks) '("/c3.wav" "/c1.wav")))
        ;; Chunk 3 waits for chunk 1: utterances are handled in order.
        (funcall (cdr (assoc "/c3.wav" callbacks)) "next line" nil)
        (should-not (seq-find (lambda (m) (string-prefix-p "next line" m)) messages))
        (funcall (cdr (assoc "/c1.wav" callbacks)) nil "the transcription server at x does not answer")
        (should (member "Whisper: the transcription server at x does not answer" messages))
        (should (string-match-p "\\`next line (whisper [0-9.]+ s)\\'" (car messages)))))))

(ert-deftest whisper-gt-test-listener-transcribe-text-with-prompt-and-deletes ()
  "In the command state a chunk is sent as text with the prompt, then deleted."
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (let ((file (make-temp-file "whisper-gt-chunk" nil ".wav"))
            (whisper-gt-command-prompt "undo, next line")
            (whisper-gt-command-delete-chunks t)
            (handled nil))
        (cl-letf (((symbol-function 'whisper-gt-recording-start) #'ignore))
          (whisper-gt--listener-toggle "test" (lambda (result) (push result handled))))
        (run-hook-with-args 'whisper-gt-event-functions
                            (list :type "chunk_ready" :audio_file file :speech t))
        ;; language nil, translate nil, fields with the prompt
        (should (equal (cdr (assoc file requests)) '(nil nil (("prompt" . "undo, next line")))))
        (funcall (cdr (assoc file callbacks)) "undo" nil)
        (should (equal (plist-get (car handled) :text) "undo"))
        (should (numberp (plist-get (car handled) :seconds)))
        (should-not (file-exists-p file))))))

(ert-deftest whisper-gt-test-command-recording-settings ()
  (let ((whisper-gt-command-silence-threshold 0.5))
    (should (equal (json-parse-string
                    (whisper-gt--command-json "start_recording"
                                              (whisper-gt--command-recording-settings))
                    :object-type 'alist :false-object :false)
                   '((command . "start_recording") (drop_silence . t)
                     (silence_threshold . 0.5) (keep_full_recording . :false))))))

(ert-deftest whisper-gt-test-processor-test-runs-until-stopped ()
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (let ((sent :none))
        (cl-letf (((symbol-function 'whisper-gt-recording-start)
                   (lambda (&optional settings) (setq sent settings))))
          (let ((whisper-gt-command-silence-threshold 0.5))
            (whisper-gt-processor-test)))
        (should (equal sent '((drop_silence . t) (silence_threshold . 0.5)
                              (keep_full_recording . :json-false))))
        (should whisper-gt--listener)
        (should (memq #'whisper-gt--listener-event whisper-gt-event-functions))
        (whisper-gt-processor-test)
        (should (= stops 1))
        (whisper-gt-processor-test)
        (should (= stops 1))
        (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
        (should (null whisper-gt--listener))
        (should-not (memq #'whisper-gt--listener-event whisper-gt-event-functions))))))

(ert-deftest whisper-gt-test-processor-test-and-dictation-exclude-each-other ()
  (whisper-gt-test-with-servers
    (with-temp-buffer
      (whisper-gt-transcribe)
      (should-error (whisper-gt-processor-test) :type 'user-error)
      (whisper-gt-transcribe-abort)
      (whisper-gt-processor-test)
      (should-error (whisper-gt-transcribe) :type 'user-error)
      (should-error (whisper-gt-transcribe-timestamped) :type 'user-error))))

;;;; Commands

(defvar whisper-gt-test--ran nil
  "The commands run by the test command table, most recent first.")

(defmacro whisper-gt-test-with-commands (&rest body)
  "Run BODY with a test keyword list and command table."
  (declare (indent 0) (debug t))
  `(let ((whisper-gt-command-keywords '("computer" "okay"))
         (whisper-gt-commands
          (list (cons (lambda (p) (push (list 'next-line p) whisper-gt-test--ran))
                      '("next line" "down"))
                (cons (lambda (p) (push (list 'search p) whisper-gt-test--ran))
                      '("search"))
                (cons (lambda (p) (push (list 'search-buffer p) whisper-gt-test--ran))
                      '("search buffer"))
                (cons (lambda (_p) (error "Boom"))
                      '("explode"))))
         (whisper-gt--command-retry nil)
         (whisper-gt-test--ran nil))
     ;; Commands run from a timer: run them as soon as they are scheduled.
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_time _repeat function &rest args) (apply function args))))
       ,@body)))

(ert-deftest whisper-gt-test-command-parse ()
  (whisper-gt-test-with-commands
    (should (eq (plist-get (whisper-gt-command-parse "") :status) 'empty))
    (should (eq (plist-get (whisper-gt-command-parse "Hello there.") :status) 'no-keyword))
    (should (eq (plist-get (whisper-gt-command-parse "Computer.") :status) 'no-command))
    (let ((parse (whisper-gt-command-parse "Computer, next line.")))
      (should (eq (plist-get parse :status) 'command))
      (should (equal (plist-get parse :payload) ""))
      (should (= (plist-get parse :length) 2)))
    (let ((parse (whisper-gt-command-parse "Okay, search Foo Bar.")))
      (should (equal (plist-get parse :payload) "Foo Bar"))
      (should (= (plist-get parse :length) 1)))
    ;; The longest phrase wins.
    (let ((parse (whisper-gt-command-parse "computer search buffer Hello")))
      (should (= (plist-get parse :length) 2))
      (should (equal (plist-get parse :payload) "Hello")))
    (let ((parse (whisper-gt-command-parse "computer srch foo")))
      (should (eq (plist-get parse :status) 'unknown))
      (should (equal (mapcar #'cdr (plist-get parse :words)) '("srch" "foo"))))))

(ert-deftest whisper-gt-test-command-dispatch ()
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (let ((whisper-gt-command-warnings 'all))
        (whisper-gt-command-dispatch "Computer, search Foo Bar.")
        (whisper-gt-command-dispatch "OK... no keyword here")
        (should (string-prefix-p "Whisper: not a command (no keyword)" (car messages)))
        (whisper-gt-command-dispatch "okay down")
        (should (equal whisper-gt-test--ran '((next-line "") (search "Foo Bar"))))))))

(ert-deftest whisper-gt-test-command-warnings ()
  "By default only a keyword without a command understood is warned about."
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (let ((whisper-gt--listener nil))
        (let ((whisper-gt-command-warnings 'commands))
          (whisper-gt-command-dispatch "no keyword here")
          (should (null messages))
          (whisper-gt-command-dispatch "Computer.")
          (should (string-prefix-p "Whisper: a keyword without a command" (car messages)))
          (whisper-gt-command-dispatch "Computer, srch foo.")
          (should (string-prefix-p "Whisper: unknown command" (car messages))))
        (let ((whisper-gt-command-warnings nil))
          (whisper-gt-command-dispatch "no keyword here")
          (whisper-gt-command-dispatch "Computer.")
          (whisper-gt-command-dispatch "Computer, srch foo.")
          (should (= (length messages) 2)))
        (let ((whisper-gt-command-warnings 'all))
          (whisper-gt-command-dispatch "no keyword here")
          (should (string-prefix-p "Whisper: not a command (no keyword)" (car messages))))))))

(ert-deftest whisper-gt-test-command-warnings-default ()
  (should (eq (default-value 'whisper-gt-command-warnings) 'commands)))

(ert-deftest whisper-gt-test-listen-commands-prefix-warns-about-all ()
  "With a prefix argument the listener warns about all; without, as the option."
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-commands
      (whisper-gt-test-with-messages
        (let ((whisper-gt-command-warnings nil))
          (whisper-gt-listen-commands t)
          (should (eq (plist-get whisper-gt--listener :warnings) 'all))
          (whisper-gt-command-dispatch "no keyword here")
          (should (string-prefix-p "Whisper: not a command" (car messages)))
          (whisper-gt-listen-commands)
          (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
          (should (null whisper-gt--listener))
          (whisper-gt-listen-commands)
          (should (null (plist-get whisper-gt--listener :warnings)))
          (let ((before (length messages)))
            (whisper-gt-command-dispatch "Computer, srch foo.")
            (should (= (length messages) before)))
          (whisper-gt-listen-commands)
          (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped")))))))

(ert-deftest whisper-gt-test-command-retry-uses-the-unrecognized-words ()
  "An unknown command's words go to the next command said without a payload."
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (whisper-gt-command-dispatch "Computer, srch foo.")
      ;; The warning shows the whole text, as Whisper wrote it.
      (should (string-prefix-p "Whisper: unknown command: Computer, srch foo. (" (car messages)))
      (should (null whisper-gt-test--ran))
      (whisper-gt-command-dispatch "Computer, search.")
      (should (equal (car whisper-gt-test--ran) '(search "foo")))
      ;; Used once.
      (whisper-gt-command-dispatch "Computer, search.")
      (should (equal (car whisper-gt-test--ran) '(search ""))))))

(ert-deftest whisper-gt-test-command-retry-strips-the-phrase-length ()
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (whisper-gt-command-dispatch "computer serch bufer Hello world")
      (whisper-gt-command-dispatch "computer search buffer")
      (should (equal (car whisper-gt-test--ran) '(search-buffer "Hello world"))))))

(ert-deftest whisper-gt-test-command-retry-not-used-with-a-payload ()
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (whisper-gt-command-dispatch "computer srch foo")
      (whisper-gt-command-dispatch "computer search bar")
      (should (equal (car whisper-gt-test--ran) '(search "bar")))
      (should (null whisper-gt--command-retry)))))

(ert-deftest whisper-gt-test-command-runs-from-a-timer ()
  "The command is scheduled, not called inside the dispatch."
  (let ((whisper-gt-command-keywords '("emacs"))
        (whisper-gt-commands (list (cons #'ignore '("message"))))
        (whisper-gt--command-retry nil)
        (scheduled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (time repeat function &rest args)
                 (setq scheduled (list time repeat function args)))))
      (whisper-gt-command-dispatch "Emacs, message hi.")
      (should (equal scheduled (list 0 nil #'whisper-gt--command-run '(ignore "hi")))))))

(ert-deftest whisper-gt-test-command-failure-is-reported ()
  (whisper-gt-test-with-commands
    (whisper-gt-test-with-messages
      (whisper-gt-command-dispatch "computer explode")
      (should (string-match-p "failed: Boom" (car messages))))))

(ert-deftest whisper-gt-test-listen-commands-dispatches-each-utterance ()
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-commands
      (whisper-gt-test-with-messages
        (let ((whisper-gt-command-delete-chunks nil))
          (whisper-gt-listen-commands)
          (should (equal (plist-get whisper-gt--listener :name) "command listener"))
          (should-error (whisper-gt-processor-test) :type 'user-error)
          (whisper-gt-test--chunk "/c1.wav" t 1.0)
          (funcall (cdr (assoc "/c1.wav" callbacks)) "Computer, next line." nil)
          (should (equal whisper-gt-test--ran '((next-line ""))))
          (whisper-gt-listen-commands)
          (should (= stops 1))
          (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
          (should (null whisper-gt--listener)))))))

;;;; The listen command

(ert-deftest whisper-gt-test-ready-results ()
  (should (equal (whisper-gt--ready-results 1 '((3 . c) (1 . a) (2 . nil) (5 . e)))
                 '((a c) . 4))))

(ert-deftest whisper-gt-test-keyword-phrase-p ()
  (let ((whisper-gt-command-keywords '("emacs" "emax")))
    (should (whisper-gt--keyword-phrase-p "Emacs, stop." '("stop")))
    (should (whisper-gt--keyword-phrase-p "EMAX stop!" '("stop")))
    (should-not (whisper-gt--keyword-phrase-p "Stop." '("stop")))
    (should-not (whisper-gt--keyword-phrase-p "Emacs, stop the music." '("stop")))
    (should (whisper-gt--keyword-phrase-p "Emacs, listen." '("listen")))))

(ert-deftest whisper-gt-test-dictation-join ()
  (should (equal (whisper-gt--dictation-join nil) ""))
  (should (equal (whisper-gt--dictation-join "It was late.") "\n"))
  (should (equal (whisper-gt--dictation-join "He said \"go!\"") "\n"))
  (should (equal (whisper-gt--dictation-join "It was a long") " ")))

(defmacro whisper-gt-test-with-listener (&rest body)
  "Run BODY with the command listener started on stubbed servers."
  (declare (indent 0) (debug t))
  `(whisper-gt-test-with-servers
     (whisper-gt-test-with-commands
       (whisper-gt-test-with-messages
         (let ((whisper-gt-command-keywords '("emacs"))
               (whisper-gt-command-delete-chunks nil)
               (whisper-gt-listen-phrases '("listen"))
               (whisper-gt-stop-phrases '("stop")))
           (whisper-gt-listen-commands)
           ,@body)))))

(ert-deftest whisper-gt-test-listen-dictates-until-stop ()
  "Emacs listen starts inserting at point; Emacs stop ends it, not inserted."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (insert "Before. ")
      (whisper-gt-test--chunk "/c1.wav" t)
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, listen." nil)
      (should (eq (plist-get whisper-gt--listener :state) 'dictating))
      ;; While dictating, chunks are sent for segments.
      (whisper-gt-test--chunk "/c2.wav" t)
      (whisper-gt-test--chunk "/c3.wav" t)
      (whisper-gt-test--chunk "/c4.wav" t)
      (should (null (assoc "/c2.wav" requests)))
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "It was a long")) nil)
      (funcall (cdr (assoc "/c3.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "day. We went home.")) nil)
      (funcall (cdr (assoc "/c4.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Emacs, stop.")) nil)
      (should (eq (plist-get whisper-gt--listener :state) 'command))
      (should (equal (buffer-string) "Before. It was a long day.\nWe went home."))
      (should mark-active)
      (should (equal (buffer-substring (region-beginning) (region-end))
                     "It was a long day.\nWe went home."))
      ;; Back in the command state: commands run again.
      (whisper-gt-test--chunk "/c5.wav" t)
      (funcall (cdr (assoc "/c5.wav" callbacks)) "Emacs, down." nil)
      (should (equal whisper-gt-test--ran '((next-line "")))))))

(ert-deftest whisper-gt-test-listen-order-decides-the-state ()
  "A chunk after listen that is transcribed first is still dictated."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (whisper-gt-test--chunk "/c1.wav" t)
      (whisper-gt-test--chunk "/c2.wav" t)
      ;; Chunk 2 was sent while in the command state, so as text.
      (funcall (cdr (assoc "/c2.wav" callbacks)) "Emacs, down. Hello there." nil)
      (should (null whisper-gt-test--ran))
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, listen." nil)
      (should (null whisper-gt-test--ran))
      (should (equal (buffer-string) "Emacs, down.\nHello there.")))))

(ert-deftest whisper-gt-test-listener-stop-ends-the-dictation ()
  "Stopping the listener while dictating ends the dictation."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (whisper-gt-test--chunk "/c1.wav" t)
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, listen." nil)
      (whisper-gt-test--chunk "/c2.wav" t)
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Some text.")) nil)
      (should (equal (string-trim (whisper-gt--mode-line-indicator))
                     (string-trim whisper-gt-mode-line-dictating)))
      (whisper-gt-listen-commands)
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null whisper-gt--listener))
      (should (equal (buffer-string) "Some text."))
      (should mark-active))))

(ert-deftest whisper-gt-test-listener-stop-goes-to-stopping ()
  "Stopping the listener ends the dictation at once, then ignores the rest:
chunks still transcribing, and the last chunk, are neither inserted nor run."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (whisper-gt-test--chunk "/c1.wav" t)
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, listen." nil)
      (whisper-gt-test--chunk "/c2.wav" t)
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Some text.")) nil)
      (whisper-gt-test--chunk "/c3.wav" t)
      (whisper-gt-listen-commands)
      ;; The dictation ends before the recording does.
      (should (eq (plist-get whisper-gt--listener :state) 'stopping))
      (should (null (whisper-gt-test--insertion-overlays)))
      (should mark-active)
      (should-error (whisper-gt-listen-start-dictating) :type 'user-error)
      (funcall (cdr (assoc "/c3.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "More text.")) nil)
      (whisper-gt-test--chunk "/c4.wav" t)
      ;; Chunk 4, the last, is sent for text: the listener is no longer dictating.
      (funcall (cdr (assoc "/c4.wav" callbacks)) "Emacs, down." nil)
      (should (equal (buffer-string) "Some text."))
      (should (null whisper-gt-test--ran))
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null whisper-gt--listener)))))

(ert-deftest whisper-gt-test-listener-stop-ignores-unhandled-commands ()
  "A command still transcribing when the listener stops does not run."
  (whisper-gt-test-with-listener
    (whisper-gt-test--chunk "/c1.wav" t)
    (whisper-gt-listen-commands)
    (should (eq (plist-get whisper-gt--listener :state) 'stopping))
    (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, down." nil)
    (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
    (should (null whisper-gt-test--ran))
    (should (null whisper-gt--listener))))

(ert-deftest whisper-gt-test-listen-state-switched-by-hand ()
  "The state commands start and stop dictating; chunks not yet handled are dropped."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (whisper-gt-test--chunk "/c1.wav" t)
      (whisper-gt-listen-start-dictating)
      (should (eq (plist-get whisper-gt--listener :state) 'dictating))
      ;; Chunk 1 was said before the switch: dropped, not inserted.
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Noise." nil)
      (whisper-gt-test--chunk "/c2.wav" t)
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Some text.")) nil)
      (whisper-gt-test--chunk "/c3.wav" t)
      (whisper-gt-listen-stop-dictating)
      (should (eq (plist-get whisper-gt--listener :state) 'command))
      (should (equal (buffer-string) "Some text."))
      (should mark-active)
      ;; Chunk 3 was said before the switch: neither inserted nor run.
      (funcall (cdr (assoc "/c3.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Emacs, down.")) nil)
      (should (equal (buffer-string) "Some text."))
      (should (null whisper-gt-test--ran))
      ;; Later chunks are commands again.
      (whisper-gt-test--chunk "/c4.wav" t)
      (funcall (cdr (assoc "/c4.wav" callbacks)) "Emacs, down." nil)
      (should (equal whisper-gt-test--ran '((next-line ""))))
      ;; Stopping still finishes once every chunk is handled.
      (whisper-gt-listen-commands)
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null whisper-gt--listener)))))

(ert-deftest whisper-gt-test-listen-overlay-while-dictating ()
  "The listener's dictation has the overlay from listen until stop."
  (whisper-gt-test-with-listener
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (whisper-gt-test--chunk "/c1.wav" t)
      (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, listen." nil)
      (should (whisper-gt-test--insertion-overlays))
      (whisper-gt-test--chunk "/c2.wav" t)
      (funcall (cdr (assoc "/c2.wav" callbacks))
               (list (whisper-gt-test--seg 0 1 "Some text.")) nil)
      (let ((overlay (car (whisper-gt-test--insertion-overlays))))
        (should (equal (buffer-substring (overlay-start overlay) (overlay-end overlay))
                       "Some text.")))
      (whisper-gt-listen-stop-dictating)
      (should (null (whisper-gt-test--insertion-overlays)))
      ;; Stopping the listener while dictating removes it too.
      (whisper-gt-listen-start-dictating)
      (should (whisper-gt-test--insertion-overlays))
      (whisper-gt-listen-commands)
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null (whisper-gt-test--insertion-overlays))))))

(ert-deftest whisper-gt-test-listen-state-commands-need-the-listener ()
  (let ((whisper-gt--listener nil))
    (should-error (whisper-gt-listen-start-dictating) :type 'user-error)
    (should-error (whisper-gt-listen-stop-dictating) :type 'user-error))
  (let ((whisper-gt--listener (list :handler #'ignore)))
    (should-error (whisper-gt-listen-stop-dictating) :type 'user-error)))

;;;; Lost connection and reset

(ert-deftest whisper-gt-test-listener-ends-when-the-connection-closes ()
  "A stopping listener whose connection closes finishes: no
recording_stopped will come."
  (whisper-gt-test-with-listener
    (whisper-gt-listen-commands)
    (should (eq (plist-get whisper-gt--listener :state) 'stopping))
    (run-hook-with-args 'whisper-gt-event-functions '(:type "connection_closed"))
    (should (null whisper-gt--listener))
    (should (seq-find (lambda (m) (string-search "connection to the recording server closed" m))
                      messages))))

(ert-deftest whisper-gt-test-dictation-ends-when-the-connection-closes ()
  "The chunks already announced are still inserted, then the dictation ends."
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (with-temp-buffer
        (whisper-gt-transcribe)
        (whisper-gt-test--chunk "/c1.wav" t)
        (run-hook-with-args 'whisper-gt-event-functions '(:type "connection_closed"))
        (should whisper-gt--dictation)
        (whisper-gt-test--answer callbacks "/c1.wav" "one")
        (should (null whisper-gt--dictation))
        (should (equal (buffer-string) "one"))))))

(ert-deftest whisper-gt-test-stop-without-a-connection ()
  "Stopping while disconnected ends the listener at once, sending nothing."
  (whisper-gt-test-with-listener
    (cl-letf (((symbol-function 'whisper-gt-connected-p) #'ignore))
      (whisper-gt-listen-commands))
    (should (= stops 0))
    (should (null whisper-gt--listener))))

(ert-deftest whisper-gt-test-reset ()
  "Reset ends the listener, stops the recording, disconnects and stops
the transcription processes, whose sentinels are not run."
  (whisper-gt-test-with-listener
    (let* ((disconnected 0)
           (process (make-process :name "whisper-gt-transcribe" :command '("sleep" "30")
                                  :buffer (generate-new-buffer " *whisper-gt-test*")
                                  :sentinel (lambda (&rest _) (error "Sentinel ran"))))
           (buffer (process-buffer process)))
      (cl-letf (((symbol-function 'whisper-gt-disconnect)
                 (lambda () (setq disconnected (1+ disconnected)))))
        (whisper-gt-reset))
      (should (null whisper-gt--listener))
      (should (null whisper-gt--dictation))
      (should (= stops 1))
      (should (= disconnected 1))
      (should-not (process-live-p process))
      (should-not (buffer-live-p buffer))
      (should (equal (car messages) "Whisper: reset")))))

(ert-deftest whisper-gt-test-reset-a-dictation ()
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (cl-letf (((symbol-function 'whisper-gt-disconnect) #'ignore))
        (with-temp-buffer
          (whisper-gt-transcribe)
          (whisper-gt-reset)
          (should (null whisper-gt--dictation))
          (should (null (whisper-gt-test--insertion-overlays))))))))

;;;; Command functions

(ert-deftest whisper-gt-test-command-front ()
  (let ((focused nil))
    (cl-letf (((symbol-function 'select-frame-set-input-focus)
               (lambda (frame &rest _) (push frame focused))))
      (whisper-gt-command-front "ignored")
      (should (equal focused (list (selected-frame)))))))

(ert-deftest whisper-gt-test-command-ctrl-c-ctrl-c ()
  "Runs what C-c C-c runs in the selected window's buffer."
  (let ((ran nil))
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let ((map (make-sparse-keymap)))
          (define-key map (kbd "C-c C-c") (lambda () (interactive) (push (buffer-name) ran)))
          (use-local-map map))
        (with-temp-buffer
          ;; The current buffer is another one, as in a timer.
          (whisper-gt-command-ctrl-c-ctrl-c ""))
        (should (equal ran (list (buffer-name))))))))

(ert-deftest whisper-gt-test-command-ctrl-c-ctrl-c-unbound ()
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (use-local-map (make-sparse-keymap))
      (whisper-gt-test-with-messages
        (cl-letf (((symbol-function 'key-binding) (lambda (&rest _) nil)))
          (whisper-gt-command-ctrl-c-ctrl-c ""))
        (should (string-prefix-p "Whisper: C-c C-c runs no command" (car messages)))))))

(ert-deftest whisper-gt-test-command-count ()
  (should (= (whisper-gt-command-count "") 1))
  (should (= (whisper-gt-command-count "3") 3))
  (should (= (whisper-gt-command-count "12.") 12))
  (should (= (whisper-gt-command-count "Three.") 3))
  (should (= (whisper-gt-command-count "twenty") 20))
  (should (= (whisper-gt-command-count "to") 2))
  (should (= (whisper-gt-command-count "too") 2))
  (should (= (whisper-gt-command-count "for") 4))
  (should (= (whisper-gt-command-count "0") 1))
  (should (= (whisper-gt-command-count "the line") 1)))

(defmacro whisper-gt-test-with-lines (&rest body)
  "Run BODY in a buffer of 30 numbered lines shown in the selected window."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (insert (mapconcat #'number-to-string (number-sequence 1 30) "\n"))
       (goto-char (point-min))
       (set-window-buffer (selected-window) (current-buffer))
       (set-window-point (selected-window) (point-min))
       ,@body)))

(ert-deftest whisper-gt-test-command-down ()
  (whisper-gt-test-with-lines
    (whisper-gt-command-down "")
    (should (= (line-number-at-pos) 2))
    (whisper-gt-command-down "three")
    (should (= (line-number-at-pos) 5))
    (whisper-gt-command-down "10")
    (should (= (line-number-at-pos) 15))
    ;; Past the end: stops at the last line, no error.
    (whisper-gt-command-down "twenty")
    (should (= (line-number-at-pos) 30))))

(ert-deftest whisper-gt-test-command-up ()
  (whisper-gt-test-with-lines
    (goto-char (point-max))
    (whisper-gt-command-up "")
    (should (= (line-number-at-pos) 29))
    (whisper-gt-command-up "to")
    (should (= (line-number-at-pos) 27))
    (whisper-gt-command-up "twenty")
    (whisper-gt-command-up "twenty")
    (should (= (line-number-at-pos) 1))))

(ert-deftest whisper-gt-test-command-page-down-and-up ()
  "Each page is one scroll command; the count repeats it."
  (let ((calls nil))
    (cl-letf (((symbol-function 'scroll-up-command) (lambda (&rest _) (push 'down calls)))
              ((symbol-function 'scroll-down-command) (lambda (&rest _) (push 'up calls))))
      (whisper-gt-command-page-down "")
      (should (equal calls '(down)))
      (whisper-gt-command-page-down "two")
      (should (equal calls '(down down down)))
      (whisper-gt-command-page-up "")
      (should (equal (car calls) 'up)))))

(ert-deftest whisper-gt-test-command-page-down-at-the-end ()
  (whisper-gt-test-with-messages
    (cl-letf (((symbol-function 'scroll-up-command)
               (lambda (&rest _) (signal 'end-of-buffer nil))))
      (whisper-gt-command-page-down "3")
      (should (string-prefix-p "Whisper: End of buffer" (car messages))))))

(ert-deftest whisper-gt-test-command-execute ()
  "The longest whitelisted name runs; the rest keeps Whisper's case."
  (let* ((ran nil)
         (whisper-gt-execute-functions
          (list (cons 'whisper-gt-test-exec-a t)
                (cons 'whisper-gt-test-exec-a-b t)
                (cons 'whisper-gt-test-exec-none nil))))
    (cl-letf (((symbol-function 'whisper-gt-test-exec-a)
               (lambda (text) (push (list 'a text) ran)))
              ((symbol-function 'whisper-gt-test-exec-a-b)
               (lambda (text) (push (list 'a-b text) ran)))
              ((symbol-function 'whisper-gt-test-exec-none)
               (lambda () (push 'none ran))))
      (whisper-gt-command-execute "Whisper GT test, exec a Hello There.")
      (should (equal (car ran) '(a "Hello There")))
      (whisper-gt-command-execute "whisper gt test exec a b More text")
      (should (equal (car ran) '(a-b "More text")))
      (whisper-gt-command-execute "whisper gt test exec none")
      (should (equal (car ran) 'none)))))

(ert-deftest whisper-gt-test-command-execute-default-and-refusal ()
  "By default only message runs; anything else is refused with a message."
  (should (equal (default-value 'whisper-gt-execute-functions) '((message . t))))
  (whisper-gt-test-with-messages
    (let ((whisper-gt-execute-functions '((message . t))))
      (whisper-gt-command-execute "message Hello World.")
      (should (equal (car messages) "Hello World"))
      (whisper-gt-command-execute "delete file foo")
      (should (string-prefix-p "Whisper: no function to execute in: delete file foo"
                               (car messages))))))

;;;; Bringing Emacs to the front

(defmacro whisper-gt-test-with-focus (&rest body)
  "Run BODY with `select-frame-set-input-focus' counting its calls in `focused'."
  (declare (indent 0) (debug t))
  `(let ((focused 0))
     (cl-letf (((symbol-function 'select-frame-set-input-focus)
                (lambda (&rest _) (setq focused (1+ focused)))))
       ,@body)))

(ert-deftest whisper-gt-test-command-focus-before-each-command ()
  "A command, listen and stop bring Emacs to the front; other speech and
dictated text do not."
  (whisper-gt-test-with-focus
    (whisper-gt-test-with-listener
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let ((whisper-gt-command-focus-frame t))
          (whisper-gt-test--chunk "/c1.wav" t)
          (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, down." nil)
          (should (= focused 1))
          (whisper-gt-test--chunk "/c2.wav" t)
          (funcall (cdr (assoc "/c2.wav" callbacks)) "Not a command." nil)
          (should (= focused 1))
          (whisper-gt-test--chunk "/c3.wav" t)
          (funcall (cdr (assoc "/c3.wav" callbacks)) "Emacs, listen." nil)
          (should (= focused 2))
          (whisper-gt-test--chunk "/c4.wav" t)
          (funcall (cdr (assoc "/c4.wav" callbacks))
                   (list (whisper-gt-test--seg 0 1 "Some text.")) nil)
          (should (= focused 2))
          (whisper-gt-test--chunk "/c5.wav" t)
          (funcall (cdr (assoc "/c5.wav" callbacks))
                   (list (whisper-gt-test--seg 0 1 "Emacs, stop.")) nil)
          (should (= focused 3)))))))

(ert-deftest whisper-gt-test-command-focus-off ()
  (whisper-gt-test-with-focus
    (whisper-gt-test-with-commands
      (let ((whisper-gt-command-focus-frame nil))
        (whisper-gt-command-dispatch "Computer, down.")
        (should (equal whisper-gt-test--ran '((next-line ""))))
        (should (= focused 0))))))

;;;; Help

(defun whisper-gt-test--documented (_payload)
  "Do the documented thing.
Second line."
  nil)

(ert-deftest whisper-gt-test-help-buffer ()
  "The help lists the keywords, each command with its documentation, and how
to start and stop dictating; it is read-only and q kills it."
  (let ((whisper-gt-command-keywords '("emacs" "emax"))
        (whisper-gt-commands '((whisper-gt-test--documented "do it" "do this")
                               (ignore "nothing")))
        (whisper-gt-listen-phrases '("listen"))
        (whisper-gt-stop-phrases '("stop"))
        (whisper-gt-help-phrases '("help"))
        (whisper-gt--listener nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (whisper-gt-help)
            (should (equal (buffer-name) "*whisper-help*"))
            (should buffer-read-only)
            (should (derived-mode-p 'whisper-gt-help-mode))
            (let ((text (buffer-string)))
              (should (string-search "\"emacs\", \"emax\"" text))
              (should (string-search "emacs do it / do this" text))
              (should (string-search "whisper-gt-test--documented: Do the documented thing." text))
              (should-not (string-search "Second line" text))
              (should (string-search "emacs listen" text))
              (should (string-search "emacs stop" text))
              (should (string-search "emacs help" text))
              (should (string-search "M-x whisper-gt-reset" text))
              (should (string-search "brought to the front" text))
              (should (string-search "The command listener is off" text)))
            (should-error (insert "x") :type 'buffer-read-only)
            (should (eq (key-binding "q") #'whisper-gt-help-quit))
            (whisper-gt-help-quit)
            (should (null (get-buffer "*whisper-help*"))))
        (when (get-buffer "*whisper-help*") (kill-buffer "*whisper-help*"))))))

(ert-deftest whisper-gt-test-help-is-made-again ()
  "Calling help again reuses the buffer with text from the current options."
  (save-window-excursion
    (unwind-protect
        (let ((whisper-gt--listener nil))
          (let ((whisper-gt-commands '((ignore "phrase alpha"))))
            (whisper-gt-help))
          (let ((buffer (get-buffer "*whisper-help*"))
                (whisper-gt-commands '((ignore "phrase bravo"))))
            (whisper-gt-help)
            (should (eq (current-buffer) buffer))
            (should (string-search "phrase bravo" (buffer-string)))
            (should-not (string-search "phrase alpha" (buffer-string)))))
      (when (get-buffer "*whisper-help*") (kill-buffer "*whisper-help*")))))

(ert-deftest whisper-gt-test-help-spoken ()
  "KEYWORD help in the command state shows the help, from a timer."
  (whisper-gt-test-with-listener
    (let ((whisper-gt-help-phrases '("help"))
          (scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest _args)
                   (push function scheduled))))
        (whisper-gt-test--chunk "/c1.wav" t)
        (funcall (cdr (assoc "/c1.wav" callbacks)) "Emacs, help." nil))
      (should (equal scheduled '(whisper-gt--help-spoken)))
      (should (null whisper-gt-test--ran)))))

;;;; Mode-line indicator

(ert-deftest whisper-gt-test-mode-line-indicator ()
  (let ((whisper-gt-mode-line-listening "MIC "))
    (let ((whisper-gt--listener nil))
      (should (null (whisper-gt--mode-line-indicator))))
    (let ((whisper-gt--listener (list :name "command listener")))
      (let ((text (whisper-gt--mode-line-indicator)))
        ;; The icon is tinted; the space after it is not.
        (should (equal text "MIC  "))
        (should (eq (get-text-property 0 'face text) 'whisper-gt-mode-line-listening))
        (should (null (get-text-property 4 'face text)))
        (should (equal (get-text-property 0 'help-echo text)
                       "whisper-gt: command listener listening"))))))

(ert-deftest whisper-gt-test-listening-face-follows-the-theme ()
  "The listening face takes its colour from `error', inverted."
  (should (eq (face-attribute 'whisper-gt-mode-line-listening :inherit) 'error))
  (should (eq (face-attribute 'whisper-gt-mode-line-listening :inverse-video) t)))

(ert-deftest whisper-gt-test-indicator-mode-adds-and-removes-one-entry ()
  (let ((saved (default-value 'mode-line-format)))
    (unwind-protect
        (progn
          (setq-default mode-line-format '("%e" mode-line-buffer-identification))
          (whisper-gt-indicator-mode 1)
          (should (equal (default-value 'mode-line-format)
                         (list whisper-gt--mode-line-entry "%e" 'mode-line-buffer-identification)))
          ;; Turning it on again does not add a second entry.
          (whisper-gt-indicator-mode 1)
          (should (= 1 (seq-count (lambda (e) (equal e whisper-gt--mode-line-entry))
                                  (default-value 'mode-line-format))))
          (whisper-gt-indicator-mode -1)
          (should (equal (default-value 'mode-line-format)
                         '("%e" mode-line-buffer-identification))))
      (whisper-gt-indicator-mode -1)
      (setq-default mode-line-format saved))))

(ert-deftest whisper-gt-test-indicator-follows-the-listener ()
  "The indicator shows from the start of listening until it ends."
  (whisper-gt-test-with-servers
    (whisper-gt-test-with-messages
      (should (null (whisper-gt--mode-line-indicator)))
      (whisper-gt-listen-commands)
      (should (whisper-gt--mode-line-indicator))
      (whisper-gt-listen-commands)
      (run-hook-with-args 'whisper-gt-event-functions '(:type "recording_stopped"))
      (should (null (whisper-gt--mode-line-indicator))))))

;;;; Connecting

(ert-deftest whisper-gt-test-connect-reports-a-server-that-does-not-answer ()
  (let ((whisper-gt-recorder-url "ws://127.0.0.1:1")
        (whisper-gt--socket nil))
    (let ((err (should-error (whisper-gt-connect) :type 'user-error)))
      (should (string-match-p "ws://127.0.0.1:1" (cadr err))))
    (should-not whisper-gt--socket)))

(provide 'whisper-gt-test)

;;; whisper-gt-test.el ends here
