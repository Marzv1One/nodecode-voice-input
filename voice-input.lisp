(in-package #:marzv1one-voice-input)

;;;; voice-input — dictate into the prompt.
;;;;
;;;; Verified facts that shape this cell (probed live):
;;;; - Charm Hyper /v1/chat/completions is NOT usable for audio: qwen4-max
;;;;   answers 400 on input_audio parts; muse-spark-open answers 200 but
;;;;   silently drops the audio (the model sees text only). Its
;;;;   /v1/audio/transcriptions route is 404. Hence the OpenRouter default.
;;;; - OpenRouter /v1/chat/completions accepts content parts
;;;;   {type:"input_audio", input_audio:{data:<base64>, format:"wav"}}.
;;;;   google/gemini-2.5-flash-lite transcribed a 7 s test clip exactly
;;;;   (~$0.00007/clip). Alternatives: mistralai/voxtral-small-24b-2507
;;;;   (ASR specialist, ~8x cost), google/gemini-3.1-flash-lite.
;;;; - Appending to the composer is the prompt-demo effect:
;;;;   (values text nil (list (list :draft text :how :append))).
;;;; - Capture: ffmpeg 9.1 dshow. The working mic on this machine is the
;;;;   Intel array, addressed by its ASCII alternate name (the default
;;;;   below); the Realtek headset jack records silence. A piped "q" on
;;;;   ffmpeg's stdin stops it gracefully on Windows and finalizes the WAV
;;;;   (verified); hard-kill + remux is only the fallback.

;;; State ------------------------------------------------------------------

(defvar *recording* nil
  "While recording, a plist (:path WAV :started UNIVERSAL-TIME :process HANDLE
:device NAME :log PATH); NIL when idle. Set by START, cleared by STOP/CANCEL.")

(defvar *last-take* nil
  "Plist of the newest finished take (:path :seconds :text :auto), kept so a
failed send can be retried without re-recording. Cleared on success/cancel.")

(defvar *lock* (bt:make-lock "voice-input state")
  "Serializes state changes between commands and the auto-stop guard thread.")

;;; Settings helpers ---------------------------------------------------------

(defun %trim (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return) (or s "")))

(defun %ends-with (s suffix)
  (let ((n (length s)) (m (length suffix)))
    (and (>= n m) (string= s suffix :start1 (- n m)))))

(defun %env-name-p (s)
  "T when S looks like an environment variable name."
  (and (plusp (length s))
       (not (char<= #\0 (char s 0) #\9))
       (every (lambda (c) (or (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\_)))
              s)))

(defun %from-env (name)
  (let ((k (and (%env-name-p name) (uiop:getenv name))))
    (values k (if k (format nil "env ~A" name) (format nil "env ~A (unset)" name)))))

(defun %resolve-api-key ()
  "The key and where it came from, as (values KEY SOURCE).
Blank setting -> the OPENROUTER_API_KEY environment variable. $NAME, ${NAME},
or a bare NAME that exists in the environment -> that variable. Anything
else is treated as a literal key."
  (let ((v (%trim (setting :api-key))))
    (cond ((zerop (length v)) (%from-env "OPENROUTER_API_KEY"))
          ((and (>= (length v) 3) (char= (char v 0) #\$) (char= (char v 1) #\{)
                (%ends-with v "}"))
           (%from-env (subseq v 2 (1- (length v)))))
          ((char= (char v 0) #\$) (%from-env (subseq v 1)))
          ((and (%env-name-p v) (uiop:getenv v)) (%from-env v))
          (t (values v "field")))))

(defun %endpoint ()
  "The configured URL, accepting a host, a base /v1 URL, or the full operation
URL (same tolerance as prose-polish's %chat-endpoint)."
  (let ((e (%trim (setting :endpoint))))
    (cond ((zerop (length e)) "https://openrouter.ai/api/v1/chat/completions")
          ((search "/chat/completions" e) e)
          ((or (%ends-with e "/v1") (%ends-with e "/v1/"))
           (concatenate 'string (string-right-trim "/" e) "/chat/completions"))
          (t (concatenate 'string (string-right-trim "/" e) "/v1/chat/completions")))))

(defun %model ()
  (let ((m (%trim (setting :model))))
    (if (plusp (length m)) m "google/gemini-2.5-flash-lite")))

(defun %integer-setting (name fallback)
  (let ((v (setting name)))
    (cond ((integerp v) v)
          ((stringp v) (or (ignore-errors (parse-integer (%trim v))) fallback))
          (t fallback))))

;;; Capture ------------------------------------------------------------------

(defun %take-path ()
  (merge-pathnames (format nil "voice-~D-~D.wav" (get-universal-time) (random 100000))
                   (uiop:temporary-directory)))

(defun %log-tail (path)
  (ignore-errors
    (let ((s (uiop:read-file-string path :external-format :utf-8)))
      (string-trim '(#\Newline #\Return #\Space)
                   (subseq s (max 0 (- (length s) 700)))))))

(defun %finalize (rec)
  "Stop ffmpeg: \"q\" on stdin (graceful, finalizes the WAV), hard-kill and
remux only if it will not quit. Returns (values PATH SECONDS KILLED-P)."
  (let* ((p (getf rec :process))
         (path (getf rec :path))
         (killed nil))
    (when (and p (uiop:process-alive-p p))
      (ignore-errors
        (write-line "q" (uiop:process-info-input p))
        (force-output (uiop:process-info-input p)))
      (loop repeat 30 while (uiop:process-alive-p p) do (sleep 0.1))
      (when (uiop:process-alive-p p)
        (ignore-errors (uiop:terminate-process p :urgent t))
        (setf killed t)
        (sleep 0.3)))
    (ignore-errors (close (uiop:process-info-input p)))
    (when killed
      ;; A hard-killed ffmpeg leaves unfinished RIFF sizes; remux repairs them.
      (let ((fixed (make-pathname :name (concatenate 'string (pathname-name path) "-fixed")
                                  :defaults path)))
        (ignore-errors
          (uiop:run-program
           (list "ffmpeg" "-hide_banner" "-loglevel" "error" "-y"
                 "-i" (namestring path) "-c" "copy" (namestring fixed))
           :output :string :error-output :string :ignore-error-status t))
        (when (and (probe-file fixed)
                   (> (with-open-file (f fixed :element-type '(unsigned-byte 8))
                        (file-length f))
                      44))
          (ignore-errors (delete-file path))
          (ignore-errors (rename-file fixed path)))))
    (values path (- (get-universal-time) (getf rec :started)) killed)))

(defun %watchdog (rec)
  "Auto-stop guard: ends the take at max-seconds (or if ffmpeg dies). The take
stays ready; sending is always an explicit /voice stop."
  (let ((max (%integer-setting :max-seconds 300)))
    (loop
      (sleep 0.5)
      (bt:with-lock-held (*lock*)
        (unless (eq *recording* rec) (return))
        (when (or (not (uiop:process-alive-p (getf rec :process)))
                  (>= (- (get-universal-time) (getf rec :started)) max))
          (multiple-value-bind (path seconds) (%finalize rec)
            (setf *recording* nil
                  *last-take* (list :path path :seconds seconds :text nil :auto t)))
          (return))))))

(defun %start ()
  (bt:with-lock-held (*lock*)
    (cond ((and *recording* (uiop:process-alive-p (getf *recording* :process)))
           (format nil "Already recording (~Ds). /voice stop sends it, /voice cancel discards."
                   (- (get-universal-time) (getf *recording* :started))))
          (t
           (when *recording*
             (ignore-errors (%finalize *recording*))
             (setf *recording* nil))
           (when *last-take*
             (ignore-errors (delete-file (getf *last-take* :path)))
             (setf *last-take* nil))
           (let ((device (%trim (setting :device))))
             (if (zerop (length device))
               "No capture device configured. /voice devices lists options; set one in /settings."
               (let* ((path (%take-path))
                      (log (make-pathname :type "log" :defaults path))
                      (p (ignore-errors
                           (uiop:launch-program
                            (list "ffmpeg" "-hide_banner" "-loglevel" "error"
                                  "-f" "dshow" "-i" (concatenate 'string "audio=" device)
                                  "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le"
                                  "-y" (namestring path))
                            :input :stream :output nil :error-output (namestring log)))))
                 (cond ((null p) "Could not launch ffmpeg — is it on PATH?")
                       (t
                        (sleep 0.4)
                        (cond ((not (uiop:process-alive-p p))
                               (ignore-errors (close (uiop:process-info-input p)))
                               (format nil "Capture failed to start: ~A"
                                       (or (%log-tail log) "no ffmpeg log")))
                              (t
                               (setf *recording*
                                     (list :path path :started (get-universal-time)
                                           :process p :device device :log log))
                               (let ((rec *recording*))
                                 (bt:make-thread (lambda () (%watchdog rec))
                                                 :name "voice-input-guard"))
                               (format nil "Recording… /voice stop sends it, /voice cancel discards (auto-stop at ~Ds)."
                                       (%integer-setting :max-seconds 300)))))))))))))

;;; Inference ----------------------------------------------------------------

(defun %json-object (&rest pairs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr do (setf (gethash k h) v))
    h))

(defun %error-message (body)
  (let* ((json (and (stringp body) (ignore-errors (shasht:read-json body))))
         (err (and (hash-table-p json) (gethash "error" json))))
    (or (and (hash-table-p err) (gethash "message" err))
        (and (stringp body) (subseq body 0 (min 300 (length body))))
        "no response body")))

(defun %transcribe (path key)
  "POST the WAV as an input_audio content part to the configured endpoint.
Returns (values TEXT NIL) on success, (values NIL ERROR) on failure."
  (handler-case
      (let* ((bytes (or (loop repeat 6
                              for data = (ignore-errors
                                           (with-open-file (in path :element-type '(unsigned-byte 8))
                                             (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                               (read-sequence v in)
                                               v)))
                              when data do (return data)
                              do (sleep 0.4))
                        (return-from %transcribe
                          (values nil "could not read the take file (Windows file lock); /voice stop retries"))))
             (b64 (cl-base64:usb8-array-to-base64-string bytes))
             (payload (%json-object
                       "model" (%model)
                       "messages"
                       (vector (%json-object
                                "role" "user"
                                "content"
                                (vector (%json-object "type" "text" "text" (%trim (setting :instruction)))
                                        (%json-object "type" "input_audio"
                                                      "input_audio" (%json-object "data" b64 "format" "wav")))))
                       "temperature" 0
                       "max_tokens" 4096))
             (body (dexador:post (%endpoint)
                                 :headers (list (cons "content-type" "application/json")
                                                (cons "authorization" (concatenate 'string "Bearer " key)))
                                 :content (shasht:write-json payload nil)
                                 :connect-timeout 15
                                 :read-timeout (%integer-setting :timeout 120)))
             (text-body (if (stringp body) body (babel:octets-to-string body :encoding :utf-8)))
             (json (shasht:read-json text-body))
             (choices (and (hash-table-p json) (gethash "choices" json)))
             (choice (and choices (plusp (length choices)) (elt choices 0)))
             (message (and choice (gethash "message" choice)))
             (text (and message (gethash "content" message))))
        (cond ((and (stringp text) (plusp (length (%trim text))))
               (values (%trim text) nil))
              (t (values nil "the model returned no text"))))
    (dexador:http-request-failed (c)
      (values nil (format nil "HTTP ~A: ~A"
                          (dexador:response-status c)
                          (%error-message (dexador:response-body c)))))
    (error (c) (values nil (princ-to-string c)))))

;;; Actions ------------------------------------------------------------------

(defun %stop-and-send ()
  (let (path seconds)
    (bt:with-lock-held (*lock*)
      (cond (*recording*
             (multiple-value-setq (path seconds) (%finalize *recording*))
             (setf *last-take* (list :path path :seconds seconds :text nil)
                   *recording* nil))
            ((and *last-take* (getf *last-take* :path)
                  (probe-file (getf *last-take* :path)))
             (setf path (getf *last-take* :path)
                   seconds (getf *last-take* :seconds)))
            (t (return-from %stop-and-send
                 "Nothing to send. /voice start begins a take."))))
    (unless (and path (probe-file path)
                 (> (with-open-file (f path :element-type '(unsigned-byte 8))
                      (file-length f))
                    44))
      (return-from %stop-and-send
        "The take is empty — nothing was captured. Check the device with /voice devices."))
    (multiple-value-bind (key source) (%resolve-api-key)
      (unless key
        (return-from %stop-and-send
          (format nil "No API key (~A). Set it in /settings under voice-input; the take is kept, /voice stop retries."
                  source)))
      (multiple-value-bind (text error) (%transcribe path key)
      (cond (error
             (format nil "Transcription failed: ~A~%The take is kept — /voice stop retries, /voice cancel discards."
                     error))
            (t
             (bt:with-lock-held (*lock*)
               (ignore-errors (delete-file path))
               (when (eq (getf *last-take* :path) path)
                 (setf *last-take* nil)))
             (if (member :draft nle:*slash-effects*)
               (values (format nil "Transcribed ~Ds of audio — appended to your prompt." seconds)
                       nil
                       (list (list :draft text :how :append)))
               (values text nil nil))))))))

(defun %cancel ()
  (bt:with-lock-held (*lock*)
    (cond (*recording*
           (let ((path (getf *recording* :path))
                 (log (getf *recording* :log)))
             (ignore-errors (%finalize *recording*))
             (ignore-errors (delete-file path))
             (ignore-errors (delete-file log))
             (setf *recording* nil *last-take* nil))
           "Recording stopped and the take discarded.")
          ((and *last-take* (getf *last-take* :path))
           (ignore-errors (delete-file (getf *last-take* :path)))
           (setf *last-take* nil)
           "The kept take was discarded.")
          (t "Nothing to cancel."))))

(defun %status ()
  (multiple-value-bind (key source) (%resolve-api-key)
    (declare (ignore key))
    (format nil "~A~%endpoint: ~A~%model: ~A~%device: ~A~%api key: ~A"
            (cond (*recording*
                   (format nil "Recording ~Ds (auto-stop at ~Ds)"
                           (- (get-universal-time) (getf *recording* :started))
                           (%integer-setting :max-seconds 300)))
                  ((and *last-take* (getf *last-take* :path))
                   (format nil "Take ready: ~Ds~A — /voice stop sends it, /voice cancel discards"
                           (getf *last-take* :seconds)
                           (if (getf *last-take* :auto) " (auto-stopped)" "")))
                  (t "Idle"))
            (%endpoint) (%model) (%trim (setting :device)) source)))

(defun %quoted (line)
  (let ((a (position #\" line)))
    (and a (let ((b (position #\" line :start (1+ a))))
             (and b (subseq line (1+ a) b))))))

(defun %devices ()
  (multiple-value-bind (out err)
      (uiop:run-program (list "ffmpeg" "-hide_banner" "-list_devices" "true"
                              "-f" "dshow" "-i" "dummy")
                        :output :string :error-output :string
                        :ignore-error-status t :external-format :utf-8)
    (declare (ignore out))
    (let* ((dlines (mapcar (lambda (l) (string-right-trim '(#\Return) l))
                           (uiop:split-string (or err "") :separator '(#\Newline))))
           (n (length dlines))
           (devices '()))
      (loop for i from 0 below n
            for line = (nth i dlines)
            when (search "(audio)" line)
              do (let ((name (%quoted line))
                       (alt (and (< (1+ i) n)
                                 (search "Alternative name" (nth (1+ i) dlines))
                                 (%quoted (nth (1+ i) dlines)))))
                   (when name (push (list name alt) devices))))
      (setf devices (nreverse devices))
      (if devices
        (with-output-to-string (s)
          (write-line "Capture devices (put either name in the device setting):" s)
          (loop for (name alt) in devices for i from 1
                do (format s "~D. ~A~%" i name)
                   (when alt (format s "   ~A~%" alt))))
        "No audio capture devices found."))))

(defun %menu ()
  "voice-input — dictate into the prompt
/voice start   begin recording the microphone
/voice stop    stop, transcribe, append the text to your prompt (aliases: end, send)
/voice cancel  stop and discard the take (alias: discard)
/voice status  recording state and effective settings
/voice devices list capture devices
Settings: /settings under voice-input (endpoint, api-key, model, device, instruction, max-seconds, timeout).
api-key: a literal key, an env reference ($NAME, ${NAME}, or a bare NAME), or blank = OPENROUTER_API_KEY.")

;;; Command ------------------------------------------------------------------

(defun voice (args session-id)
  "/voice [start|stop|cancel|status|devices] => dictate into the prompt."
  (declare (ignore session-id))
  (let* ((text (%trim args))
         (action (string-downcase (subseq text 0 (or (position #\Space text) (length text))))))
    (cond ((string= action "") (%menu))
          ((string= action "start") (%start))
          ((member action '("stop" "end" "send") :test #'string=) (%stop-and-send))
          ((member action '("cancel" "discard") :test #'string=) (%cancel))
          ((member action '("status" "state") :test #'string=) (%status))
          ((member action '("devices" "list-devices") :test #'string=) (%devices))
          ((string= action "help") (%menu))
          (t (format nil "Unknown action ~S.~%~A" action (%menu))))))

(define-cell voice-input
  (:section ("voice-input")
    ("endpoint" :string :default "https://openrouter.ai/api/v1/chat/completions"
     :doc "Chat-completions URL or base /v1 URL. Charm Hyper does not accept audio; OpenRouter does.")
    ("api-key" :string :default ""
     :doc "API key, an env-var reference ($NAME, ${NAME}, or a bare NAME like OPENROUTER_API_KEY), or blank to use OPENROUTER_API_KEY from the environment")
    ("model" :string :default "google/gemini-2.5-flash-lite"
     :doc "Audio-input model id. Alternatives: mistralai/voxtral-small-24b-2507, google/gemini-3.1-flash-lite")
    ("device" :string
     :default "@device_cm_{33D9A762-90C8-11D0-BD43-00A0C911CE86}\\wave_{29C9B88F-803F-469C-9BC5-F42479B0A877}"
     :doc "ffmpeg dshow capture device (friendly or ASCII alternate name); /voice devices lists options")
    ("instruction" :string
     :default "Transcribe this recording exactly as spoken. Output only the transcription text, no quotes, no commentary. Keep the speaker's language."
     :doc "Instruction sent alongside the audio; change it to summarize or translate instead of transcribe")
    ("max-seconds" :integer :default 300 :min 5
     :doc "Auto-stop guard: a longer take is stopped and kept ready; /voice stop then sends it")
    ("timeout" :integer :default 120 :min 1
     :doc "Seconds to wait for the provider response"))
  (:command "voice" 'voice
   :description "Dictate into the prompt: start recording, stop+transcribe+append, cancel, status")
  (:help "voice-input" "Record the microphone and append a transcription to the prompt"
   "/voice start records the configured capture device with ffmpeg (16 kHz mono WAV).
/voice stop (end, send) finalizes the take, sends it to an OpenAI-compatible
chat-completions endpoint as an input_audio content part, and APPENDS the
model's reply to the composer (prompt-demo's :draft :how :append effect).
A failed send keeps the take: /voice stop retries, /voice cancel discards.
/voice status shows state and effective settings; /voice devices lists
capture devices. A take longer than max-seconds is auto-stopped and kept
ready for /voice stop.
Defaults: OpenRouter, google/gemini-2.5-flash-lite (verified audio input,
~$0.00007 per 7 s clip). Charm Hyper was probed and rejected: qwen4-max 400s
on input_audio, muse-spark-open silently drops it. Configure endpoint,
api-key, model, device, instruction, max-seconds and timeout in /settings
under voice-input. The api-key field accepts a literal key, an environment
variable reference ($NAME, ${NAME}, or a bare NAME such as OPENROUTER_API_KEY),
or blank to resolve OPENROUTER_API_KEY from the environment."))

;;; end of voice-input
