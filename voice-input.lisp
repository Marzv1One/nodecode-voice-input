(in-package #:marzv1one-voice-input)

;;;; voice-input — dictate into the prompt.
;;;;
;;;; Verified facts that shape this cell (probed live before scaffolding):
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
;;;;   below); the Realtek headset jack records silence.

;;; State ------------------------------------------------------------------

(defvar *recording* nil
  "While recording, a plist (:path WAV :started UNIVERSAL-TIME :process HANDLE
:device NAME); NIL when idle. Set by START, cleared by STOP/CANCEL.")

(defvar *last-take* nil
  "Plist of the newest finished take (:path :seconds :text), kept so a failed
send can be retried without re-recording.")

;;; Settings helpers ---------------------------------------------------------

(defun %ends-with (s suffix)
  (let ((n (length s)) (m (length suffix)))
    (and (>= n m) (string= s suffix :start1 (- n m)))))

(defun %api-key ()
  "The configured key, or OPENROUTER_API_KEY when the setting is blank."
  (let ((key (string-trim '(#\Space #\Tab #\Newline #\Return)
                          (or (setting :api-key) ""))))
    (if (plusp (length key)) key (uiop:getenv "OPENROUTER_API_KEY"))))

(defun %endpoint ()
  "The configured URL, accepting a host, a base /v1 URL, or the full operation
URL (same tolerance as prose-polish's %chat-endpoint)."
  (let ((e (string-trim '(#\Space #\Tab #\Newline #\Return)
                        (or (setting :endpoint) ""))))
    (cond ((zerop (length e)) "https://openrouter.ai/api/v1/chat/completions")
          ((search "/chat/completions" e) e)
          ((or (%ends-with e "/v1") (%ends-with e "/v1/"))
           (concatenate 'string (string-right-trim "/" e) "/chat/completions"))
          (t (concatenate 'string (string-right-trim "/" e) "/v1/chat/completions")))))

;;; Actions ------------------------------------------------------------------
;;; START/STOP/CANCEL/DEVICES are scaffold stubs: they guard state and say
;;; what is planned, but capture and inference are not implemented yet.

(defun %start ()
  "TODO: uiop:launch-program ffmpeg -f dshow -i audio=<device> -ac 1 -ar 16000
<tmp>/voice-<timestamp>.wav with :input :stream (graceful stop = write \"q\"),
store the handle in *recording*, arm the max-seconds auto-stop guard."
  (if *recording*
      (format nil "Already recording (~Ds). /voice stop sends it, /voice cancel discards."
              (- (get-universal-time) (getf *recording* :started)))
      "Recording is not implemented yet (scaffold). Planned: ffmpeg dshow capture of the configured device to a temp WAV."))

(defun %stop-and-send ()
  "TODO: graceful-stop ffmpeg (\"q\" on stdin, kill after a grace period),
finalize the WAV (a hard-killed ffmpeg leaves unfinished headers: remux with
ffmpeg -i take.wav -c copy take-fixed.wav), base64 it, POST to (%endpoint):
messages [system/user instruction, {type:input_audio, input_audio:{data,format:wav}}],
model (setting :model), then append the reply:
  (values text nil (list (list :draft text :how :append)))
Keep the take in *last-take* for retry."
  (if *recording*
      "Stop-and-send is not implemented yet (scaffold). Planned: finalize WAV -> base64 input_audio -> chat/completions -> append result to the prompt."
      "Nothing is recording. /voice start begins a take."))

(defun %cancel ()
  "TODO: stop ffmpeg, delete the partial WAV, clear *recording*."
  (if *recording*
      "Cancel is not implemented yet (scaffold). Planned: stop ffmpeg and delete the partial take."
      "Nothing is recording."))

(defun %status ()
  "Recording state plus the effective settings (this one works already)."
  (format nil "~A~%endpoint: ~A~%model: ~A~%device: ~A~%api key: ~:[missing~;set~]"
          (if *recording*
              (format nil "Recording ~Ds"
                      (- (get-universal-time) (getf *recording* :started)))
              "Idle")
          (%endpoint) (setting :model) (setting :device)
          (and (%api-key) t)))

(defun %devices ()
  "TODO: run ffmpeg -list_devices true -f dshow -i dummy, parse the audio
section, print friendly names with their ASCII alternate names for the
device setting."
  "Device listing is not implemented yet (scaffold). Planned: ffmpeg -list_devices true -f dshow -i dummy.")

(defun %menu ()
  (format nil "voice-input — dictate into the prompt (scaffold: capture/inference not implemented yet)
/voice start   begin recording the microphone
/voice stop    stop, transcribe, append the text to your prompt (aliases: end, send)
/voice cancel  stop and discard the take (alias: discard)
/voice status  recording state and effective settings
/voice devices list capture devices
Settings: /settings under voice-input (endpoint, api-key, model, device, instruction, max-seconds, timeout)."))

;;; Command ------------------------------------------------------------------

(defun voice (args session-id)
  "/voice [start|stop|cancel|status|devices] => dictate into the prompt."
  (declare (ignore session-id))
  (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return) (or args "")))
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
     :doc "API key; empty = use the OPENROUTER_API_KEY environment variable")
    ("model" :string :default "google/gemini-2.5-flash-lite"
     :doc "Audio-input model id. Alternatives: mistralai/voxtral-small-24b-2507, google/gemini-3.1-flash-lite")
    ("device" :string
     :default "@device_cm_{33D9A762-90C8-11D0-BD43-00A0C911CE86}\\wave_{29C9B88F-803F-469C-9BC5-F42479B0A877}"
     :doc "ffmpeg dshow capture device (ASCII alternate name of the Intel mic array); /voice devices will list options")
    ("instruction" :string
     :default "Transcribe this recording exactly as spoken. Output only the transcription text, no quotes, no commentary. Keep the speaker's language."
     :doc "Instruction sent alongside the audio; change it to summarize or translate instead of transcribe")
    ("max-seconds" :integer :default 300 :min 5
     :doc "Auto-stop guard: a take longer than this is stopped and sent automatically")
    ("timeout" :integer :default 120 :min 1
     :doc "Seconds to wait for the provider response"))
  (:command "voice" 'voice
   :description "Dictate into the prompt: start recording, stop+transcribe+append, cancel, status")
  (:help "voice-input" "Record the microphone and append a transcription to the prompt"
   "/voice start records the configured capture device with ffmpeg.
/voice stop (end, send) finalizes the take, sends it to an OpenAI-compatible
chat-completions endpoint as an input_audio content part, and APPENDS the
model's reply to the composer (prompt-demo's :draft :how :append effect).
/voice cancel discards the take; /voice status shows state and settings;
/voice devices lists capture devices.
Defaults: OpenRouter, google/gemini-2.5-flash-lite (verified audio input,
~$0.00007 per 7 s clip). Charm Hyper was probed and rejected: qwen4-max 400s
on input_audio, muse-spark-open silently drops it. Configure endpoint,
api-key, model, device, instruction, max-seconds and timeout in /settings
under voice-input; a blank api-key falls back to OPENROUTER_API_KEY.
Status: scaffold — capture and inference are stubs pending implementation."))
