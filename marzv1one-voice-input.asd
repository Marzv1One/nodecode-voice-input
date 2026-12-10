;;;; marzv1one-voice-input.asd --- a cell the organism made, its definitions one per file. Generated at each definition; edit freely, the component list is the load order.

(defsystem "marzv1one-voice-input"
  :description
  "Dictate into the prompt: /voice start records the mic, /voice stop transcribes via an OpenAI-compatible audio model and appends the text"
  :class
  nodecode.kernel:layer
  :depends-on
  ("nodecode")
  :serial
  t
  :components
  ((:file "cell") (:file "voice-input")))
