# voice-input

Dictate into the prompt: record the microphone, transcribe with an
audio-input model, and **append** the text to the composer.

    /voice start    begin recording
    /voice stop     stop, transcribe, append to the prompt (aliases: end, send)
    /voice cancel   stop and discard (alias: discard)
    /voice status   state + effective settings
    /voice devices  list capture devices

## Settings (/settings -> voice-input)

- **endpoint** — OpenAI-compatible chat-completions URL (host or base /v1
  URLs are tolerated). Default: OpenRouter. Charm Hyper was probed and does
  not accept audio (400 / silently dropped), so it is not the default.
- **api-key** — a literal key, an env-var reference (`$NAME`, `${NAME}`, or a
  bare `NAME` that exists in the environment), or **blank** to resolve
  `OPENROUTER_API_KEY` from the environment.
- **model** — default `google/gemini-2.5-flash-lite` (verified audio input,
  ~$0.00007 per 7 s clip). Alternatives: `mistralai/voxtral-small-24b-2507`
  (ASR specialist), `google/gemini-3.1-flash-lite`.
- **device** — ffmpeg dshow capture device, friendly or ASCII alternate
  name (`/voice devices` lists them). Default: this machine's Intel mic
  array (the Realtek headset jack records silence).
- **instruction** — sent alongside the audio; defaults to exact
  transcription in the speaker's language. Change it to summarize/translate.
- **max-seconds** — auto-stop guard (default 300). An auto-stopped take is
  kept ready; `/voice stop` sends it.
- **timeout** — provider response timeout (default 120 s).

## How it works

ffmpeg captures 16 kHz mono WAV; stopping writes `q` to ffmpeg's stdin
(graceful on Windows, verified) with hard-kill + remux as fallback. The WAV
is base64'd into an `input_audio` content part and POSTed to the endpoint;
the reply is appended via the `(:draft TEXT :how :append)` composer effect.
A failed send keeps the take for retry.

Requires ffmpeg on PATH.
