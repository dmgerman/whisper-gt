# CLAUDE.md — whisper-gt

Speech input for Emacs through two local servers: the recording server
`whisper_stream.py` (WebSocket, default `ws://127.0.0.1:12341`) and
whisper.cpp's `whisper-server` (HTTP, default
`http://127.0.0.1:8080/inference`).  User documentation: `readme.org`.
Design and status: `~/.emacs.d/ai/whisper.org` (the epic emacs-0a8 in
the ~/.emacs.d beads).

## Rules

- **Claude commits in this repository** (the user's instruction of
  2026-11-17, until the user says otherwise), following the commit
  rules of `~/.emacs.d/CLAUDE.md`: commit only when a bead is closed or
  the user asks, only that bead's changes, no attribution trailers.
  Never push without being asked.
- **Generic package.**  Code must not depend on the user's own Emacs
  configuration; their setup is only a test case.
- **No Hammerspoon.**  Emacs talks to the servers directly; do not
  require `hammerspoon.el` or call the hs_whisper-gt / hs_emacs-gt
  Spoons.
- **The servers are expected to be running.**  whisper-gt never starts,
  stops or supervises them.  When one does not answer, signal a
  `user-error` that names its address.
- **Tests before a change is accepted.**  Add tests wherever
  appropriate; run `make check-ci` (Emacs 30 and 31, melpazoid) before
  saying a change is done.  Where behaviour depends on the servers, also
  check it live against them.
- **Every change to the command listener's state machine is documented
  in the same bead** (the user's instruction of 2026-11-18): a new or
  renamed state, transition, spoken phrase or `M-x` command for it.
  Update all of: the diagram and the state table in `readme.org`
  ("The listener as a state machine"), the text of the help buffer
  (`whisper-gt--help-text`, shown by `whisper-gt-help`), the summary
  in `~/.emacs.d/ai/whisper-commands.org` ("The command listener as
  built"), and the tests that check the help text.
- **Makefile.common is shared.**  It is a copy of
  `~/.emacs.d/modules/dmg/Makefile.common`, kept identical by
  `../sync-makefile-common.sh`; never edit it here.

## Protocol of the recording server

From the client, one JSON object per text frame, keyed by `command`:
`start_recording` (optional `filename_prefix`, `output_dir`,
`audio_input`, `silence_threshold`, `min_chunk_duration`,
`max_chunk_duration`, `perfect_silence_duration`; settings left out
take the server's defaults, not the previous recording's),
`stop_recording`, `status`.

From the server, keyed by `type`: `server_ready`, `status`,
`recording_started`, `chunk_ready` (`chunk_num`, `audio_file`,
`is_final`, `peak`, `speech`), `complete_file`, `recording_stopped`,
`silence_warning`, `error`.  One client at a time: a new connection
takes over from the old one.  Chunks with `speech` false should be
skipped: Whisper invents text such as "Thank you." for silence.

The full description is in the hs_whisper-gt Spoon's `readme.org`
("The streaming server" / "The protocol").

## Transcription server

`/inference` takes multipart form fields `file`, `response_format`
(we use `text`), `language`, `translate`, `prompt`.  An error comes back
as a body starting with `{"error"`.
