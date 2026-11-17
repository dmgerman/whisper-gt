#!/usr/bin/env python3
"""Write a WAV file of spoken phrases separated by pauses.

The speech comes from macOS `say`, converted by `afconvert` to 16 kHz
mono 16-bit PCM, the format the recording server reads.  Only the
Python standard library is used.

    make-pause-fixture.py OUT.wav PAUSE_SECONDS [PHRASE ...]

With no PHRASE, two sentences are spoken.  Prints the duration of the
file in seconds.
"""

import os
import subprocess
import sys
import tempfile
import wave

RATE = 16000
DEFAULT_PHRASES = ["The first sentence is spoken before the pause.",
                   "The second sentence is spoken after the pause."]


def spoken(text, directory, name):
    """Return the 16-bit mono 16 kHz PCM frames of TEXT spoken by `say`."""
    aiff = os.path.join(directory, name + ".aiff")
    wav = os.path.join(directory, name + ".wav")
    subprocess.run(["say", "-o", aiff, text], check=True)
    subprocess.run(["afconvert", "-f", "WAVE", "-d", f"LEI16@{RATE}", "-c", "1",
                    aiff, wav], check=True)
    with wave.open(wav, "rb") as source:
        return source.readframes(source.getnframes())


def main():
    out, pause = sys.argv[1], float(sys.argv[2])
    phrases = sys.argv[3:] or DEFAULT_PHRASES
    silence = b"\x00\x00" * int(RATE * pause)
    tail = b"\x00\x00" * int(RATE * 0.5)
    with tempfile.TemporaryDirectory() as directory:
        parts = [spoken(text, directory, f"phrase{n}") for n, text in enumerate(phrases)]
    frames = silence.join(parts) + tail
    with wave.open(out, "wb") as target:
        target.setnchannels(1)
        target.setsampwidth(2)
        target.setframerate(RATE)
        target.writeframes(frames)
    print(f"{len(frames) / 2 / RATE:.2f}")


if __name__ == "__main__":
    main()
