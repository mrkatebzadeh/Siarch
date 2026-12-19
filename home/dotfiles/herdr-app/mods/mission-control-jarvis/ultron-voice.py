# Copyright (C) 2026 M.R. Siavash Katebzadeh <mr@katebzadeh.xyz>
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program. If not, see <https://www.gnu.org/licenses/>.

# /// script
# requires-python = ">=3.12,<3.13"
# dependencies = ["librosa==1.0.1", "soundfile==0.14.0"]
# ///

"""Render Doom's approved Kokoro voice and play it without PortAudio."""

import argparse
from pathlib import Path
import shutil
import subprocess
import tempfile

import librosa
import numpy as np
import soundfile as sf
from scipy.signal import butter, sosfiltfilt


def render(text, source, output):
    subprocess.run(
        [str(Path.home() / ".local/bin/ksay"), "-v", "am_onyx", "-s", "0.96", "-o", str(source), "--", text],
        check=True,
    )
    y, sr = sf.read(source, dtype="float32")
    # Effects adapted from ALT3RNATOR/ULTRON (see ultron-voice.NOTICE).
    y = librosa.effects.pitch_shift(y=y, sr=sr, n_steps=-2.0)
    band = butter(2, [1100, 1700], btype="bandpass", fs=sr, output="sos")
    y += 1.5 * sosfiltfilt(band, y)
    y *= 1 + 0.125 * np.sin(2 * np.pi * 32 * np.arange(y.size) / sr)
    lowpass = butter(4, 8500, btype="lowpass", fs=sr, output="sos")
    y = sosfiltfilt(lowpass, np.tanh(y * 2.15))
    peak = np.max(np.abs(y)) if y.size else 0
    if peak > 0:
        y *= 0.95 / peak
    sf.write(output, y, sr, subtype="PCM_16")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, help="Write a WAV instead of playing it")
    parser.add_argument("text")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="doom-speech-") as tmp:
        work = Path(tmp)
        output = args.output or work / "speech.wav"
        render(args.text, work / "raw.wav", output)
        if args.output is None:
            if shutil.which("pw-play"):
                player = ["pw-play"]
            elif shutil.which("afplay"):
                player = ["afplay"]
            else:
                player = ["ffplay", "-nodisp", "-autoexit", "-loglevel", "error"]
            subprocess.run([*player, str(output)], check=True)


if __name__ == "__main__":
    main()
