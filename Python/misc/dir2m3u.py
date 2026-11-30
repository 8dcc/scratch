#!/usr/bin/env python3
"""Create an M3U playlist from the audio files in one or more directories.

The playlist is written inside each directory as <dir-name>.m3u, with paths
relative to it, so the folder can be copied to another device as-is.
"""
import argparse
import sys
from pathlib import Path

AUDIO_EXTENSIONS = {
    ".mp3", ".flac", ".ogg", ".oga", ".opus", ".m4a", ".aac",
    ".wav", ".wma", ".aif", ".aiff", ".alac", ".ape", ".wv", ".mka",
}


def make_playlist(directory):
    tracks = sorted(
        (p for p in directory.iterdir()
         if p.is_file()
         and not p.name.startswith(".")
         and p.suffix.lower() in AUDIO_EXTENSIONS),
        key=lambda p: p.name.lower(),
    )
    if not tracks:
        return None

    playlist = directory / f"{directory.name}.m3u"
    lines = ["#EXTM3U"] + [p.name for p in tracks]
    playlist.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return playlist


def main():
    parser = argparse.ArgumentParser(
        description="Write <dir-name>.m3u inside each directory, listing its audio files."
    )
    parser.add_argument("dirs", nargs="+", help="directories to process")
    args = parser.parse_args()

    status = 0
    for d in args.dirs:
        directory = Path(d).resolve()
        if not directory.is_dir():
            print(f"Not a directory: {d}", file=sys.stderr)
            status = 1
            continue

        playlist = make_playlist(directory)
        if playlist:
            print(f"Wrote {playlist}")
        else:
            print(f"No audio files in {directory}", file=sys.stderr)

    sys.exit(status)


if __name__ == "__main__":
    main()
