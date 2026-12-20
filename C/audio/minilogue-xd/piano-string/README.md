Minilogue XD piano string oscillator
====================================

PianoString currently adds up eight partials: sine waves at roughly 1, 2, ...,
8 times the pitch sent by the Minilogue XD. Like on a real, slightly stiff
piano string, each partial is a bit sharper than an exact multiple, more so the
higher it is. As on a real piano, this inharmonicity depends on the note: it is
lowest around C2 and grows quickly towards the treble. The values follow a
model fitted to recorded pianos by Rigaud, David and Daudet (2013). The
"Inharm" parameter scales them: at 0% the partials are exact multiples, and at
100% they match a real piano.

The SHAPE knob, plus the synth's shape LFO, controls the brightness: fully
counter-clockwise only the fundamental sounds, and fully clockwise the partials
follow a 1/n sawtooth-like spectrum. Partials above the Nyquist frequency are
silenced to avoid aliasing, and the sum is normalized so it never clips.

It uses the SDK's pitch conversion and sine lookup functions, and each partial
carries its own phase across audio blocks so the waveform stays continuous. The
phases are not reset when a note starts, so a new note never makes the wave
jump, even if the previous one is still sounding. On note-off, the oscillator
keeps running while the synth's amplifier envelope provides the release.

Building
--------

Pass the path to your logue SDK checkout when building; the project does not
assume where it is installed:

```sh
make LOGUE_SDK_DIR=/path/to/logue-sdk
make LOGUE_SDK_DIR=/path/to/logue-sdk install
```

The first command builds the oscillator. The second also packages it as
`piano_string.mnlgxdunit`. If the ARM compiler is installed outside the SDK,
also set its directory, for example `GCC_BIN_PATH=/usr/bin`:

```sh
make LOGUE_SDK_DIR=/path/to/logue-sdk GCC_BIN_PATH=/usr/bin install
```

File structure
--------------

```text
piano-string
|-- ld
|   |-- osc_api.syms
|   |-- rules.ld
|   `-- userosc.ld
|-- tpl
|   `-- _unit.c
|-- Makefile
|-- manifest.json
|-- piano_string.c
`-- project.mk
```

Description:

- `piano_string.c` contains the oscillator's audio and note-handling code.
- `manifest.json` tells the synth and tools the target platform, module type,
  API version, display name, and available parameters.
- `project.mk` names the project and lists its source files and any extra build
  settings.
- `Makefile` applies the SDK build rules to this project and packages the
  compiled result.
- `tpl/_unit.c` is SDK startup and callback-hook support. It connects the SDK's
  unit entry point to the oscillator callbacks.
- `ld/userosc.ld` defines the linker layout for a user oscillator; `ld/rules.ld`
  supplies linker rules; `ld/osc_api.syms` provides the SDK API symbol addresses
  used while linking.

The linker and template files come from the KORG SDK examples. Keep their
license and copyright notices if editing or redistributing them. The SDK
headers, linker support, and ARM compiler are separate build dependencies; they
are not duplicated in each project.
