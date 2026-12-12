Minilogue XD piano string oscillator
====================================

PianoString currently produces a sine wave at the pitch sent by the Minilogue
XD. It uses the SDK's pitch conversion and sine lookup functions, and carries
its phase across audio blocks so the waveform stays continuous. The phase is
reset when a note starts. On note-off, the oscillator keeps running while the
synth's amplifier envelope provides the release.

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

- `piano_string.c` contains the oscillator’s audio and note-handling code.
- `manifest.json` tells the synth and tools the target platform, module type,
  API version, display name, and available parameters.
- `project.mk` names the project and lists its source files and any extra build
  settings.
- `Makefile` applies the SDK build rules to this project and packages the
  compiled result.
- `tpl/_unit.c` is SDK startup and callback-hook support. It connects the SDK’s
  unit entry point to the oscillator callbacks.
- `ld/userosc.ld` defines the linker layout for a user oscillator; `ld/rules.ld`
  supplies linker rules; `ld/osc_api.syms` provides the SDK API symbol addresses
  used while linking.

The linker and template files come from the KORG SDK examples. Keep their
license and copyright notices if editing or redistributing them. The SDK
headers, linker support, and ARM compiler are separate build dependencies; they
are not duplicated in each project.
