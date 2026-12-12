/*
 * PianoString sine oscillator for the minilogue xd.
 */

#include <stdint.h>

#include "userosc.h"

/*
 * Oscillator phase in the [0, 1) range, carried across audio blocks.
 */
static float g_phase;

void OSC_INIT(uint32_t platform, uint32_t api) {
    (void)platform;
    (void)api;
    g_phase = 0.f;
}

void OSC_CYCLE(const user_osc_param_t* const params,
               int32_t* yn,
               const uint32_t frames) {
    float phase = g_phase;

    /* High byte: MIDI note number. Low byte: fraction towards the next note */
    const uint8_t note = params->pitch >> 8;
    const uint8_t fine = params->pitch & 0xFF;
    const float phase_increment = osc_w0f_for_note(note, fine);

    for (uint32_t i = 0; i < frames; i++) {
        yn[i] = f32_to_q31(osc_sinf(phase));
        phase += phase_increment;

        /* Wrap to [0, 1) so the float does not grow and lose precision */
        phase -= (uint32_t)phase;
    }

    g_phase = phase;
}

void OSC_NOTEON(const user_osc_param_t* const params) {
    (void)params;

    /*
     * Start every note at phase 0, where the sine is 0, so the wave begins
     * without a jump and every note has the same attack, like a string at rest
     * struck by a hammer. If the previous note is still releasing, its wave is
     * cut abruptly, which can be heard as a click.
     */
    g_phase = 0.f;
}

void OSC_NOTEOFF(const user_osc_param_t* const params) {
    /* The synth's amp envelope provides the natural release. */
    (void)params;
}

void OSC_PARAM(uint16_t index, uint16_t value) {
    /* No oscillator parameters are used in this version. */
    (void)index;
    (void)value;
}
