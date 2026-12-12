/*
 * PianoString sine oscillator for the minilogue xd.
 */

#include "userosc.h"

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
    const float phase_increment =
      osc_w0f_for_note((uint8_t)(params->pitch >> 8),
                       (uint8_t)(params->pitch & 0xFF));

    for (uint32_t i = 0; i < frames; ++i) {
        yn[i] = f32_to_q31(osc_sinf(phase));
        phase += phase_increment;
        phase -= (uint32_t)phase;
    }

    g_phase = phase;
}

void OSC_NOTEON(const user_osc_param_t* const params) {
    (void)params;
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
