/*
 * PianoString additive oscillator for the minilogue xd.
 */

#include <stdint.h>

#include "userosc.h"

/*
 * Number of partials summed by the oscillator. Partial 'n' (counting from 1)
 * has 'n' times the frequency of the fundamental.
 */
#define NUM_PARTIALS 8

/*
 * Phase increments at or above this value are above the Nyquist frequency
 * (half the sample rate), and would alias back as unrelated frequencies.
 */
#define NYQUIST_INCREMENT 0.5f

/*
 * Relative level of each partial with the SHAPE knob fully clockwise. These
 * follow 1/n, the spectrum of a sawtooth wave, so the brightest setting sounds
 * like a band-limited sawtooth.
 */
static const float PARTIAL_LEVELS[NUM_PARTIALS] = {
    (1.f / 1.f), (1.f / 2.f), (1.f / 3.f), (1.f / 4.f),
    (1.f / 5.f), (1.f / 6.f), (1.f / 7.f), (1.f / 8.f),
};

/*
 * Phase of each partial in the [0, 1) range, carried across audio blocks.
 * Each partial keeps its own phase so that, once the partials stop being exact
 * multiples of the fundamental, they can still advance independently.
 */
static float g_phases[NUM_PARTIALS];

/*
 * Position of the SHAPE knob, in the [0, 1] range. The LFO is added to it on
 * every audio block.
 */
static float g_shape;

/*
 * Gain of each partial at the end of the last audio block. Each block ramps
 * from these values to the new ones, so changes in brightness are spread over
 * the block instead of happening as a jump.
 */
static float g_gains[NUM_PARTIALS];

/*
 * Fill 'amplitudes' with the level of each partial for the specified
 * 'brightness', in the [0, 1] range. With 0, only the fundamental sounds; with
 * 1, the partials follow 'PARTIAL_LEVELS'. In between, each partial is
 * attenuated by 'brightness' once more than the previous one.
 *
 * The amplitudes are divided by their sum, so the output can never exceed
 * [-1, 1], even when the peaks of all partials line up.
 */
static void compute_amplitudes(float brightness, float* amplitudes) {
    float tilt = 1.f;
    float sum  = 0.f;

    for (int i = 0; i < NUM_PARTIALS; i++) {
        amplitudes[i] = PARTIAL_LEVELS[i] * tilt;
        sum += amplitudes[i];
        tilt *= brightness;
    }

    /* The fundamental always has a level of 1, so the sum is never 0 */
    for (int i = 0; i < NUM_PARTIALS; i++)
        amplitudes[i] /= sum;
}

void OSC_INIT(uint32_t platform, uint32_t api) {
    (void)platform;
    (void)api;

    for (int i = 0; i < NUM_PARTIALS; i++) {
        g_phases[i] = 0.f;
        g_gains[i]  = 0.f;
    }

    /* Until the synth sends the SHAPE value, use the middle position */
    g_shape = 0.5f;
}

void OSC_CYCLE(const user_osc_param_t* const params,
               int32_t* yn,
               const uint32_t frames) {
    /* High byte: MIDI note number. Low byte: fraction towards the next note */
    const uint8_t note          = params->pitch >> 8;
    const uint8_t fine          = params->pitch & 0xFF;
    const float phase_increment = osc_w0f_for_note(note, fine);

    /*
     * The LFO arrives in Q31 format, in the [-1, 1) range, and is added to the
     * knob position. The result is clipped, since the knob and the LFO
     * together can go past either end.
     */
    const float lfo        = q31_to_f32(params->shape_lfo);
    const float brightness = clip01f(g_shape + lfo);

    float amplitudes[NUM_PARTIALS];
    compute_amplitudes(brightness, amplitudes);

    /*
     * The pitch and the brightness can change between blocks (pitch bend,
     * portamento, LFO), so the increments and gains are recalculated once per
     * block, not once per sample. Partials above Nyquist are silenced, but
     * their phase keeps advancing so they come back without a jump if the
     * pitch drops.
     *
     * Each gain moves from its previous value to the new one in equal steps
     * over the block. A jump in gain once per block would be heard as a buzz
     * at the block rate ("zipper noise").
     */
    const float frames_recip = 1.f / frames;

    float increments[NUM_PARTIALS];
    float gains[NUM_PARTIALS];
    float gain_steps[NUM_PARTIALS];
    for (int i = 0; i < NUM_PARTIALS; i++) {
        increments[i] = phase_increment * (i + 1);

        /* Ensure the frequency is not past half of the sample-rate (24 kHz) */
        const float target =
          (increments[i] < NYQUIST_INCREMENT) ? amplitudes[i] : 0.f;

        gains[i]      = g_gains[i];
        gain_steps[i] = (target - gains[i]) * frames_recip;
        g_gains[i]    = target;
    }

    for (uint32_t i = 0; i < frames; i++) {
        float sample = 0.f;

        for (int j = 0; j < NUM_PARTIALS; j++) {
            sample += gains[j] * osc_sinf(g_phases[j]);
            gains[j] += gain_steps[j];
            g_phases[j] += increments[j];

            /* Wrap to [0, 1) so the float does not grow and lose precision */
            g_phases[j] -= (uint32_t)g_phases[j];
        }

        yn[i] = f32_to_q31(sample);
    }
}

void OSC_NOTEON(const user_osc_param_t* const params) {
    (void)params;

    /*
     * Start every partial at phase 0, where its sine is 0, so the wave begins
     * without a jump and every note has the same attack, like a string at rest
     * struck by a hammer. If the previous note is still releasing, its wave is
     * cut abruptly, which can be heard as a click.
     */
    for (int i = 0; i < NUM_PARTIALS; i++)
        g_phases[i] = 0.f;
}

void OSC_NOTEOFF(const user_osc_param_t* const params) {
    /* The synth's amp envelope provides the natural release. */
    (void)params;
}

void OSC_PARAM(uint16_t index, uint16_t value) {
    switch (index) {
        case k_user_osc_param_shape:
            /* 10-bit value, converted to [0, 1] */
            g_shape = param_val_to_f32(value);
            break;

        default:
            /* The other parameters are not used in this version */
            break;
    }
}
