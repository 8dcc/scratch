/*
 * PianoString additive oscillator for the minilogue xd.
 */

#include <stdint.h>
#include <math.h>

#include "userosc.h"

/*
 * Number of partials summed by the oscillator. Partial 'n' (counting from 1)
 * has roughly 'n' times the frequency of the fundamental; see 'partial_ratio'.
 */
#define NUM_PARTIALS 8

/*
 * Model of the inharmonicity coefficient 'B' of a real piano along its
 * keyboard.
 *
 *
 *     B (log scale)
 *           |                                           *
 *           |                                        ***
 *      0.01 |                                     ***
 *           |                                  ***
 *           |                               ***
 *           |                            ***                  A0=0.00015
 *     0.001 |                         ***                     C2=0.00007 (min.)
 *           |                      ***                        C4=0.0003
 *           |                  ****                           C8=0.026
 *           |*              ***
 *    0.0001 | *****    *****
 *           |      ****
 *           |
 *           +--------------------------------------------
 *            A0      C2    C3    C4    C5    C6    C7  C8
 *
 * In logarithmic scale, 'B' follows two straight lines, one for the strings on
 * the bass bridge and one for the strings on the treble bridge, and the model
 * adds both:
 *
 *     B(m) = exp(BASS_SLOPE * m + BASS_INTERCEPT)
 *          + exp(TREBLE_SLOPE * m + TREBLE_INTERCEPT)
 *
 * Where 'm' is the MIDI note number.
 *
 * See Rigaud, David and Daudet (2013), "A parametric model and estimation
 * techniques for the inharmonicity and tuning of the piano", equations 7 and 8.
 */
#define BASS_SLOPE       (-0.089f)
#define BASS_INTERCEPT   (-7.f)
#define TREBLE_SLOPE     0.0926f
#define TREBLE_INTERCEPT (-13.64f)

/*
 * MIDI notes of the lowest (A0) and highest (C8) keys of a piano. The model is
 * only valid between them, so notes outside use the value of the closest key.
 */
#define LOWEST_KEY  21.f
#define HIGHEST_KEY 108.f

/*
 * Phase increments at or above this value are above the Nyquist frequency
 * (half the sample rate), and would alias back as unrelated frequencies.
 */
#define NYQUIST_INCREMENT 0.5f

/*
 * State of a partial that is carried across audio blocks.
 */
typedef struct {
    /*
     * Phase in the [0, 1) range. Each partial keeps its own phase because the
     * partials are not exact multiples of the fundamental, so they must
     * advance independently.
     */
    float phase;

    /*
     * Current gain. Each block ramps it from its value at the end of the
     * previous block to the new one, so changes in brightness are spread over
     * the block instead of happening as a jump.
     */
    float gain;
} Partial;

/*
 * How a partial advances during the current audio block. These are
 * recalculated at the start of every block.
 */
typedef struct {
    /* Added to the phase on every sample */
    float increment;

    /* Added to the gain on every sample */
    float gain_step;

    /*
     * Gain at the end of the block. Rounding errors when adding 'gain_step'
     * can leave the gain slightly above it, so it is set to this exact value
     * after the block.
     */
    float gain_target;
} PartialStep;

/*
 * Relative level of each partial with the SHAPE knob fully clockwise. These
 * follow 1/n, the spectrum of a sawtooth wave, so without inharmonicity the
 * brightest setting would sound like a band-limited sawtooth.
 */
static const float PARTIAL_LEVELS[NUM_PARTIALS] = {
    (1.f / 1.f), (1.f / 2.f), (1.f / 3.f), (1.f / 4.f),
    (1.f / 5.f), (1.f / 6.f), (1.f / 7.f), (1.f / 8.f),
};

/*
 * State of each partial, carried across audio blocks.
 */
static Partial g_partials[NUM_PARTIALS];

/*
 * Position of the SHAPE knob, in the [0, 1] range. The LFO is added to it on
 * every audio block.
 */
static float g_shape;

/*
 * Amount of inharmonicity, set by the "Inharm" parameter, in the [0, 1] range.
 * With 0, partials are exact multiples of the fundamental; with 1, they follow
 * the inharmonicity of a real piano at each note; see 'piano_inharmonicity'.
 */
static float g_inharmonicity_amount;

/*
 * Frequency of partial 'n' (counting from 1) relative to the fundamental, for
 * the inharmonicity coefficient 'b'. A real string is slightly stiff, which
 * makes its partials sharper than exact multiples, more so the higher 'n' is:
 *
 *   n * sqrt(1 + b * n^2)
 *
 * With 'b' set to 0, this is exactly 'n'.
 */
static float partial_ratio(int n, float b) {
    return n * sqrtf(1.f + b * n * n);
}

/*
 * Inharmonicity coefficient 'B' of a real piano string for the specified MIDI
 * 'note', which can have a fractional part. See 'BASS_SLOPE' for the model.
 */
static float piano_inharmonicity(float note) {
    const float m = clipminmaxf(LOWEST_KEY, note, HIGHEST_KEY);
    return fastexpf(BASS_SLOPE * m + BASS_INTERCEPT) +
           fastexpf(TREBLE_SLOPE * m + TREBLE_INTERCEPT);
}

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
        g_partials[i].phase = 0.f;
        g_partials[i].gain  = 0.f;
    }

    /* Until the synth sends the parameter values, use these defaults */
    g_shape                = 0.5f;
    g_inharmonicity_amount = 0.f;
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
     * portamento, LFO), so the steps are recalculated once per block, not once
     * per sample. Partials above Nyquist are silenced, but their phase keeps
     * advancing so they come back without a jump if the pitch drops.
     *
     * Each gain moves from its current value to the new one in equal steps
     * over the block. A jump in gain once per block would be heard as a buzz
     * at the block rate ("zipper noise").
     */
    const float frames_recip = 1.f / frames;

    /*
     * Read once, so all partials use the same value during the block. The
     * fraction of the note is included so the value changes smoothly with
     * pitch bend and portamento, instead of jumping at each note.
     */
    const float inharmonicity =
      g_inharmonicity_amount * piano_inharmonicity(note + fine * (1.f / 256.f));

    PartialStep steps[NUM_PARTIALS];
    for (int i = 0; i < NUM_PARTIALS; i++) {
        steps[i].increment =
          phase_increment * partial_ratio(i + 1, inharmonicity);

        /* Ensure the frequency is not past half of the sample-rate (24 kHz) */
        steps[i].gain_target =
          (steps[i].increment < NYQUIST_INCREMENT) ? amplitudes[i] : 0.f;

        steps[i].gain_step =
          (steps[i].gain_target - g_partials[i].gain) * frames_recip;
    }

    for (uint32_t i = 0; i < frames; i++) {
        float sample = 0.f;

        for (int j = 0; j < NUM_PARTIALS; j++) {
            sample += g_partials[j].gain * osc_sinf(g_partials[j].phase);
            g_partials[j].gain += steps[j].gain_step;
            g_partials[j].phase += steps[j].increment;

            /* Wrap to [0, 1) so the float does not grow and lose precision */
            g_partials[j].phase -= (uint32_t)g_partials[j].phase;
        }

        yn[i] = f32_to_q31(sample);
    }

    for (int i = 0; i < NUM_PARTIALS; i++)
        g_partials[i].gain = steps[i].gain_target;
}

void OSC_NOTEON(const user_osc_param_t* const params) {
    /*
     * The phases are not reset: if the previous note is still sounding, moving
     * them to 0 would make the wave jump, which is heard as a click. The
     * partials just continue from where they are at the new pitch.
     */
    (void)params;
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

        case k_user_osc_param_id1:
            /* Percentage in the [0, 100] range, converted to [0, 1] */
            g_inharmonicity_amount = value * 0.01f;
            break;

        default:
            /* The other parameters are not used in this version */
            break;
    }
}
