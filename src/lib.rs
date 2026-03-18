use std::sync::Arc;

use nih_plug::prelude::*;

pub mod necklace;

use crate::necklace::*;

pub struct CreatingRhythms {
    params:    Arc<CreatingRhythmsParams>,
    necklaces: Vec<Necklace<u64>>,
}

#[derive(Params)]
struct CreatingRhythmsParams {
    #[id = "num_steps"]
    num_steps: IntParam,

    #[id = "pattern_index"]
    pattern_index: IntParam,
}

impl Default for CreatingRhythms {
    fn default() -> Self {
        Self {
            params:    Arc::new(CreatingRhythmsParams::default()),
            necklaces: NecklaceIterator::<u64>::new(
                CreatingRhythmsParams::default().num_steps.value() as usize,
            )
            .collect(),
        }
    }
}

impl Default for CreatingRhythmsParams {
    fn default() -> Self {
        Self {
            num_steps:     IntParam::new(
                "Steps",
                8,
                IntRange::Linear { min: 2, max: 16 },
            ),
            pattern_index: IntParam::new(
                "Pattern",
                4,
                IntRange::Linear {
                    min: 0,
                    max: (num_necklaces(8) - 1) as i32,
                },
            ),
        }
    }
}

impl Plugin for CreatingRhythms {
    type BackgroundTask = ();
    type SysExMessage = ();

    const AUDIO_IO_LAYOUTS: &'static [AudioIOLayout] = &[];
    const EMAIL: &'static str = "eric@ericb.me";
    const MIDI_INPUT: MidiConfig = MidiConfig::None;
    const MIDI_OUTPUT: MidiConfig = MidiConfig::Basic;
    const NAME: &'static str = "Creating Rhythms";
    const SAMPLE_ACCURATE_AUTOMATION: bool = true;
    const URL: &'static str = env!("CARGO_PKG_REPOSITORY");
    const VENDOR: &'static str = "Electric Wizardry, LLC";
    const VERSION: &'static str = env!("CARGO_PKG_VERSION");

    fn params(&self) -> Arc<dyn Params> {
        self.params.clone()
    }

    fn process(
        &mut self,
        buffer: &mut Buffer,
        _aux: &mut AuxiliaryBuffers,
        context: &mut impl ProcessContext<Self>,
    ) -> ProcessStatus {
        let n = self.params.num_steps.value() as usize;
        let pattern_index = self.params.pattern_index.value() as usize;
        if self.necklaces.len() != n {
            self.necklaces = NecklaceIterator::<u64>::new(n).collect();
            self.params = Arc::new(CreatingRhythmsParams {
                num_steps:     IntParam::new(
                    "Steps",
                    n as i32,
                    IntRange::Linear { min: 2, max: 16 },
                ),
                pattern_index: IntParam::new(
                    "Pattern",
                    1,
                    IntRange::Linear {
                        min: 0,
                        max: (num_necklaces(n) - 1) as i32,
                    },
                ),
            })
        }

        if !context.transport().playing {
            return ProcessStatus::Normal;
        }

        let tempo = context.transport().tempo.unwrap_or(120.0);
        let sample_rate = context.transport().sample_rate;
        let sample_position_start =
            context.transport().pos_samples().unwrap_or(0);
        let necklace = &self.necklaces[pattern_index];

        // FIXME
        let step_size = 1.0 / 8.0;
        let note = 60u8;
        let velocity = 100.0 / 127.0;

        let step_len =
            (step_size * 4.0 / tempo.max(0.00001) * 60.0 * sample_rate as f64)
                .round() as i64;
        let sequence_length = step_len * n as i64;

        for i in 0..buffer.samples() {
            let sample_position = sample_position_start + i as i64;

            let wrapped_pos =
                sample_position.rem_euclid(sequence_length.max(1));
            if wrapped_pos % step_len != 0 {
                continue;
            }

            let step_index = (wrapped_pos / step_len) as usize;

            if necklace.is_onset_at(step_index) {
                context.send_event(NoteEvent::NoteOn {
                    timing: sample_position as u32,
                    voice_id: None,
                    channel: 0,
                    note,
                    velocity,
                });
            } else {
                context.send_event(NoteEvent::NoteOff {
                    timing: sample_position as u32,
                    voice_id: None,
                    channel: 0,
                    note,
                    velocity,
                });
            }
        }

        ProcessStatus::Normal
    }

    fn deactivate(&mut self) {}
}

impl ClapPlugin for CreatingRhythms {
    const CLAP_DESCRIPTION: Option<&'static str> =
        Some("Creating rhythms from binary necklaces");
    const CLAP_FEATURES: &'static [ClapFeature] =
        &[ClapFeature::NoteEffect, ClapFeature::DrumMachine];
    const CLAP_ID: &'static str = "com.electric-wizardry.creating-rhythms";
    const CLAP_MANUAL_URL: Option<&'static str> = None;
    const CLAP_SUPPORT_URL: Option<&'static str> = None;
}

impl Vst3Plugin for CreatingRhythms {
    const VST3_CLASS_ID: [u8; 16] = *b"CreatingRhythms_";
    const VST3_SUBCATEGORIES: &'static [Vst3SubCategory] =
        &[Vst3SubCategory::Instrument, Vst3SubCategory::Drum];
}

nih_export_clap!(CreatingRhythms);
nih_export_vst3!(CreatingRhythms);
