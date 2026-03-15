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
                IntRange::Linear { min: 2, max: 24 },
            ),
            pattern_index: IntParam::new(
                "Pattern",
                1,
                IntRange::Linear { min: 0, max: 4115 },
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
    // const SAMPLE_ACCURATE_AUTOMATION: bool = true;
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
        }

        if !context.transport().playing {
            return ProcessStatus::Normal;
        }

        let sample_position_start =
            context.transport().pos_samples().unwrap_or(0);

        for i in 0..buffer.samples() {
            let sample_position =
                ((sample_position_start + i as i64) % (n as i64)) as usize;
            let necklace = &self.necklaces[pattern_index];

            if necklace.is_onset_at(sample_position) {
                context.send_event(NoteEvent::NoteOn {
                    timing:   sample_position as u32,
                    voice_id: None,
                    channel:  0,
                    note:     60,
                    velocity: 0.5,
                });
            } else {
                context.send_event(NoteEvent::NoteOff {
                    timing:   sample_position as u32,
                    voice_id: None,
                    channel:  0,
                    note:     60,
                    velocity: 0.5,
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
