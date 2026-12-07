//! Streaming sample-rate conversion, for audio devices that run at a
//! different rate than the program: frames go in as a device delivers them
//! (or as the program computes them) and come out at the other rate,
//! continuous across batches.

/// Converts interleaved frames from one rate to another by 4-point cubic
/// (Hermite) interpolation. Each output frame is interpolated from the two
/// source frames around its position and one on either side, so a frame
/// can be produced once the source frame two after its position has
/// arrived. There's no anti-aliasing filter: converting down, content above
/// the lower rate's Nyquist frequency folds back.
#[derive(Debug)]
pub(crate) struct Resampler {
  channels: usize,
  /// Source frames per output frame.
  step: f64,
  /// Where the next output frame is, in source frames from the start of
  /// `pending`. At least 1, since its interpolation reads the frame
  /// before it.
  position: f64,
  /// The source frames from the one before `position` on, interleaved.
  pending: Vec<f32>,
}

impl Resampler {
  /// Converts `channels`-channel frames at `from_rate` to `to_rate`,
  /// starting from silence.
  pub(crate) fn new(channels: usize, from_rate: f32, to_rate: f32) -> Self {
    Self {
      channels,
      step: from_rate as f64 / to_rate as f64,
      position: 1.,
      pending: vec![0.; channels],
    }
  }

  /// How many more source frames `produce` needs to make `frames` frames.
  pub(crate) fn frames_needed(&self, frames: usize) -> usize {
    if frames == 0 {
      return 0;
    }
    let last = self.position + (frames - 1) as f64 * self.step;
    (last as usize + 3).saturating_sub(self.pending.len() / self.channels)
  }

  /// Appends source frames (interleaved).
  pub(crate) fn push(&mut self, samples: &[f32]) {
    self.pending.extend_from_slice(samples);
  }

  /// Appends `frames` converted frames to `out`, from the source frames
  /// pushed so far (`frames_needed` says how many it needs; missing ones
  /// read as silence), and drops the source frames no later frame needs.
  pub(crate) fn produce(&mut self, frames: usize, out: &mut Vec<f32>) {
    let available = self.pending.len() / self.channels;
    let sample = |pending: &[f32], frame: usize, channel: usize| {
      if frame < available {
        pending[frame * self.channels + channel]
      } else {
        0.
      }
    };
    for _ in 0..frames {
      let frame = self.position as usize;
      let t = (self.position - frame as f64) as f32;
      for channel in 0..self.channels {
        let before = sample(&self.pending, frame - 1, channel);
        let at = sample(&self.pending, frame, channel);
        let after = sample(&self.pending, frame + 1, channel);
        let later = sample(&self.pending, frame + 2, channel);
        out.push(hermite(before, at, after, later, t));
      }
      self.position += self.step;
    }
    let consumed = (self.position as usize - 1).min(available);
    self.pending.drain(..consumed * self.channels);
    self.position -= consumed as f64;
  }
}

/// The 4-point Hermite curve through `at` (t = 0) and `after` (t = 1),
/// shaped by its neighbors `before` and `later`.
fn hermite(before: f32, at: f32, after: f32, later: f32, t: f32) -> f32 {
  let c1 = 0.5 * (after - before);
  let c2 = before - 2.5 * at + 2. * after - 0.5 * later;
  let c3 = 0.5 * (later - before) + 1.5 * (at - after);
  ((c3 * t + c2) * t + c1) * t + at
}

#[cfg(test)]
mod tests {
  use super::Resampler;

  /// Converts `source` (one channel) in batches of `batch` output frames,
  /// pushing what each batch needs, as the audio host does.
  fn convert(
    source: &[f32],
    from: f32,
    to: f32,
    batch: usize,
    batches: usize,
  ) -> (Vec<f32>, usize) {
    let mut resampler = Resampler::new(1, from, to);
    let mut out = vec![];
    let mut used = 0;
    for _ in 0..batches {
      let needed = resampler.frames_needed(batch);
      resampler.push(&source[used..used + needed]);
      used += needed;
      resampler.produce(batch, &mut out);
    }
    (out, used)
  }

  fn sine(frequency: f32, rate: f32, frames: usize) -> Vec<f32> {
    (0..frames)
      .map(|i| (std::f32::consts::TAU * frequency * i as f32 / rate).sin())
      .collect()
  }

  /// A sine converted between rates is the same sine at the new rate, the
  /// source is consumed at the ratio of the rates, and batch boundaries
  /// don't show.
  #[test]
  fn converts_a_sine() {
    for (from, to) in
      [(44_100., 48_000.), (48_000., 44_100.), (96_000., 48_000.)]
    {
      let source = sine(440., from, 200_000);
      for batch in [1, 16, 37, 512] {
        let batches = 48_000 / batch;
        let (out, used) = convert(&source, from, to, batch, batches);
        let expected_used =
          (out.len() as f64 * from as f64 / to as f64) as usize;
        assert!(
          used.abs_diff(expected_used) <= 3,
          "{from} -> {to} in batches of {batch}: used {used} source frames \
           for {} output frames",
          out.len()
        );
        for (i, &value) in out.iter().enumerate().skip(2) {
          let t = i as f32 / to;
          let expected = (std::f32::consts::TAU * 440. * t).sin();
          assert!(
            (value - expected).abs() < 0.002,
            "{from} -> {to}, batch {batch}, frame {i}: {value} vs {expected}"
          );
        }
      }
    }
  }

  /// At the same rate, every frame comes out unchanged.
  #[test]
  fn same_rate_is_unchanged() {
    let source: Vec<f32> = (0..100).map(|i| i as f32).collect();
    let (out, _) = convert(&source, 48_000., 48_000., 10, 9);
    assert_eq!(out, source[..90]);
  }

  /// Channels are converted independently.
  #[test]
  fn channels_stay_apart() {
    let mut resampler = Resampler::new(2, 44_100., 48_000.);
    let needed = resampler.frames_needed(64);
    let source: Vec<f32> = (0..needed).flat_map(|_| [1., -1.]).collect();
    resampler.push(&source);
    let mut out = vec![];
    resampler.produce(64, &mut out);
    for frame in out.chunks(2).skip(2) {
      assert!((frame[0] - 1.).abs() < 1e-6 && (frame[1] + 1.).abs() < 1e-6);
    }
  }
}
