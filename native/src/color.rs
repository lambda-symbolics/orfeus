//! Camera-color to deliberate linear-sRGB conversion.

use std::collections::HashMap;
use std::fmt;

use rawler::imgop::develop::Intermediate;
use rawler::imgop::matrix::{multiply, normalize, pseudo_inverse, transform_1d};
use rawler::imgop::xyz::{FlatColorMatrix, Illuminant, SRGB_TO_XYZ_D65};

#[derive(Debug, PartialEq)]
pub(crate) enum ColorError {
    MissingMatrix,
    InvalidMatrixLength {
        illuminant: Illuminant,
        expected: usize,
        actual: usize,
    },
    NonFiniteMatrix {
        illuminant: Illuminant,
    },
    DegenerateMatrix {
        illuminant: Illuminant,
    },
    UnsupportedChannels,
}

impl fmt::Display for ColorError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::MissingMatrix => formatter.write_str("RAW has no camera color matrix"),
            Self::InvalidMatrixLength {
                illuminant,
                expected,
                actual,
            } => write!(
                formatter,
                "camera color matrix for {illuminant:?} has {actual} values; expected {expected}"
            ),
            Self::NonFiniteMatrix { illuminant } => write!(
                formatter,
                "camera color matrix for {illuminant:?} contains a non-finite value"
            ),
            Self::DegenerateMatrix { illuminant } => write!(
                formatter,
                "camera color matrix for {illuminant:?} is degenerate"
            ),
            Self::UnsupportedChannels => {
                formatter.write_str("RAW development did not produce three- or four-channel color")
            }
        }
    }
}

#[derive(Debug)]
pub(crate) struct LinearSrgbImage {
    pub(crate) width: usize,
    pub(crate) height: usize,
    pub(crate) data: Vec<f32>,
}

/// The matrix to use when no target temperature is known.
///
/// D65 is the reference illuminant for Orfeus's sRGB output. A RAW file can
/// carry only one calibration point, or a point other than D65. Use D65 when
/// present. Otherwise use the known point closest to D65. If no point has a
/// known temperature, use the first illuminant in a stable order. A profile
/// with no matrix at all is still an error.
fn preferred_matrix(
    matrices: &HashMap<Illuminant, FlatColorMatrix>,
) -> Result<(Illuminant, &FlatColorMatrix), ColorError> {
    if matrices.is_empty() {
        return Err(ColorError::MissingMatrix);
    }
    if let Some(matrix) = matrices.get(&Illuminant::D65) {
        return Ok((Illuminant::D65, matrix));
    }
    let mut known: Vec<(Illuminant, f32)> = matrices
        .keys()
        .filter_map(|illuminant| illuminant_kelvin(*illuminant).map(|kelvin| (*illuminant, kelvin)))
        .collect();
    known.sort_by(|left, right| {
        (left.1 - 6504.0)
            .abs()
            .total_cmp(&(right.1 - 6504.0).abs())
            .then_with(|| left.0.cmp(&right.0))
    });
    let illuminant = match known.first() {
        Some((illuminant, _)) => *illuminant,
        None => {
            let mut available: Vec<_> = matrices.keys().copied().collect();
            available.sort();
            available[0]
        }
    };
    Ok((illuminant, &matrices[&illuminant]))
}

/// The fixed correlated colour temperature a calibration illuminant names, for
/// the CIE/EXIF standard illuminants every camera in rawler's own database is
/// calibrated against (confirmed by inspection: every `data/cameras/*.toml`
/// entry defines exactly `A` and `D65`). Qualitative EXIF illuminants
/// (`Daylight`, `Tungsten`, `Shade`, the fluorescent variants, `Unknown`) name
/// no single temperature and are deliberately not covered here -- a matrix
/// filed under one of those falls back to `preferred_matrix` rather than being
/// guessed into a blend.
fn illuminant_kelvin(illuminant: Illuminant) -> Option<f32> {
    match illuminant {
        Illuminant::A => Some(2856.0),
        Illuminant::B => Some(4874.0),
        Illuminant::C => Some(6774.0),
        Illuminant::D50 => Some(5003.0),
        Illuminant::D55 => Some(5503.0),
        Illuminant::D65 => Some(6504.0),
        Illuminant::D75 => Some(7504.0),
        _ => None,
    }
}

/// The camera matrix to use at TARGET_KELVIN, blending between whichever of
/// the file's calibration illuminants have a known fixed temperature.
///
/// A camera ships one matrix per calibration illuminant (every camera in
/// rawler's database: one for `A`, 2856 K tungsten, and one for `D65`, 6504 K
/// daylight) because a single matrix is only accurate near the light it was
/// measured under. `preferred_matrix`'s old behaviour -- always `D65` -- was
/// fine exactly at daylight and silently wrong everywhere else, worst for a
/// warm as-shot white balance nowhere near either calibration point: a
/// tungsten-lit room shot "as shot" got the daylight matrix regardless.
///
/// Follows the DNG spec's own method: interpolate linearly in mired (1,000,000
/// / kelvin, the scale on which a lighting designer's own colour-correction
/// gels are rated) between the two bracketing illuminants, clamped to the
/// calibrated range rather than extrapolated past it -- a 10,000 K scene gets
/// the D65 matrix outright, not a worse one extrapolated beyond it by however
/// far 10,000 K overshoots 6504 K.
fn blended_matrix(
    matrices: &HashMap<Illuminant, FlatColorMatrix>,
    target_kelvin: Option<f32>,
) -> Result<(Illuminant, std::borrow::Cow<'_, FlatColorMatrix>), ColorError> {
    let mut known: Vec<(Illuminant, f32, &FlatColorMatrix)> = matrices
        .iter()
        .filter_map(|(illuminant, matrix)| {
            illuminant_kelvin(*illuminant).map(|kelvin| (*illuminant, kelvin, matrix))
        })
        .collect();
    known.sort_by(|a, b| a.1.total_cmp(&b.1));

    let target = match target_kelvin {
        Some(target) if target.is_finite() && target > 0.0 && known.len() >= 2 => target,
        _ => {
            let (illuminant, matrix) = preferred_matrix(matrices)?;
            return Ok((illuminant, std::borrow::Cow::Borrowed(matrix)));
        }
    };

    // Clamp to the calibrated range -- the lowest-kelvin (warmest, highest
    // mired) and highest-kelvin (coolest, lowest mired) illuminants on file.
    let (cool_illuminant, cool_kelvin, cool_matrix) = known[known.len() - 1];
    let (warm_illuminant, warm_kelvin, warm_matrix) = known[0];
    if target <= warm_kelvin {
        return Ok((warm_illuminant, std::borrow::Cow::Borrowed(warm_matrix)));
    }
    if target >= cool_kelvin {
        return Ok((cool_illuminant, std::borrow::Cow::Borrowed(cool_matrix)));
    }
    // Between two calibration points: find the bracketing pair (adjacent in
    // the sorted list, since TARGET is strictly between the array's own ends
    // at this point) and blend by mired distance.
    let pair = known
        .windows(2)
        .find(|pair| target >= pair[0].1 && target <= pair[1].1)
        .expect("target is within the sorted range checked above");
    let (low_illuminant, low_kelvin, low_matrix) = pair[0];
    let (_high_illuminant, high_kelvin, high_matrix) = pair[1];
    if low_matrix.len() != high_matrix.len() {
        // A camera file with mismatched channel counts across illuminants
        // would be a data error, not something to guess a blend for.
        let (illuminant, matrix) = preferred_matrix(matrices)?;
        return Ok((illuminant, std::borrow::Cow::Borrowed(matrix)));
    }
    let low_mired = 1.0e6 / low_kelvin;
    let high_mired = 1.0e6 / high_kelvin;
    let target_mired = 1.0e6 / target;
    // WARM_WEIGHT is how much of the lower-kelvin (warmer) illuminant's
    // matrix the blend carries; 1.0 at LOW_KELVIN, 0.0 at HIGH_KELVIN.
    let warm_weight = ((target_mired - high_mired) / (low_mired - high_mired)).clamp(0.0, 1.0);
    let blended: FlatColorMatrix = low_matrix
        .iter()
        .zip(high_matrix.iter())
        .map(|(warm, cool)| warm_weight * warm + (1.0 - warm_weight) * cool)
        .collect();
    // The reported illuminant is informational only (used in error messages
    // downstream); name whichever calibration point the blend leans toward.
    let reported = if warm_weight >= 0.5 {
        low_illuminant
    } else {
        pair[1].0
    };
    Ok((reported, std::borrow::Cow::Owned(blended)))
}

fn camera_to_srgb<const N: usize>(
    illuminant: Illuminant,
    flat: &[f32],
) -> Result<[[f32; N]; 3], ColorError> {
    let expected = N * 3;
    if flat.len() != expected {
        return Err(ColorError::InvalidMatrixLength {
            illuminant,
            expected,
            actual: flat.len(),
        });
    }
    if !flat.iter().all(|value| value.is_finite()) {
        return Err(ColorError::NonFiniteMatrix { illuminant });
    }
    let xyz_to_camera = transform_1d::<N, 3>(flat).expect("matrix length was checked");
    let rgb_to_camera = multiply(&xyz_to_camera, &SRGB_TO_XYZ_D65);
    if rgb_to_camera
        .iter()
        .any(|row| row.iter().sum::<f32>().abs() < 1.0e-7)
    {
        return Err(ColorError::DegenerateMatrix { illuminant });
    }
    let rgb_to_camera = normalize(rgb_to_camera);
    let camera_to_rgb = pseudo_inverse(rgb_to_camera);
    let round_trip = multiply(&camera_to_rgb, &rgb_to_camera);
    let valid = camera_to_rgb
        .iter()
        .flatten()
        .all(|value| value.is_finite())
        && round_trip.iter().enumerate().all(|(row, values)| {
            values.iter().enumerate().all(|(column, value)| {
                let expected = if row == column { 1.0 } else { 0.0 };
                (*value - expected).abs() < 1.0e-3
            })
        });
    if !valid {
        return Err(ColorError::DegenerateMatrix { illuminant });
    }
    Ok(camera_to_rgb)
}

/// The white balance to apply.
///
/// A camera can omit the coefficients, or write zero for a channel. Both
/// cases leave no usable balance. Fall back to unity, the same choice the
/// renderer makes for non-finite coefficients. A negative coefficient is
/// also unusable.
fn usable_white_balance<const N: usize>(white_balance: &[f32; 4]) -> [f32; N] {
    let relevant = &white_balance[..N];
    if relevant
        .iter()
        .any(|coefficient| !coefficient.is_finite() || *coefficient <= 0.0)
    {
        return [1.0; N];
    }
    std::array::from_fn(|index| white_balance[index])
}

/// The colour temperature the camera itself balanced for, in kelvin.
///
/// A camera's white balance coefficients are the gains that make its estimate
/// of the scene's neutral come out equal in all three channels, so the
/// reciprocals are that neutral in camera space. The camera matrix carries it
/// back to XYZ and McCamy's cubic reads a correlated colour temperature off
/// the chromaticity.
///
/// The matrix used here is the file's own XYZ-to-camera, not the
/// camera-to-sRGB the renderer applies: that one is row-normalized so a
/// balanced neutral lands on white by construction, which would report the
/// same temperature for every photograph ever taken.
///
/// The number is what a temperature control should read when it is not
/// changing anything: "as shot" and "shot at 4600 K" have to be the same
/// rendering, or the control's own value lies about the picture.
pub(crate) fn as_shot_kelvin(
    matrices: &HashMap<Illuminant, FlatColorMatrix>,
    white_balance: [f32; 4],
) -> Option<f32> {
    let (_, flat) = preferred_matrix(matrices).ok()?;
    let xyz_to_camera = transform_1d::<3, 3>(flat)?;
    let camera_to_xyz = pseudo_inverse(xyz_to_camera);
    let balance = usable_white_balance::<3>(&white_balance);
    let neutral: [f32; 3] = std::array::from_fn(|channel| 1.0 / balance[channel]);
    let xyz: [f32; 3] = std::array::from_fn(|row| {
        (0..3)
            .map(|column| camera_to_xyz[row][column] * neutral[column])
            .sum()
    });
    let total = xyz[0] + xyz[1] + xyz[2];
    if !(total > 0.0) {
        return None;
    }
    let (x, y) = (xyz[0] / total, xyz[1] / total);
    // McCamy's approximation, good to a few kelvin over the range a camera
    // balances for and undefined at its pole.
    let denominator = 0.1858 - y;
    if denominator.abs() < 1.0e-6 {
        return None;
    }
    let n = (x - 0.3320) / denominator;
    let kelvin = 449.0 * n * n * n + 3525.0 * n * n + 6823.3 * n + 5520.33;
    (kelvin.is_finite() && (1500.0..=25_000.0).contains(&kelvin)).then_some(kelvin)
}

/// Camera level at which a photosite counts as saturated. Rawler's rescale maps
/// every channel's white level to 1.0, so a clipped channel arrives at unity.
pub(crate) const CLIP_ONSET: f32 = 0.97;

/// Where a clipped pixel starts to count as a blown neutral rather than a
/// coloured light: its dimmest balanced channel at this fraction of its
/// brightest. Below it the colour is kept whole, at the peak it is all let go.
const NEUTRAL_ONSET: f32 = 0.5;

/// Raises clipped channels to the brightest balanced channel of their pixel.
///
/// A saturated photosite recorded no ratio: the sensor stopped before the true
/// value was known, so all that is known is a lower bound. Per-channel white
/// balance then multiplies those flat clipped values apart — a blown neutral
/// becomes (2.2, 1.0, 1.5) on a daylight-balanced camera, a strong magenta that
/// the display tone curve hides at normal exposure and reveals the moment the
/// highlights are pulled down.
///
/// The brightest balanced channel is itself a lower bound on the true neutral
/// level, so lifting each clipped channel to it reconstructs a blown highlight
/// as bright grey.
///
/// What the unclipped channels say decides what the pixel was. A coloured
/// light that clipped in its own colour — a red lamp, a sodium street light —
/// has its other channels far below the peak, and keeps its hue. A cloud that
/// clipped only in green under a warm white balance has red *above* the
/// clipped green and blue not far below: lifting green to red alone would
/// paint it yellow, when the sensor recorded no colour there at all. So the
/// nearer a pixel's dimmest channel stands to its brightest, the more the whole
/// pixel is taken for a blown neutral and drawn to the peak — from nothing at
/// half the peak to entirely at the peak.
fn reconstruct_clipped<const N: usize>(camera: &[f32; N], balanced: &mut [f32; N]) {
    let peak = balanced.iter().copied().fold(f32::NEG_INFINITY, f32::max);
    let mut clipped_most = 0.0_f32;
    for (value, raw) in balanced.iter_mut().zip(camera) {
        let clipped = ((raw - CLIP_ONSET) / (1.0 - CLIP_ONSET)).clamp(0.0, 1.0);
        clipped_most = clipped_most.max(clipped);
        if clipped > 0.0 {
            *value += clipped * (peak - *value).max(0.0);
        }
    }
    if clipped_most <= 0.0 || peak <= 0.0 {
        return;
    }
    let dimmest = balanced.iter().copied().fold(f32::INFINITY, f32::min);
    let nearness = ((dimmest / peak - NEUTRAL_ONSET) / (1.0 - NEUTRAL_ONSET)).clamp(0.0, 1.0);
    let weight = clipped_most * nearness * nearness * (3.0 - 2.0 * nearness);
    for value in balanced.iter_mut() {
        *value += weight * (peak - *value);
    }
}

/// White balance, highlight reconstruction, and the camera matrix, per pixel.
///
/// This stage stays on the CPU deliberately, though it looks like an obvious
/// compute dispatch: every pixel is independent and there are no neighbours to
/// gather. It is pure multiply-add, so the CPU is already memory-bandwidth-bound
/// running it and gets the arithmetic essentially free, while a dispatch has to
/// move the same bytes plus a host copy each way. A shader for it measured
/// 84.3 ms at 20 MP on a 13700H's Iris Xe against 25.6 ms here, and 31 seconds
/// on the same machine's RTX 2000 across PCIe. Only stages with real arithmetic
/// per byte — the tone transfer's `pow`, for one — repay the round trip.
fn transform_pixels<const N: usize>(
    mut pixels: Vec<[f32; N]>,
    white_balance: &[f32; N],
    matrix: &[[f32; N]; 3],
) -> Vec<f32> {
    use rayon::prelude::*;
    if N == 3 {
        // Three channels in, three out: transform where the pixels already are
        // and hand back the same allocation. At 80 MP the alternative is a
        // second gigabyte, held at the same time as the first.
        pixels.par_chunks_mut(8192).for_each(|source| {
            for pixel in source {
                let mut balanced: [f32; N] =
                    std::array::from_fn(|channel| pixel[channel] * white_balance[channel]);
                reconstruct_clipped(pixel, &mut balanced);
                for (value, row) in pixel.iter_mut().zip(matrix) {
                    *value = row
                        .iter()
                        .zip(&balanced)
                        .map(|(coefficient, channel)| coefficient * channel)
                        .sum();
                }
            }
        });
        return flatten_triples(pixels);
    }
    let mut output = vec![0.0_f32; pixels.len() * 3];
    output
        .par_chunks_mut(3 * 8192)
        .zip(pixels.par_chunks(8192))
        .for_each(|(destination, source)| {
            for (destination, pixel) in destination.as_chunks_mut::<3>().0.iter_mut().zip(source) {
                let mut balanced: [f32; N] =
                    std::array::from_fn(|channel| pixel[channel] * white_balance[channel]);
                reconstruct_clipped(pixel, &mut balanced);
                for (value, row) in destination.iter_mut().zip(matrix) {
                    *value = row
                        .iter()
                        .zip(&balanced)
                        .map(|(coefficient, channel)| coefficient * channel)
                        .sum();
                }
            }
        });
    output
}

/// Reads a vector of RGB triples as the flat vector of samples it already is.
///
/// An array of three floats is three contiguous floats with a float's own
/// alignment and no padding, so the buffer's bytes, size and alignment are the
/// same either way; only the element type the allocator will be told about on
/// free changes, and it changes to one of the same total layout.
fn flatten_triples<const N: usize>(pixels: Vec<[f32; N]>) -> Vec<f32> {
    assert_eq!(N, 3, "only RGB triples flatten to three samples each");
    let mut pixels = std::mem::ManuallyDrop::new(pixels);
    let (pointer, length, capacity) = (pixels.as_mut_ptr(), pixels.len(), pixels.capacity());
    // SAFETY: `[f32; 3]` is three contiguous `f32` with the same alignment, so
    // the same allocation describes three times as many samples exactly.
    unsafe { Vec::from_raw_parts(pointer.cast::<f32>(), length * 3, capacity * 3) }
}

/// Converts demosaiced camera channels to white-balanced, unclipped linear sRGB.
///
/// The camera matrix is `blended_matrix`'s pick for AS_SHOT_KELVIN -- the two
/// calibration illuminants interpolated by mired distance when the as-shot
/// temperature falls between them, clamped to the calibrated range otherwise.
/// A valid matrix is still required; Orfeus's output transform is D65 sRGB
/// regardless of which camera matrix feeds it. Missing, non-finite, or non-positive
/// white balance falls back to unity, matching rawler's safe
/// unavailable-metadata behavior. The transform deliberately performs no
/// gamut or highlight clipping.
pub(crate) fn intermediate_to_linear_srgb(
    intermediate: Intermediate,
    matrices: &HashMap<Illuminant, FlatColorMatrix>,
    white_balance: [f32; 4],
    as_shot_kelvin: Option<f32>,
) -> Result<LinearSrgbImage, ColorError> {
    let (illuminant, flat) = blended_matrix(matrices, as_shot_kelvin)?;
    match intermediate {
        Intermediate::ThreeColor(pixels) => {
            let matrix = camera_to_srgb::<3>(illuminant, &flat)?;
            let white_balance = usable_white_balance::<3>(&white_balance);
            Ok(LinearSrgbImage {
                width: pixels.width,
                height: pixels.height,
                data: transform_pixels(pixels.into_inner(), &white_balance, &matrix),
            })
        }
        Intermediate::FourColor(pixels) => {
            let matrix = camera_to_srgb::<4>(illuminant, &flat)?;
            let white_balance = usable_white_balance::<4>(&white_balance);
            Ok(LinearSrgbImage {
                width: pixels.width,
                height: pixels.height,
                data: transform_pixels(pixels.into_inner(), &white_balance, &matrix),
            })
        }
        Intermediate::Monochrome(_) => Err(ColorError::UnsupportedChannels),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rawler::imgop::xyz::XYZ_TO_SRGB_D65;
    use rawler::pixarray::Color2D;

    fn matrices(illuminant: Illuminant, matrix: Vec<f32>) -> HashMap<Illuminant, Vec<f32>> {
        HashMap::from([(illuminant, matrix)])
    }

    fn close(actual: f32, expected: f32) {
        assert!(
            (actual - expected).abs() < 1.0e-5,
            "expected {expected}, got {actual}"
        );
    }

    #[test]
    fn identity_srgb_camera_transform_preserves_unclipped_values() {
        let pixels = Color2D::<f32, 3>::new_with(vec![[2.0, 0.5, -0.25]], 1, 1);
        let matrix = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        let result = intermediate_to_linear_srgb(
            Intermediate::ThreeColor(pixels),
            &matrices(Illuminant::D65, matrix),
            [1.0; 4], None,
            )
        .unwrap();

        close(result.data[0], 2.0);
        close(result.data[1], 0.5);
        close(result.data[2], -0.25);
    }

    /// Rows that sum alike, so camera neutral stays neutral through the matrix.
    fn passthrough_matrix() -> Vec<f32> {
        vec![1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0]
    }

    fn balanced_through(pixel: [f32; 3], white_balance: [f32; 4]) -> Vec<f32> {
        intermediate_to_linear_srgb(
            Intermediate::ThreeColor(Color2D::<f32, 3>::new_with(vec![pixel], 1, 1)),
            &matrices(Illuminant::D65, passthrough_matrix()),
            white_balance, None,
            )
        .unwrap()
        .data
    }

    #[test]
    fn a_blown_highlight_reconstructs_as_neutral_not_magenta() {
        // Every channel saturated: white balance would otherwise spread the
        // flat clipped values into a strong cast, which shows up the moment
        // exposure pulls the highlight back into range.
        let white_balance = [2.2, 1.0, 1.5, f32::NAN];
        let neutral = balanced_through([1.0, 1.0, 1.0], white_balance);
        close(neutral[0], neutral[1]);
        close(neutral[1], neutral[2]);
        // Reconstructed at the brightest balanced channel: a lower bound on
        // the true level, so the highlight stays bright rather than dimming.
        close(neutral[0], 2.2);
    }

    #[test]
    fn reconstruction_neutralises_blown_pixels_and_keeps_coloured_lights() {
        let reconstruct = |camera: [f32; 3], gains: [f32; 3]| {
            let mut balanced: [f32; 3] =
                std::array::from_fn(|channel| camera[channel] * gains[channel]);
            reconstruct_clipped(&camera, &mut balanced);
            balanced
        };
        let daylight = [2.2, 1.0, 1.5];
        // Every channel saturated: all three land on the brightest balanced
        // channel, which is a lower bound on the true neutral level.
        let blown = reconstruct([1.0, 1.0, 1.0], daylight);
        close(blown[0], 2.2);
        close(blown[1], 2.2);
        close(blown[2], 2.2);
        // A saturated red light clips only in red, and its other channels sit
        // far below it: a coloured light, so its hue survives untouched.
        let red = reconstruct([1.0, 0.3, 0.25], daylight);
        close(red[0], 2.2);
        close(red[1], 0.3);
        close(red[2], 0.375);
        // Green alone clipped on a near-neutral: green rises to the peak and
        // blue, already close, follows it up to grey.
        let green = reconstruct([0.5, 1.0, 0.7], daylight);
        close(green[0], 1.1);
        close(green[1], 1.1);
        assert!(green[2] > 1.09 && green[2] <= 1.1, "blue stayed at {}", green[2]);
        // The cloud that found this: an OM-1 frame balanced warm (red 2.64,
        // blue 1.45) with green at the sensor's ceiling, red a little above
        // it once balanced and blue a little below. Lifting green to red alone
        // made a yellow blot where the camera shows a white cloud.
        let cloud = reconstruct([0.4415, 1.0254, 0.6306], [2.640_625, 1.0, 1.453_125]);
        close(cloud[0], cloud[1]);
        assert!(cloud[2] > 1.05 && cloud[0] / cloud[2] < 1.1,
                "the cloud stayed yellow: {cloud:?}");
        // Well below the clip onset nothing is touched at all.
        let unclipped = reconstruct([0.4, 0.5, 0.6], daylight);
        close(unclipped[0], 0.88);
        close(unclipped[1], 0.5);
        close(unclipped[2], 0.9);
    }

    #[test]
    fn three_channel_white_balance_ignores_unused_fourth_coefficient() {
        let pixels = Color2D::<f32, 3>::new_with(vec![[0.25, 0.5, 0.75]], 1, 1);
        let matrix = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        let result = intermediate_to_linear_srgb(
            Intermediate::ThreeColor(pixels),
            &matrices(Illuminant::D65, matrix),
            [2.0, 1.0, 0.5, f32::NAN], None,
            )
        .unwrap();
        for (actual, expected) in result.data.into_iter().zip([0.5, 0.5, 0.375]) {
            close(actual, expected);
        }
    }

    #[test]
    fn unavailable_or_non_finite_camera_white_balance_falls_back_to_unity() {
        let matrix: Vec<f32> = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        for white_balance in [[f32::NAN, 2.0, 3.0, 1.0], [2.0, f32::INFINITY, 3.0, 1.0]] {
            let pixels = Color2D::<f32, 3>::new_with(vec![[0.25, 0.5, 0.75]], 1, 1);
            let result = intermediate_to_linear_srgb(
                Intermediate::ThreeColor(pixels),
                &matrices(Illuminant::D65, matrix.clone()),
                white_balance, None,
            )
            .unwrap();
            for (actual, expected) in result.data.into_iter().zip([0.25, 0.5, 0.75]) {
                close(actual, expected);
            }
        }
    }

    #[test]
    fn d65_is_used_regardless_of_insertion_order() {
        let pixels = Color2D::<f32, 3>::new_with(vec![[0.2, 0.4, 0.6]], 1, 1);
        let identity_camera: Vec<f32> = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        let mut available = matrices(Illuminant::A, vec![1.0; 9]);
        available.insert(Illuminant::D65, identity_camera);
        let result =
            intermediate_to_linear_srgb(Intermediate::ThreeColor(pixels), &available, [1.0; 4],
            None,
            )
                .unwrap();
        for (actual, expected) in result.data.into_iter().zip([0.2, 0.4, 0.6]) {
            close(actual, expected);
        }
    }

    #[test]
    fn four_channel_transform_uses_all_camera_channels_without_clipping() {
        let pixels = Color2D::<f32, 4>::new_with(vec![[1.0, 2.0, 3.0, 4.0]], 1, 1);
        let matrix = vec![
            0.4124564, 0.3575761, 0.1804375, 0.2126729, 0.7151522, 0.0721750, 0.0193339, 0.119_192,
            0.9503041, 0.2126729, 0.7151522, 0.0721750,
        ];
        let result = intermediate_to_linear_srgb(
            Intermediate::FourColor(pixels),
            &matrices(Illuminant::D65, matrix),
            [1.0; 4], None,
            )
        .unwrap();
        assert_eq!(result.data.len(), 3);
        assert!(result.data.iter().all(|value| value.is_finite()));
        assert!(result.data.iter().any(|value| *value > 1.0));
    }

    #[test]
    fn missing_malformed_and_degenerate_matrices_are_typed_errors() {
        let pixels = || Color2D::<f32, 3>::new_with(vec![[1.0; 3]], 1, 1);
        assert_eq!(
            intermediate_to_linear_srgb(
                Intermediate::ThreeColor(pixels()),
                &HashMap::new(),
                [1.0; 4],
                None,
            )
            .unwrap_err(),
            ColorError::MissingMatrix
        );
        assert!(matches!(
            intermediate_to_linear_srgb(
                Intermediate::ThreeColor(pixels()),
                &matrices(Illuminant::D65, vec![1.0; 8]),
                [1.0; 4],
                None,
            ),
            Err(ColorError::InvalidMatrixLength { .. })
        ));
        assert_eq!(
            intermediate_to_linear_srgb(
                Intermediate::ThreeColor(pixels()),
                &matrices(Illuminant::D65, vec![f32::NAN; 9]),
                [1.0; 4],
                None,
            )
            .unwrap_err(),
            ColorError::NonFiniteMatrix {
                illuminant: Illuminant::D65
            }
        );
        assert_eq!(
            intermediate_to_linear_srgb(
                Intermediate::ThreeColor(pixels()),
                &matrices(Illuminant::D65, vec![0.0; 9]),
                [1.0; 4],
                None,
            )
            .unwrap_err(),
            ColorError::DegenerateMatrix {
                illuminant: Illuminant::D65
            }
        );
    }

    #[test]
    fn a_single_calibration_point_is_used_when_d65_is_absent() {
        let pixels = Color2D::<f32, 3>::new_with(vec![[0.2, 0.4, 0.6]], 1, 1);
        let matrix: Vec<f32> = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        let result = intermediate_to_linear_srgb(
            Intermediate::ThreeColor(pixels),
            &matrices(Illuminant::A, matrix),
            [1.0; 4],
            None,
        )
        .unwrap();

        for (actual, expected) in result.data.into_iter().zip([0.2, 0.4, 0.6]) {
            close(actual, expected);
        }
    }

    #[test]
    fn a_non_positive_white_balance_falls_back_to_unity() {
        let matrix: Vec<f32> = XYZ_TO_SRGB_D65
            .iter()
            .flat_map(|row| row.iter().copied())
            .collect();
        let result = intermediate_to_linear_srgb(
            Intermediate::ThreeColor(Color2D::<f32, 3>::new_with(
                vec![[0.25, 0.5, 0.75]],
                1,
                1,
            )),
            &matrices(Illuminant::D65, matrix),
            [1.0, 0.0, 1.0, 1.0],
            None,
        )
        .unwrap();

        for (actual, expected) in result.data.into_iter().zip([0.25, 0.5, 0.75]) {
            close(actual, expected);
        }
    }

    /// A's first row splits evenly between its own and the next XYZ
    /// component, rather than scaling it -- `normalize` divides every row by
    /// its own sum, so a pure scale factor (row sum changed, shape the same)
    /// washes out completely and the two matrices would survive the pipeline
    /// indistinguishable. A reshaped row survives it and gives a probe pixel
    /// something to actually tell apart. D65 stays the identity-shaped
    /// `passthrough_matrix`.
    fn warm_cool_matrices() -> HashMap<Illuminant, Vec<f32>> {
        let mut matrices = matrices(Illuminant::A, vec![0.5, 0.5, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0]);
        matrices.insert(Illuminant::D65, passthrough_matrix());
        matrices
    }

    // A non-neutral probe: every matrix here is row-normalized so (1,1,1)
    // renders as (1,1,1)-ish regardless of which one is used -- that is the
    // normalization's whole job -- so a neutral pixel cannot tell two
    // candidate matrices apart. An off-neutral camera reading can.
    const PROBE_PIXEL: [f32; 3] = [1.0, 0.3, 0.1];

    fn probe_red(target_kelvin: Option<f32>) -> f32 {
        intermediate_to_linear_srgb(
            Intermediate::ThreeColor(Color2D::<f32, 3>::new_with(vec![PROBE_PIXEL], 1, 1)),
            &warm_cool_matrices(),
            [1.0; 4],
            target_kelvin,
        )
        .unwrap()
        .data[0]
    }

    /// What the red probe reads through one matrix alone -- `camera_to_srgb`'s
    /// own row-normalize-then-invert is not linear in the input matrix, so
    /// this is computed fresh (via that same function, bypassing
    /// `blended_matrix`/`preferred_matrix` and the D65-availability check
    /// neither is relevant to here) rather than assumed. Works for either
    /// calibration point in `warm_cool_matrices`, given that point's own flat
    /// matrix.
    fn pure_red(illuminant: Illuminant, flat: &[f32]) -> f32 {
        let matrix = camera_to_srgb::<3>(illuminant, flat).unwrap();
        matrix[0]
            .iter()
            .zip(PROBE_PIXEL)
            .map(|(coefficient, channel)| coefficient * channel)
            .sum()
    }

    fn pure_a_red() -> f32 {
        pure_red(Illuminant::A, &[0.5, 0.5, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0])
    }

    fn pure_d65_red() -> f32 {
        pure_red(Illuminant::D65, &passthrough_matrix())
    }

    #[test]
    fn blend_at_the_warm_calibration_point_uses_it_exactly() {
        close(probe_red(Some(2856.0)), pure_a_red());
    }

    #[test]
    fn blend_at_the_cool_calibration_point_uses_it_exactly() {
        close(probe_red(Some(6504.0)), pure_d65_red());
    }

    #[test]
    fn blend_clamps_below_the_warm_point_instead_of_extrapolating() {
        // 1500 K is warmer than A's own 2856 K calibration point; clamping
        // means this reads identically to asking for A's point exactly,
        // not a further extrapolation past it.
        close(probe_red(Some(1500.0)), pure_a_red());
    }

    #[test]
    fn blend_clamps_above_the_cool_point_instead_of_extrapolating() {
        // The case this fix does NOT change: a scene cooler than D65 (a
        // warm manual white balance reading high because the actual light
        // is cooler than daylight) has no third, cooler calibration point to
        // blend toward, so it keeps using D65 exactly, same as before.
        close(probe_red(Some(10_000.0)), pure_d65_red());
    }

    #[test]
    fn blend_interpolates_strictly_between_the_two_points() {
        // Exactly halfway between A and D65 in mired (not in kelvin): mired
        // 1e6/2856 and 1e6/6504 average to 1e6/midpoint_kelvin. The blend is
        // linear in the matrix entries, but `camera_to_srgb`'s own
        // normalize-then-invert is not linear in its input matrix, so this
        // checks the genuinely verifiable property -- a real blend, neither
        // endpoint -- rather than a magic number derived through that
        // nonlinear step.
        let a_mired = 1.0e6 / 2856.0_f64;
        let d65_mired = 1.0e6 / 6504.0_f64;
        let midpoint_kelvin = (1.0e6 / ((a_mired + d65_mired) / 2.0)) as f32;
        let blended = probe_red(Some(midpoint_kelvin));
        let (a, d65) = (pure_a_red(), pure_d65_red());
        let (lo, hi) = (a.min(d65), a.max(d65));
        assert!(
            blended > lo + 1.0e-4 && blended < hi - 1.0e-4,
            "expected {blended} strictly between the pure A ({a}) and pure D65 ({d65}) readings"
        );
    }

    #[test]
    fn blend_ignores_an_unknown_target_kelvin_and_keeps_preferring_d65() {
        close(probe_red(None), pure_d65_red());
    }

    #[test]
    fn blend_uses_the_sole_matrix_regardless_of_target_kelvin_when_only_one_is_known() {
        // No second calibrated illuminant to blend toward: even a target far
        // from D65 must not change anything, let alone error.
        let result = intermediate_to_linear_srgb(
            Intermediate::ThreeColor(Color2D::<f32, 3>::new_with(vec![[1.0, 1.0, 1.0]], 1, 1)),
            &matrices(Illuminant::D65, passthrough_matrix()),
            [1.0; 4],
            Some(2856.0),
        )
        .unwrap();
        close(result.data[0], 1.0);
    }
}
