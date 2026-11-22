//! The in-camera aspect-ratio crop the OM-1 and Pen-F record when a
//! photograph is shot pre-cropped -- 1:1, 16:9, 3:2, 3:4 -- on top of the
//! sensor's native 4:3, read straight out of the Olympus maker notes rather
//! than waiting on rawler to grow the same reach.
//!
//! The sensor data itself is never physically cropped: only a maker-note tag
//! (`AspectFrame`, 0x1113) records the rectangle the photographer actually
//! asked for, against the sensor's native, un-oriented axes. It lives in the
//! same `ImageProcessing` sub-IFD (0x2040) as `CropWidth`/`CropHeight`
//! (0x614/0x615), the usable frame it is measured against and also the space
//! rawler's own ORF decoder already crops the decoded image to (see
//! `OrfImageProcessing` in rawler's `orf.rs`, which reads those same two
//! tags for the same reason). A portrait-held shot still records that
//! rectangle against the landscape sensor axes, exactly like a viewport
//! window does, so it is carried through the same `render::orient_rect`.
//!
//! Every offset inside the maker note -- both sub-IFD pointers and
//! `AspectFrame`'s own out-of-line value -- is relative to the maker note's
//! own start rather than the file, the vendor's convention: rawler's
//! `OrfDecoder::parse_makernote` relies on exactly this to find the same
//! `ImageProcessing` section this module reads independently.

use std::fs;
use std::path::Path;

use super::render::orient_rect;
use super::{ByteOrder, Error, checked_slice};
use crate::embedded::tiff_orientation;

const TAG_EXIF_IFD: u16 = 0x8769;
const TAG_MAKER_NOTE: u16 = 0x927c;
const TAG_IMAGE_PROCESSING_IFD: u16 = 0x2040;
const TAG_CROP_WIDTH: u16 = 0x0614;
const TAG_CROP_HEIGHT: u16 = 0x0615;
const TAG_ASPECT_FRAME: u16 = 0x1113;

/// `AspectFrame`'s left, top, right, bottom (inclusive, sensor-native
/// pixels), `CropWidth`/`CropHeight` (the usable frame those are measured
/// against), and the file's own EXIF orientation.
type AspectFrameFacts = (u32, u32, u32, u32, u32, u32, u16);

/// TAG's entry within the IFD at IFD_OFFSET in FILE, or `None` when it is
/// not there. Bounded to 4096 entries so a corrupt or hostile count cannot
/// turn this into an unbounded scan.
fn find_entry(
    file: &[u8],
    ifd_offset: usize,
    order: ByteOrder,
    tag: u16,
) -> Result<Option<&[u8]>, Error> {
    let count = usize::from(order.u16(checked_slice(file, ifd_offset, 2)?)?).min(4096);
    let entries_start = ifd_offset
        .checked_add(2)
        .ok_or(Error::InvalidDng("IFD offset overflow"))?;
    let entries_length = count
        .checked_mul(12)
        .ok_or(Error::InvalidDng("IFD length overflow"))?;
    let entries = checked_slice(file, entries_start, entries_length)?;
    let (entries, _) = entries.as_chunks::<12>();
    for entry in entries {
        if order.u16(&entry[0..2])? == tag {
            return Ok(Some(entry));
        }
    }
    Ok(None)
}

/// TAG's own 4-byte value field, read as a `u32`: the value itself for
/// anything that fits inline (a LONG, as `CropWidth`/`CropHeight` are), or
/// the offset to it otherwise (as every IFD pointer and `AspectFrame` are).
/// Callers tell these two shapes apart by which tag they already asked for.
fn find_u32(
    file: &[u8],
    ifd_offset: usize,
    order: ByteOrder,
    tag: u16,
) -> Result<Option<u32>, Error> {
    match find_entry(file, ifd_offset, order, tag)? {
        Some(entry) => Ok(Some(order.u32(checked_slice(entry, 8, 4)?)?)),
        None => Ok(None),
    }
}

/// `AspectFrame`'s four values in sensor-native, un-oriented pixels, within
/// the same already-border-trimmed usable frame `CropWidth`/`CropHeight`
/// describe (a 4:3 `AspectFrame` spans when the camera asked for no crop at
/// all), and the file's own EXIF orientation -- or `None` when BYTES is not
/// shaped like an Olympus/OM System maker note.
fn sensor_native_aspect_frame(bytes: &[u8]) -> Result<Option<AspectFrameFacts>, Error> {
    let order = match checked_slice(bytes, 0, 2)? {
        b"II" => ByteOrder::Little,
        b"MM" => ByteOrder::Big,
        _ => return Ok(None),
    };
    let ifd0 = usize::try_from(order.u32(checked_slice(bytes, 4, 4)?)?)
        .map_err(|_| Error::InvalidDng("IFD0 offset is too large"))?;
    let Some(exif_ifd) = find_u32(bytes, ifd0, order, TAG_EXIF_IFD)? else {
        return Ok(None);
    };
    let Some(mn_start) = find_u32(bytes, exif_ifd as usize, order, TAG_MAKER_NOTE)? else {
        return Ok(None);
    };
    let mn_start = mn_start as usize;
    let prefix = bytes
        .get(mn_start..mn_start.saturating_add(16))
        .unwrap_or(&[]);
    let off: usize = if prefix.starts_with(b"OM SYSTEM") {
        16
    } else if prefix.starts_with(b"OLYMPUS") {
        12
    } else if prefix.starts_with(b"OLYMP") {
        8
    } else {
        return Ok(None);
    };
    let relative = |value: u32| -> Result<usize, Error> {
        mn_start
            .checked_add(value as usize)
            .ok_or(Error::InvalidDng("maker note offset overflow"))
    };
    let main_ifd = mn_start
        .checked_add(off)
        .ok_or(Error::InvalidDng("maker note offset overflow"))?;
    let Some(image_processing_ifd) = find_u32(bytes, main_ifd, order, TAG_IMAGE_PROCESSING_IFD)?
    else {
        return Ok(None);
    };
    let image_processing_ifd = relative(image_processing_ifd)?;
    let Some(crop_width) = find_u32(bytes, image_processing_ifd, order, TAG_CROP_WIDTH)? else {
        return Ok(None);
    };
    let Some(crop_height) = find_u32(bytes, image_processing_ifd, order, TAG_CROP_HEIGHT)? else {
        return Ok(None);
    };
    // AspectFrame lives in the same ImageProcessing section as CropWidth and
    // CropHeight, not CameraSettings -- easy to assume otherwise since
    // ExifTool's own verbose dump nests ImageProcessing's 201 entries deep
    // enough that AspectFrame's line looks, at a glance, like it belongs to
    // whatever came right before; it does not.
    let Some(aspect_offset) = find_u32(bytes, image_processing_ifd, order, TAG_ASPECT_FRAME)?
    else {
        return Ok(None);
    };
    let aspect_at = relative(aspect_offset)?;
    let left = order.u16(checked_slice(bytes, aspect_at, 2)?)? as u32;
    let top = order.u16(checked_slice(bytes, aspect_at + 2, 2)?)? as u32;
    let right = order.u16(checked_slice(bytes, aspect_at + 4, 2)?)? as u32;
    let bottom = order.u16(checked_slice(bytes, aspect_at + 6, 2)?)? as u32;
    let orientation = tiff_orientation(bytes).unwrap_or(1);
    Ok(Some((
        left,
        top,
        right,
        bottom,
        crop_width,
        crop_height,
        orientation,
    )))
}

/// The camera's intended crop for the RAW at PATH, as a normalized rectangle
/// -- left, top, width, height, each 0..1 -- in the same display-oriented
/// fractions Orfeus's own crop node already stores; or `None` when the file
/// names no such crop, asks for the full 4:3 frame, or is not shaped like an
/// Olympus/OM System RAW at all.
///
/// Reading this costs one small read of the file's own maker notes, nothing
/// like a RAW decode -- the point of doing it independently of rawler rather
/// than waiting for it to grow the same reach.
pub(crate) fn camera_aspect_crop(path: &Path) -> Result<Option<(f64, f64, f64, f64)>, Error> {
    let bytes = fs::read(path)?;
    // A malformed or truncated maker note is treated the same as a real
    // camera's "no crop" -- not an error -- since this is a best-effort
    // probe into whatever bytes a photograph happens to be, not a decode
    // this photograph's real pixels depend on.
    let Some((left, top, right, bottom, width, height, orientation)) =
        sensor_native_aspect_frame(&bytes).unwrap_or(None)
    else {
        return Ok(None);
    };
    if width == 0 || height == 0 || right < left || bottom < top {
        return Ok(None);
    }
    let rect_width = right - left + 1;
    let rect_height = bottom - top + 1;
    if rect_width >= width && rect_height >= height {
        // The camera asked for the full 4:3 frame: nothing to crop.
        return Ok(None);
    }
    let (oriented_left, oriented_top, oriented_width, oriented_height) = orient_rect(
        orientation,
        (width as usize, height as usize),
        (
            left as usize,
            top as usize,
            rect_width as usize,
            rect_height as usize,
        ),
    );
    let (frame_width, frame_height) = if (5..=8).contains(&orientation) {
        (height, width)
    } else {
        (width, height)
    };
    Ok(Some((
        oriented_left as f64 / frame_width as f64,
        oriented_top as f64 / frame_height as f64,
        oriented_width as f64 / frame_width as f64,
        oriented_height as f64 / frame_height as f64,
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    /// Builds a minimal Olympus/OM-System-shaped little-endian ORF header:
    /// just enough of IFD0 (with a real Orientation tag), ExifIFD and the
    /// maker-note tree for `camera_aspect_crop` to walk end to end, with no
    /// pixel data at all.
    struct Builder {
        bytes: Vec<u8>,
    }

    impl Builder {
        fn new() -> Self {
            Builder { bytes: Vec::new() }
        }

        fn here(&self) -> usize {
            self.bytes.len()
        }

        fn u16(&mut self, value: u16) -> &mut Self {
            self.bytes.extend_from_slice(&value.to_le_bytes());
            self
        }

        fn u32(&mut self, value: u32) -> &mut Self {
            self.bytes.extend_from_slice(&value.to_le_bytes());
            self
        }

        fn bytes(&mut self, value: &[u8]) -> &mut Self {
            self.bytes.extend_from_slice(value);
            self
        }

        /// One IFD entry: TAG, an arbitrary TYPE (never inspected by the code
        /// under test, which reads every value's 4-byte field the same way),
        /// COUNT, and the 4-byte value field.
        fn entry(&mut self, tag: u16, field_type: u16, count: u32, value: u32) -> &mut Self {
            self.u16(tag).u16(field_type).u32(count).u32(value);
            self
        }

        fn ifd_header(&mut self, entry_count: u16) -> &mut Self {
            self.u16(entry_count);
            self
        }

        fn next_ifd_none(&mut self) -> &mut Self {
            self.u32(0);
            self
        }
    }

    /// A whole synthetic ORF with one `AspectFrame` rectangle, OM-1-shaped
    /// (the "OM SYSTEM" maker-note prefix) and a real ORIENTATION tag in
    /// IFD0, so `camera_aspect_crop` can be exercised end to end on bytes
    /// written to a real file rather than on fragments of its own logic.
    fn synthetic_orf(
        orientation: u16,
        left: u16,
        top: u16,
        right: u16,
        bottom: u16,
        crop_width: u32,
        crop_height: u32,
    ) -> Vec<u8> {
        let mut b = Builder::new();
        // TIFF header: byte order, magic 42, IFD0 offset (patched below).
        b.bytes(b"II").u16(42).u32(0);
        let ifd0_offset_field = 4usize;

        let ifd0_at = b.here();
        b.ifd_header(2);
        // Entry 0: Orientation (SHORT, count 1, inline).
        b.entry(0x0112, 3, 1, orientation as u32);
        // Entry 1: ExifIFD pointer (LONG, count 1), patched below.
        let exif_ptr_field = b.here() + 8;
        b.entry(TAG_EXIF_IFD, 4, 1, 0);
        b.next_ifd_none();

        let exif_ifd_at = b.here();
        b.ifd_header(1);
        // MakerNote (UNDEFINED, huge count): always out-of-line.
        let maker_note_ptr_field = b.here() + 8;
        b.entry(TAG_MAKER_NOTE, 7, 1_000_000, 0);
        b.next_ifd_none();

        let mn_start = b.here();
        // "OM SYSTEM\0\0\0II" plus two filler bytes: 16 bytes total, matching
        // a real file's own prefix length before the main IFD begins.
        b.bytes(b"OM SYSTEM\0\0\0II\0\0");

        b.ifd_header(1);
        let image_processing_ptr_field = b.here() + 8;
        b.entry(TAG_IMAGE_PROCESSING_IFD, 13, 1, 0);
        b.next_ifd_none();

        // AspectFrame lives in the same ImageProcessing section as
        // CropWidth/CropHeight, not a separate CameraSettings IFD.
        let image_processing_ifd_at = b.here();
        b.ifd_header(3);
        b.entry(TAG_CROP_WIDTH, 4, 1, crop_width);
        b.entry(TAG_CROP_HEIGHT, 4, 1, crop_height);
        // AspectFrame (int16u[4], 8 bytes): always out-of-line.
        let aspect_ptr_field = b.here() + 8;
        b.entry(TAG_ASPECT_FRAME, 3, 4, 0);
        b.next_ifd_none();

        let aspect_at = b.here();
        b.u16(left).u16(top).u16(right).u16(bottom);

        // Patch every forward reference now that each section's real
        // position is known.
        let patch_u32 = |bytes: &mut Vec<u8>, field: usize, value: u32| {
            bytes[field..field + 4].copy_from_slice(&value.to_le_bytes());
        };
        patch_u32(&mut b.bytes, ifd0_offset_field, ifd0_at as u32);
        patch_u32(&mut b.bytes, exif_ptr_field, exif_ifd_at as u32);
        patch_u32(&mut b.bytes, maker_note_ptr_field, mn_start as u32);
        patch_u32(
            &mut b.bytes,
            image_processing_ptr_field,
            (image_processing_ifd_at - mn_start) as u32,
        );
        patch_u32(
            &mut b.bytes,
            aspect_ptr_field,
            (aspect_at - mn_start) as u32,
        );

        b.bytes
    }

    /// Writes BYTES to a fresh temporary file named after TEST, runs
    /// `camera_aspect_crop` on it, and removes the file either way.
    fn camera_aspect_crop_of(
        test: &str,
        bytes: &[u8],
    ) -> Result<Option<(f64, f64, f64, f64)>, Error> {
        let path =
            std::env::temp_dir().join(format!("orfeus-aspect-{test}-{}.orf", std::process::id()));
        fs::write(&path, bytes).unwrap();
        let result = camera_aspect_crop(&path);
        fs::remove_file(&path).ok();
        result
    }

    #[test]
    fn a_centered_square_crop_from_4_3_is_read_and_fractioned() {
        let file = synthetic_orf(1, 648, 0, 4535, 3887, 5184, 3888);
        let crop = camera_aspect_crop_of("normal", &file).unwrap().unwrap();
        assert!((crop.0 - 0.125).abs() < 1e-9, "left: {}", crop.0);
        assert!((crop.1 - 0.0).abs() < 1e-9, "top: {}", crop.1);
        assert!((crop.2 - 0.75).abs() < 1e-9, "width: {}", crop.2);
        assert!((crop.3 - 1.0).abs() < 1e-9, "height: {}", crop.3);
    }

    #[test]
    fn the_same_rectangle_rotates_with_a_portrait_hold() {
        // Orientation 8: "Rotate 270 CW", the one real portrait-held 1:1
        // shots in the corpus this was built from actually carry.
        let file = synthetic_orf(8, 648, 0, 4535, 3887, 5184, 3888);
        let crop = camera_aspect_crop_of("portrait", &file).unwrap().unwrap();
        assert!((crop.0 - 0.0).abs() < 1e-9, "left: {}", crop.0);
        assert!((crop.1 - 0.125).abs() < 1e-9, "top: {}", crop.1);
        assert!((crop.2 - 1.0).abs() < 1e-9, "width: {}", crop.2);
        assert!((crop.3 - 0.75).abs() < 1e-9, "height: {}", crop.3);
    }

    #[test]
    fn a_full_4_3_frame_reports_no_crop() {
        let file = synthetic_orf(1, 0, 0, 5183, 3887, 5184, 3888);
        assert_eq!(camera_aspect_crop_of("full-frame", &file).unwrap(), None);
    }

    #[test]
    fn bytes_with_no_olympus_shape_report_no_crop_without_erroring() {
        let mut file = vec![0u8; 32];
        file[0] = b'I';
        file[1] = b'I';
        assert_eq!(camera_aspect_crop_of("not-olympus", &file).unwrap(), None);
    }
}
