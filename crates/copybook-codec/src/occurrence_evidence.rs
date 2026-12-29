// SPDX-License-Identifier: AGPL-3.0-or-later
//! Bounded byte evidence and redaction for occurrence explanation.
//!
//! Operators may opt in to a small hex window around the failure offset;
//! full record payloads are never emitted. Redaction posture and limitations
//! are always reported so automation does not mistake omission for absence
//! of bytes.

use crate::options::{Codepage, RecordFormat};
use copybook_core::Error;

/// Bytes on each side of the focal offset in a centered window (matches verify).
pub const BYTE_WINDOW_CTX: usize = 16;

/// Leading bytes shown when no record-relative offset is known (matches verify).
pub const BYTE_WINDOW_FALLBACK: usize = 64;

/// Hard cap on bytes represented in one window.
pub const BYTE_WINDOW_MAX_BYTES: usize = BYTE_WINDOW_FALLBACK;

/// Redaction posture for occurrence evidence.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OccurrenceRedaction {
    /// Full record payload is never included in the explain result.
    pub record_payload_excluded: bool,
    /// Whether the operator requested a bounded byte window.
    pub byte_window_requested: bool,
    /// Whether a bounded hex window is present in the result.
    pub byte_window_included: bool,
}

impl OccurrenceRedaction {
    /// Default locked-down posture: no payload, no window unless requested.
    #[inline]
    #[must_use]
    pub const fn locked_down(requested: bool) -> Self {
        Self {
            record_payload_excluded: true,
            byte_window_requested: requested,
            byte_window_included: false,
        }
    }
}

/// Bounded record-relative byte window as uppercase contiguous hex.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OccurrenceByteWindow {
    /// Contiguous hex digits (`[0-9A-F]`), two per byte.
    pub hex: String,
    /// Record-relative half-open range `[start, end)` covered by `hex`.
    pub start: u32,
    pub end: u32,
    /// Focal offset within the record when known.
    pub focal_offset: Option<u32>,
}

/// Effective decode interpretation under which the occurrence was found.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OccurrenceAttemptedInterpretation {
    pub format: RecordFormat,
    pub codepage: Codepage,
    pub strict: bool,
}

/// Evidence slots attached to every explained occurrence.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OccurrenceEvidenceSlots {
    pub redaction: OccurrenceRedaction,
    pub attempted_interpretation: OccurrenceAttemptedInterpretation,
    pub limitations: Vec<String>,
    pub byte_window: Option<OccurrenceByteWindow>,
}

/// Build evidence slots for one decode failure with the failing record bytes.
#[must_use]
pub fn evidence_for_decode_failure(
    payload: &[u8],
    error: &copybook_core::Error,
    format: RecordFormat,
    codepage: Codepage,
    strict: bool,
    include_byte_window: bool,
) -> OccurrenceEvidenceSlots {
    let attempted_interpretation = OccurrenceAttemptedInterpretation {
        format,
        codepage,
        strict,
    };
    let mut limitations = Vec::new();
    let mut redaction = OccurrenceRedaction::locked_down(include_byte_window);
    let byte_window = if include_byte_window {
        if let Some(window) = byte_window_for_payload(payload, error) {
            redaction.byte_window_included = true;
            Some(window)
        } else if payload.is_empty() {
            limitations.push("Record payload is empty; no byte window can be shown.".to_string());
            None
        } else if window_range(payload, error)
            .is_some_and(|(start, end)| start == 0 && end == payload.len())
        {
            limitations.push(
                "Byte window omitted because the bounded window would cover the entire record payload.".to_string(),
            );
            None
        } else {
            limitations
                .push("Byte window could not be derived from the failure context.".to_string());
            None
        }
    } else {
        limitations.push(
            "Byte window omitted; pass --byte-evidence to include a bounded hex excerpt around the failure.".to_string(),
        );
        None
    };
    OccurrenceEvidenceSlots {
        redaction,
        attempted_interpretation,
        limitations,
        byte_window,
    }
}

/// Build evidence slots for a framing failure (no decoded record payload).
#[must_use]
pub fn evidence_for_framing_failure(
    format: RecordFormat,
    codepage: Codepage,
    strict: bool,
    include_byte_window: bool,
) -> OccurrenceEvidenceSlots {
    let attempted_interpretation = OccurrenceAttemptedInterpretation {
        format,
        codepage,
        strict,
    };
    let mut limitations =
        vec!["Framing failed before a complete record payload was available.".to_string()];
    if include_byte_window {
        limitations
            .push("Byte window omitted because decoded record bytes are unavailable.".to_string());
    } else {
        limitations.push(
            "Byte window omitted; pass --byte-evidence to include a bounded hex excerpt when record bytes exist.".to_string(),
        );
    }
    OccurrenceEvidenceSlots {
        redaction: OccurrenceRedaction::locked_down(include_byte_window),
        attempted_interpretation,
        limitations,
        byte_window: None,
    }
}

fn window_range(payload: &[u8], error: &Error) -> Option<(usize, usize)> {
    if payload.is_empty() {
        return None;
    }
    let focal = error.context.as_ref().and_then(|ctx| ctx.byte_offset);
    let (start, end) = match focal.and_then(|off| u32::try_from(off).ok()) {
        Some(offset) => centered_range(payload.len(), offset, BYTE_WINDOW_CTX),
        None => (0, payload.len().min(BYTE_WINDOW_FALLBACK)),
    };
    Some(clamp_range(payload.len(), start, end))
}

fn byte_window_for_payload(payload: &[u8], error: &Error) -> Option<OccurrenceByteWindow> {
    let (start, end) = window_range(payload, error)?;
    if start == 0 && end == payload.len() {
        return None;
    }
    let focal = error.context.as_ref().and_then(|ctx| ctx.byte_offset);
    let slice = payload.get(start..end)?;
    Some(OccurrenceByteWindow {
        hex: hex_upper(slice),
        start: u32::try_from(start).ok()?,
        end: u32::try_from(end).ok()?,
        focal_offset: focal.and_then(|off| u32::try_from(off).ok()),
    })
}

fn centered_range(record_len: usize, offset: u32, ctx: usize) -> (usize, usize) {
    let offset = usize::try_from(offset).unwrap_or(0).min(record_len);
    let start = offset.saturating_sub(ctx);
    let end = offset.saturating_add(ctx).min(record_len);
    (start, end)
}

fn clamp_range(record_len: usize, start: usize, end: usize) -> (usize, usize) {
    let start = start.min(record_len);
    let mut end = end.min(record_len);
    let span = end.saturating_sub(start);
    if span > BYTE_WINDOW_MAX_BYTES {
        end = start.saturating_add(BYTE_WINDOW_MAX_BYTES);
        end = end.min(record_len);
    }
    (start, end)
}

#[allow(clippy::format_collect)]
fn hex_upper(bytes: &[u8]) -> String {
    bytes
        .iter()
        .map(|byte| format!("{byte:02X}"))
        .collect::<String>()
}

#[cfg(test)]
mod tests {
    use super::*;
    use copybook_core::ErrorCode;
    fn err_with_offset(offset: u64) -> Error {
        Error::new(ErrorCode::CBKD401_COMP3_INVALID_NIBBLE, "bad nibble").with_offset(offset)
    }

    #[test]
    fn default_redaction_omits_byte_window_and_names_opt_in() {
        let payload = [0u8; 20];
        let slots = evidence_for_decode_failure(
            &payload,
            &err_with_offset(10),
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            false,
        );
        assert!(slots.redaction.record_payload_excluded);
        assert!(!slots.redaction.byte_window_requested);
        assert!(slots.byte_window.is_none());
        assert!(
            slots
                .limitations
                .iter()
                .any(|line| line.contains("--byte-evidence"))
        );
    }

    #[test]
    fn opted_in_window_is_centered_and_bounded() {
        let payload: Vec<u8> = (0..=100).collect();
        let slots = evidence_for_decode_failure(
            &payload,
            &err_with_offset(50),
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        let window = slots.byte_window.expect("window");
        assert!(slots.redaction.byte_window_included);
        assert_eq!(window.focal_offset, Some(50));
        assert_eq!(window.end - window.start, BYTE_WINDOW_CTX as u32 * 2);
        assert!(window.hex.len() <= BYTE_WINDOW_MAX_BYTES * 2);
    }

    #[test]
    fn short_record_omits_window_when_bounds_cover_entire_payload() {
        let payload = [0xAB, 0xCD, 0xEF];
        let slots = evidence_for_decode_failure(
            &payload,
            &err_with_offset(2),
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        assert!(!slots.redaction.byte_window_included);
        assert!(slots.byte_window.is_none());
        assert!(
            slots
                .limitations
                .iter()
                .any(|line| line.contains("entire record payload"))
        );
    }

    #[test]
    fn small_record_without_offset_omits_full_leading_window() {
        let payload = [0u8; 64];
        let err = Error::new(ErrorCode::CBKD301_RECORD_TOO_SHORT, "short");
        let slots = evidence_for_decode_failure(
            &payload,
            &err,
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        assert!(!slots.redaction.byte_window_included);
        assert!(slots.byte_window.is_none());
        assert!(
            slots
                .limitations
                .iter()
                .any(|line| line.contains("entire record payload"))
        );
    }

    #[test]
    fn centered_window_on_tiny_record_omits_full_coverage() {
        let payload = [0u8; 32];
        let slots = evidence_for_decode_failure(
            &payload,
            &err_with_offset(16),
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        assert!(!slots.redaction.byte_window_included);
        assert!(slots.byte_window.is_none());
        assert!(
            slots
                .limitations
                .iter()
                .any(|line| line.contains("entire record payload"))
        );
    }

    #[test]
    fn empty_payload_reports_limitation_without_window() {
        let slots = evidence_for_decode_failure(
            &[],
            &err_with_offset(0),
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        assert!(slots.byte_window.is_none());
        assert!(slots.limitations.iter().any(|line| line.contains("empty")));
    }

    #[test]
    fn framing_failure_never_includes_window() {
        let slots = evidence_for_framing_failure(RecordFormat::RDW, Codepage::ASCII, true, true);
        assert!(slots.byte_window.is_none());
        assert!(
            slots
                .limitations
                .iter()
                .any(|line| line.contains("Framing failed"))
        );
    }

    #[test]
    fn missing_offset_uses_bounded_leading_prefix() {
        let payload: Vec<u8> = (0..80).collect();
        let err = Error::new(ErrorCode::CBKD301_RECORD_TOO_SHORT, "short");
        let slots = evidence_for_decode_failure(
            &payload,
            &err,
            RecordFormat::Fixed,
            Codepage::CP037,
            false,
            true,
        );
        let window = slots.byte_window.expect("window");
        assert_eq!(window.start, 0);
        assert_eq!(window.end, BYTE_WINDOW_FALLBACK as u32);
        assert_eq!(window.hex.len(), BYTE_WINDOW_FALLBACK * 2);
    }
}
