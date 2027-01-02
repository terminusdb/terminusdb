//! Strict reading of the text that a client sends.
//!
//! The stream readers of SWI-Prolog replace bytes that do not fit the
//! encoding and go on, so a value would be stored that nobody sent. These
//! predicates name the line of such bytes, and the caller refuses the text.

use std::io::{self, Read, Write};
use swipl::prelude::*;

const UTF16_LE_MARK: [u8; 2] = [0xFF, 0xFE];
const UTF16_BE_MARK: [u8; 2] = [0xFE, 0xFF];

fn newline_count(bytes: &[u8]) -> u64 {
    bytes.iter().filter(|byte| **byte == b'\n').count() as u64
}

fn line_after(text: &[u8]) -> u64 {
    1 + newline_count(text)
}

fn decode_utf8(bytes: Vec<u8>) -> Result<String, u64> {
    String::from_utf8(bytes)
        .map_err(|error| line_after(&error.as_bytes()[..error.utf8_error().valid_up_to()]))
}

#[derive(Default)]
struct Utf8Validator {
    pending: Vec<u8>,
}

impl Utf8Validator {
    fn validate_bytes(
        bytes: &[u8],
        end_of_input: bool,
        line: &mut u64,
    ) -> Result<Option<usize>, u64> {
        match std::str::from_utf8(bytes) {
            Ok(_) => {
                *line += newline_count(bytes);
                Ok(None)
            }
            Err(error) => {
                let valid_up_to = error.valid_up_to();
                *line += newline_count(&bytes[..valid_up_to]);
                if error.error_len().is_some() || end_of_input {
                    Err(*line)
                } else {
                    Ok(Some(valid_up_to))
                }
            }
        }
    }

    fn validate(
        &mut self,
        mut bytes: &[u8],
        end_of_input: bool,
        line: &mut u64,
    ) -> Result<(), u64> {
        if !self.pending.is_empty() {
            let take = (4 - self.pending.len()).min(bytes.len());
            let mut prefix = std::mem::take(&mut self.pending);
            prefix.extend_from_slice(&bytes[..take]);
            if let Some(valid_up_to) =
                Self::validate_bytes(&prefix, end_of_input && take == bytes.len(), line)?
            {
                self.pending.extend_from_slice(&prefix[valid_up_to..]);
            }
            bytes = &bytes[take..];
        }

        if !bytes.is_empty() || self.pending.is_empty() {
            if let Some(valid_up_to) = Self::validate_bytes(bytes, end_of_input, line)? {
                self.pending.extend_from_slice(&bytes[valid_up_to..]);
            }
        }
        Ok(())
    }
}

#[derive(Clone, Copy)]
enum Utf16Endian {
    Little,
    Big,
}

struct Utf16Validator {
    endian: Utf16Endian,
    pending_byte: Option<u8>,
    high_surrogate: bool,
}

impl Utf16Validator {
    fn new(endian: Utf16Endian) -> Self {
        Self {
            endian,
            pending_byte: None,
            high_surrogate: false,
        }
    }

    fn unit(&self, pair: &[u8]) -> u16 {
        match self.endian {
            Utf16Endian::Little => u16::from_le_bytes([pair[0], pair[1]]),
            Utf16Endian::Big => u16::from_be_bytes([pair[0], pair[1]]),
        }
    }

    fn validate_unit(&mut self, unit: u16, line: &mut u64) -> Result<(), u64> {
        let high = (0xD800..=0xDBFF).contains(&unit);
        let low = (0xDC00..=0xDFFF).contains(&unit);
        if self.high_surrogate {
            if low {
                self.high_surrogate = false;
                Ok(())
            } else {
                Err(*line)
            }
        } else if high {
            self.high_surrogate = true;
            Ok(())
        } else if low {
            Err(*line)
        } else {
            if unit == b'\n' as u16 {
                *line += 1;
            }
            Ok(())
        }
    }

    fn validate(
        &mut self,
        mut bytes: &[u8],
        end_of_input: bool,
        line: &mut u64,
    ) -> Result<(), u64> {
        if let Some(first) = self.pending_byte.take() {
            if bytes.is_empty() {
                if end_of_input {
                    return Err(*line);
                }
                self.pending_byte = Some(first);
                return Ok(());
            }
            self.validate_unit(self.unit(&[first, bytes[0]]), line)?;
            bytes = &bytes[1..];
        }

        let complete_len = bytes.len() & !1;
        for pair in bytes[..complete_len].chunks_exact(2) {
            self.validate_unit(self.unit(pair), line)?;
        }

        let remainder = &bytes[complete_len..];
        if !remainder.is_empty() {
            if end_of_input {
                return Err(*line);
            }
            self.pending_byte = Some(remainder[0]);
        }
        if end_of_input && self.high_surrogate {
            return Err(*line);
        }
        Ok(())
    }
}

enum TextValidatorState {
    Start(Vec<u8>),
    Utf8(Utf8Validator),
    Utf16(Utf16Validator),
}

struct StreamingTextValidator {
    state: TextValidatorState,
    line: u64,
}

impl StreamingTextValidator {
    fn new() -> Self {
        Self {
            state: TextValidatorState::Start(Vec::with_capacity(2)),
            line: 1,
        }
    }

    fn validate_selected(&mut self, bytes: &[u8], end_of_input: bool) -> Result<(), u64> {
        match &mut self.state {
            TextValidatorState::Utf8(validator) => {
                validator.validate(bytes, end_of_input, &mut self.line)
            }
            TextValidatorState::Utf16(validator) => {
                validator.validate(bytes, end_of_input, &mut self.line)
            }
            TextValidatorState::Start(_) => unreachable!(),
        }
    }

    fn validate_chunk(&mut self, mut bytes: &[u8], end_of_input: bool) -> Result<(), u64> {
        if matches!(self.state, TextValidatorState::Start(_)) {
            let start = {
                let TextValidatorState::Start(start) = &mut self.state else {
                    unreachable!()
                };
                let needed = 2usize.saturating_sub(start.len());
                let take = needed.min(bytes.len());
                start.extend_from_slice(&bytes[..take]);
                bytes = &bytes[take..];
                if start.len() < 2 && !end_of_input {
                    return Ok(());
                }
                std::mem::take(start)
            };

            if start.starts_with(&UTF16_LE_MARK) {
                self.state = TextValidatorState::Utf16(Utf16Validator::new(Utf16Endian::Little));
            } else if start.starts_with(&UTF16_BE_MARK) {
                self.state = TextValidatorState::Utf16(Utf16Validator::new(Utf16Endian::Big));
            } else {
                self.state = TextValidatorState::Utf8(Utf8Validator::default());
            }
            self.validate_selected(&start, false)?;
        }

        if !bytes.is_empty() || end_of_input {
            self.validate_selected(bytes, end_of_input)?;
        }
        Ok(())
    }

    fn finish(&mut self) -> Result<(), u64> {
        self.validate_chunk(&[], true)
    }
}

/// The first line that is not text in the encoding of the input: UTF-16
/// when the input starts with its byte order mark, otherwise UTF-8.
fn invalid_line(mut input: impl Read) -> io::Result<Option<u64>> {
    let mut validator = StreamingTextValidator::new();
    let mut buffer = [0; 8192];
    loop {
        let count = input.read(&mut buffer)?;
        if count == 0 {
            break;
        }
        if let Err(line) = validator.validate_chunk(&buffer[..count], false) {
            return Ok(Some(line));
        }
    }
    Ok(validator.finish().err())
}

/// Copy while validating. At most one chunk and one incomplete character or
/// code unit are held in memory; the copied bytes go directly to the output.
fn copy_validating(mut input: impl Read, mut output: impl Write) -> io::Result<Option<u64>> {
    let mut validator = StreamingTextValidator::new();
    let mut buffer = [0; 8192];
    loop {
        let count = input.read(&mut buffer)?;
        if count == 0 {
            break;
        }
        if let Err(line) = validator.validate_chunk(&buffer[..count], false) {
            return Ok(Some(line));
        }
        output.write_all(&buffer[..count])?;
    }
    if let Err(line) = validator.finish() {
        return Ok(Some(line));
    }
    output.flush()?;
    Ok(None)
}

predicates! {
    /// copy_text_validating(+Input, +Output, -Line): Line is 0 when the copy is text.
    #[module("$sent_text")]
    semidet fn copy_text_validating(context, input_term, output_term, line_term) {
        let input: ReadablePrologStream = input_term.get_ex()?;
        let output: WritablePrologStream = output_term.get_ex()?;
        let line = context.try_or_die_generic(copy_validating(input, output))?;
        line_term.unify(line.unwrap_or(0))
    }

    /// decode_octets(+Octets, -Result): text(String) or invalid_line(Line).
    #[module("$sent_text")]
    semidet fn decode_octets(context, octets_term, result_term) {
        let bytes: Vec<u8> = octets_term.get_ex()?;
        match decode_utf8(bytes) {
            Ok(text) => result_term.unify(&term!{context: text(#text)}?),
            Err(line) => result_term.unify(&term!{context: invalid_line(#line)}?),
        }
    }

    /// octets_invalid_line(+Octets, -Line): fails when the octets are UTF-8.
    #[module("$sent_text")]
    semidet fn octets_invalid_line(_context, octets_term, line_term) {
        let bytes: Vec<u8> = octets_term.get_ex()?;
        match decode_utf8(bytes) {
            Ok(_) => Err(PrologError::Failure),
            Err(line) => line_term.unify(line),
        }
    }
}

pub fn register() {
    register_copy_text_validating();
    register_decode_octets();
    register_octets_invalid_line();
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Cursor;

    fn line_of(bytes: &[u8]) -> Option<u64> {
        invalid_line(bytes).unwrap()
    }

    fn line_in_chunks(bytes: &[u8], size: usize) -> Option<u64> {
        let mut validator = StreamingTextValidator::new();
        for chunk in bytes.chunks(size) {
            if let Err(line) = validator.validate_chunk(chunk, false) {
                return Some(line);
            }
        }
        validator.finish().err()
    }

    fn utf16(text: &str, mark: [u8; 2], bytes: fn(u16) -> [u8; 2]) -> Vec<u8> {
        mark.into_iter()
            .chain(text.encode_utf16().flat_map(bytes))
            .collect()
    }

    #[test]
    fn utf8_text_has_no_invalid_line() {
        assert_eq!(line_of(b""), None);
        assert_eq!(line_of("name\nBröd €\n".as_bytes()), None);
        assert_eq!(line_of("\u{feff}name\nBröd".as_bytes()), None);
    }

    #[test]
    fn the_first_line_with_other_bytes_is_named() {
        assert_eq!(line_of(b"Br\xf6d"), Some(1));
        assert_eq!(line_of(b"name\r\nplain\r\nBr\xf6d\r\nBr\xf6d"), Some(3));
        assert_eq!(line_of(b"\n\n\xe2\x82"), Some(3));
        assert_eq!(line_of(b"a\n\xe2\n\x82\xac"), Some(2));
    }

    #[test]
    fn a_byte_order_mark_selects_utf16() {
        let text = "name\nBröd 𝄞\n";
        assert_eq!(line_of(&utf16(text, UTF16_LE_MARK, u16::to_le_bytes)), None);
        assert_eq!(line_of(&utf16(text, UTF16_BE_MARK, u16::to_be_bytes)), None);
    }

    #[test]
    fn broken_utf16_is_named_by_its_line() {
        let mut incomplete = utf16("a\nb", UTF16_LE_MARK, u16::to_le_bytes);
        incomplete.push(0);
        assert_eq!(line_of(&incomplete), Some(2));
        assert_eq!(line_of(b"\xfe\xff\x00\n\xd8\x00\x00a"), Some(2));
    }

    #[test]
    fn split_input_is_validated_as_one_stream() {
        let text = utf16("name\nBröd 𝄞\n", UTF16_LE_MARK, u16::to_le_bytes);
        for size in 1..8 {
            assert_eq!(line_in_chunks("name\nBröd €\n".as_bytes(), size), None);
            assert_eq!(line_in_chunks(&text, size), None);
            assert_eq!(line_in_chunks(b"a\n\xe2\n\x82\xac", size), Some(2));
        }
    }

    #[test]
    fn copy_validates_streams_and_keeps_their_bytes() {
        let input = "name\nBröd €\n".as_bytes();
        let mut output = Vec::new();
        assert_eq!(
            copy_validating(Cursor::new(input), &mut output).unwrap(),
            None
        );
        assert_eq!(output, input);

        let mut refused = Vec::new();
        assert_eq!(
            copy_validating(Cursor::new(b"a\nBr\xf6d".as_slice()), &mut refused).unwrap(),
            Some(2)
        );
    }

    #[test]
    fn octets_decode_as_utf8_or_name_the_line() {
        assert_eq!(decode_utf8("Bröd\n€".into()).as_deref(), Ok("Bröd\n€"));
        assert_eq!(decode_utf8(b"a\nb\n\x80".to_vec()), Err(3));
    }
}
