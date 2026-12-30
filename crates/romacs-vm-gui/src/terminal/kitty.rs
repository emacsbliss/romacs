//! Direct Kitty graphics commands. No file or shared memory inputs.

use base64::Engine;
use base64::alphabet::STANDARD;
use base64::engine::{DecodePaddingMode, GeneralPurpose, GeneralPurposeConfig};

pub(super) const MAX_TERMINAL_IMAGE_BYTES: usize = 160_000_000;
pub(super) const MAX_IMAGES: usize = 4096;
pub(super) const MAX_CELLS: usize = 65_536;
const HEADER: usize = 1024;
/// The protocol asks for 4,096. kitten icat sends this much.
const CHUNK: usize = 131_072;
pub(super) const MAX_APC: usize = HEADER + 1 + CHUNK;
pub(super) const INVALID: &str = "EINVAL:invalid graphics command";
pub(super) const LIMIT: &str = "E2BIG:image limit exceeded";
pub(super) const UNSUPPORTED: &str = "ENOTSUP:unsupported graphics command";

pub(super) type Result<T> = std::result::Result<T, &'static str>;

pub(super) fn raster_bytes(width: u32, height: u32) -> Result<usize> {
    if !(1..=10_000).contains(&width) || !(1..=10_000).contains(&height) {
        return Err(LIMIT);
    }
    width
        .checked_mul(height)
        .and_then(|n| n.checked_mul(4))
        .map(|n| n as usize)
        .filter(|&n| n <= MAX_TERMINAL_IMAGE_BYTES)
        .ok_or(LIMIT)
}

pub(super) fn inside([x, y, w, h]: [u32; 4], width: u32, height: u32) -> bool {
    w > 0
        && h > 0
        && x.checked_add(w).is_some_and(|end| end <= width)
        && y.checked_add(h).is_some_and(|end| end <= height)
}

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct Address {
    pub id: u32,
    pub placement: u32,
    quiet: u32,
}

impl Address {
    pub(super) fn reply(self, result: Result<()>) -> Option<String> {
        if self.id == 0 || self.quiet == 2 || (self.quiet == 1 && result.is_ok()) {
            return None;
        }
        let placement = if self.placement == 0 { String::new() } else { format!(",p={}", self.placement) };
        let status = result.err().unwrap_or("OK");
        Some(format!("\x1b_Gi={}{placement};{status}\x1b\\", self.id))
    }
}

/// How the transmitted bytes hold an image.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Encoding {
    Raw { width: u32, height: u32, rgb: bool, zlib: bool },
    Png,
}

/// Where and how large to show an image. Zero means not given.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct Placement {
    pub source: [u32; 4],
    pub columns: u32,
    pub rows: u32,
    pub offset: [u32; 2],
    /// Leave the cursor and the screen where they are.
    pub still: bool,
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum Action {
    Query(Encoding),
    Transmit { encoding: Encoding, place: Option<Placement> },
    Continue,
    /// Frames and their control. Only the first image of an animation is shown.
    Animate,
    Place(Placement),
    Delete { visible: bool, free: bool },
}

pub(super) struct Command<'a> {
    pub address: Address,
    pub action: Result<Action>,
    pub more: bool,
    pub payload: &'a [u8],
}

fn number(bytes: &[u8]) -> Result<u32> {
    if !bytes.iter().all(u8::is_ascii_digit) {
        return Err(INVALID);
    }
    std::str::from_utf8(bytes).map_err(|_| INVALID)?.parse().map_err(|_| INVALID)
}

#[derive(Default)]
struct Fields<'a> {
    values: std::collections::BTreeMap<u8, &'a [u8]>,
    address: Address,
}

impl<'a> Fields<'a> {
    fn read(&mut self, header: &'a [u8]) -> Result<()> {
        let mut valid = true;
        for field in header.split(|&b| b == b',') {
            let [key, b'=', value @ ..] = field else {
                valid = false;
                continue;
            };
            valid &= !value.is_empty() && self.values.insert(*key, value).is_none();
        }
        self.address.quiet = self.optional(b'q', 0)?;
        self.address.id = self.optional(b'i', 0)?;
        self.optional(b'I', 0)?;
        let placement = self.optional(b'p', 0)?;
        self.address.placement = if self.address.id == 0 { 0 } else { placement };
        if header.len() > HEADER {
            return Err(LIMIT);
        }
        if !valid || self.address.quiet > 2 {
            return Err(INVALID);
        }
        Ok(())
    }

    fn optional(&self, key: u8, default: u32) -> Result<u32> {
        self.values.get(&key).map_or(Ok(default), |v| number(v))
    }

    fn only(&self, keys: &[u8]) -> Result<()> {
        self.values.keys().all(|key| keys.contains(key)).then_some(()).ok_or(UNSUPPORTED)
    }

    fn action(&self, payload: &[u8], more: bool) -> Result<Action> {
        if payload.len() > CHUNK {
            return Err(LIMIT);
        }
        let action = self.values.get(&b'a').copied();
        let transmits = matches!(action, None | Some(b"t" | b"T"));
        if transmits && self.only(b"aqm").is_ok() {
            return Ok(Action::Continue);
        }
        let named = if self.address.id == 0 { Err(INVALID) } else { Ok(()) };
        match action {
            Some(b"f" | b"a") => Ok(Action::Animate),
            Some(b"d") if payload.is_empty() => self.delete(),
            Some(b"T") => Ok(Action::Transmit { encoding: self.encoding()?, place: Some(self.placement()?) }),
            Some(b"t") | None => {
                named?;
                Ok(Action::Transmit { encoding: self.encoding()?, place: None })
            }
            Some(b"q") => {
                named?;
                let encoding = self.encoding()?;
                if more { Err(INVALID) } else { Ok(Action::Query(encoding)) }
            }
            Some(b"p") if payload.is_empty() => {
                named?;
                self.only(b"aqipIxywhcrXYzC")?;
                Ok(Action::Place(self.placement()?))
            }
            _ => Err(UNSUPPORTED),
        }
    }

    fn encoding(&self) -> Result<Encoding> {
        self.only(b"aqipImtfosvSxywhcrXYzC")?;
        self.optional(b'S', 0)?;
        if self.values.get(&b't').is_some_and(|&medium| medium != b"d") {
            return Err(UNSUPPORTED);
        }
        let zlib = match self.values.get(&b'o').copied() {
            None => false,
            Some(b"z") => true,
            Some(_) => return Err(UNSUPPORTED),
        };
        let (width, height) = (self.optional(b's', 0)?, self.optional(b'v', 0)?);
        match self.optional(b'f', 32)? {
            format @ (24 | 32) => Ok(Encoding::Raw { width, height, rgb: format == 24, zlib }),
            100 if !zlib => Ok(Encoding::Png),
            _ => Err(UNSUPPORTED),
        }
    }

    fn placement(&self) -> Result<Placement> {
        // A cell has one image, so z only needs validation.
        if let Some(z) = self.values.get(&b'z') {
            std::str::from_utf8(z).map_err(|_| INVALID)?.parse::<i32>().map_err(|_| INVALID)?;
        }
        let given = |key| self.optional(key, 0);
        Ok(Placement {
            source: [given(b'x')?, given(b'y')?, given(b'w')?, given(b'h')?],
            columns: given(b'c')?,
            rows: given(b'r')?,
            offset: [given(b'X')?, given(b'Y')?],
            still: given(b'C')? == 1,
        })
    }

    fn delete(&self) -> Result<Action> {
        let selector = self.values.get(&b'd').copied().unwrap_or(b"a");
        let visible = match selector {
            b"a" | b"A" => {
                self.only(b"aqd")?;
                true
            }
            b"i" | b"I" if self.address.id != 0 => {
                self.only(b"aqdip")?;
                false
            }
            _ => return Err(UNSUPPORTED),
        };
        Ok(Action::Delete { visible, free: selector[0].is_ascii_uppercase() })
    }
}

/// One chunk's bytes. A partial last group ends the data, padded or not.
pub(super) fn decode(payload: &[u8]) -> Result<Vec<u8>> {
    const ANY_PADDING: GeneralPurpose = GeneralPurpose::new(
        &STANDARD,
        GeneralPurposeConfig::new().with_decode_padding_mode(DecodePaddingMode::Indifferent),
    );
    ANY_PADDING.decode(payload).map_err(|_| INVALID)
}

/// Whether more data may follow PAYLOAD.
pub(super) fn whole_groups(payload: &[u8]) -> bool {
    payload.len().is_multiple_of(4) && !payload.ends_with(b"=")
}

pub(super) fn parse(bytes: &[u8]) -> Command<'_> {
    let (header, payload) =
        bytes.iter().position(|&b| b == b';').map_or((bytes, &[][..]), |at| (&bytes[..at], &bytes[at + 1..]));
    let mut fields = Fields::default();
    let mut more = false;
    let action = fields.read(header).and_then(|()| {
        more = match fields.optional(b'm', 0)? {
            0 => false,
            1 => true,
            _ => return Err(INVALID),
        };
        fields.action(payload, more)
    });
    Command { address: fields.address, action, more, payload }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn action(header: &str) -> Result<Action> {
        parse(format!("{header};AQID").as_bytes()).action
    }

    #[test]
    fn recorded_programs_start_and_continue_their_transmissions() {
        let raw = |width, height, rgb, zlib| Encoding::Raw { width, height, rgb, zlib };
        let natural = Placement::default();
        let sized = |columns, rows| Placement { columns, rows, ..natural };
        let still = Placement { still: true, ..natural };
        for (header, encoding, place) in [
            ("a=T,q=2,f=100,m=1,s=300,v=200", Encoding::Png, natural),
            ("a=T,q=2,f=100,s=303,v=201,X=3", Encoding::Png, Placement { offset: [3, 0], ..natural }),
            ("a=T,q=2,f=24,o=z,C=1,s=200,v=133,z=-1", raw(200, 133, true, true), still),
            ("a=T,q=2,f=24,o=z,s=120,v=80,I=462418998", raw(120, 80, true, true), natural),
            ("f=32,a=T,t=d,s=300,v=200,c=72,r=23,m=1", raw(300, 200, false, false), sized(72, 23)),
            ("a=T,f=32,s=400,v=280,c=40,r=14,m=1,q=2", raw(400, 280, false, false), sized(40, 14)),
            ("a=T,i=2594079617,q=2,f=100,m=0", Encoding::Png, natural),
        ] {
            assert_eq!(action(header), Ok(Action::Transmit { encoding, place: Some(place) }), "{header}");
        }
        for header in ["a=T,q=2,m=1", "a=T,q=2", "q=2,m=0", "m=1", "a=t,m=0"] {
            assert_eq!(action(header), Ok(Action::Continue), "{header}");
        }
        for header in ["a=f,q=2,f=24,o=z,s=120,v=80,c=1,I=462418998,z=200", "a=a,v=1,r=1,I=4,z=200", "a=f,m=1"] {
            assert_eq!(action(header), Ok(Action::Animate), "{header}");
        }
    }

    #[test]
    fn what_cannot_be_drawn_is_refused_before_its_pixels() {
        for (header, error) in [
            ("a=T,f=100,o=z", UNSUPPORTED),
            ("a=T,U=1,f=32,s=1,v=1", UNSUPPORTED),
            ("a=q,i=1,f=24,t=s,s=1,v=1,S=19", UNSUPPORTED),
            ("a=q,i=1,f=24,s=1,v=1,m=1", INVALID),
            ("a=T,f=24,s=1,v=1,S=x", INVALID),
            ("a=t,f=24,s=1,v=1", INVALID),
        ] {
            assert_eq!(action(header), Err(error), "{header}");
        }
        assert_eq!(parse(b"a=p,p=3").address.placement, 0);
    }

    #[test]
    fn chunks_take_icats_size_and_either_padding() {
        let chunk = |len| format!("m=1;{}", "A".repeat(len));
        assert_eq!(parse(chunk(131_072).as_bytes()).action, Ok(Action::Continue));
        assert_eq!(parse(chunk(131_073).as_bytes()).action, Err(LIMIT));
        assert_eq!(decode(b"AQI"), Ok(vec![1, 2]));
        assert_eq!(decode(b"AQI="), Ok(vec![1, 2]));
        // Bits past the last byte are damage, not data.
        assert_eq!(decode(b"AQJ"), Err(INVALID));
        assert_eq!([&b"AQID"[..], b"AQI", b"AQI=", b""].map(whole_groups), [true, false, false, true]);
    }
}
