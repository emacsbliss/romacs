//! Direct Kitty graphics commands. No file, shared memory or compressed inputs.

use base64::{Engine, engine::general_purpose::STANDARD};

pub(super) const MAX_TERMINAL_IMAGE_BYTES: usize = 160_000_000;
pub(super) const MAX_IMAGES: usize = 4096;
pub(super) const MAX_CELLS: usize = 65_536;
const HEADER: usize = 1024;
const CHUNK: usize = 4096;
pub(super) const MAX_APC: usize = HEADER + 1 + CHUNK;
pub(super) const INVALID: &str = "EINVAL:invalid graphics command";
pub(super) const LIMIT: &str = "E2BIG:image limit exceeded";
const UNSUPPORTED: &str = "ENOTSUP:unsupported graphics command";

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

#[derive(Debug)]
pub(super) struct Format {
    pub width: u32,
    pub height: u32,
    pub rgb: bool,
}

#[derive(Debug)]
pub(super) enum Action {
    Query,
    Upload(Format),
    Continue,
    Place([u32; 4]),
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
        self.address.placement = self.optional(b'p', 0)?;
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
        if action.is_none() && self.values.contains_key(&b'm') && self.only(b"mq").is_ok() {
            return Ok(Action::Continue);
        }
        if action == Some(b"d") && payload.is_empty() {
            return self.delete();
        }
        if self.address.id == 0 {
            return Err(INVALID);
        }
        match action {
            Some(b"p") if payload.is_empty() => self.place(),
            Some(b"q" | b"t") | None => {
                self.only(b"aqitfsvm")?;
                let format = self.format()?;
                if action == Some(b"q") {
                    let bytes = decode(payload)?;
                    if more || bytes.len() != format.raw_bytes()? {
                        return Err(INVALID);
                    }
                    Ok(Action::Query)
                } else {
                    Ok(Action::Upload(format))
                }
            }
            _ => Err(UNSUPPORTED),
        }
    }

    fn format(&self) -> Result<Format> {
        if self.values.get(&b't').is_some_and(|&medium| medium != b"d") {
            return Err(UNSUPPORTED);
        }
        let rgb = match self.optional(b'f', 32)? {
            24 => true,
            32 => false,
            _ => return Err(UNSUPPORTED),
        };
        Ok(Format { width: self.optional(b's', 0)?, height: self.optional(b'v', 0)?, rgb })
    }

    fn place(&self) -> Result<Action> {
        self.only(b"aqipxywhcrzC")?;
        // A cell has one image, so z only needs validation.
        if let Some(z) = self.values.get(&b'z') {
            std::str::from_utf8(z).map_err(|_| INVALID)?.parse::<i32>().map_err(|_| INVALID)?;
        }
        if self.address.placement == 0 || !b"crC".iter().all(|k| self.values.get(k).copied() == Some(b"1")) {
            return Err(UNSUPPORTED);
        }
        Ok(Action::Place([
            self.optional(b'x', 0)?,
            self.optional(b'y', 0)?,
            self.optional(b'w', 0)?,
            self.optional(b'h', 0)?,
        ]))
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

impl Format {
    pub(super) fn raw_bytes(&self) -> Result<usize> {
        let len = raster_bytes(self.width, self.height)?;
        Ok(if self.rgb { len / 4 * 3 } else { len })
    }
}

pub(super) fn decode(payload: &[u8]) -> Result<Vec<u8>> {
    STANDARD.decode(payload).map_err(|_| INVALID)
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
