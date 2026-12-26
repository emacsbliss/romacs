//! A whole XML document read as libxml2 does for `libxml-parse-xml-region`
//! (xml.c: no RECOVER, NOBLANKS, entities left unsubstituted): see
//! [`parse_document`].

use std::collections::{HashMap, HashSet};

use super::{AttrSet, Node, Probe, Stopped};

mod dtd;
mod content;
use content::line_ends;

/// Why a read stopped short of its end.
enum Stop {
    /// Not well-formed, or past a limit.
    Declined,
    /// The caller's stop callback said to.
    Stopped,
}

impl From<Stopped> for Stop {
    fn from(Stopped: Stopped) -> Self {
        Self::Stopped
    }
}

type Step<T> = Result<T, Stop>;

struct Reader<'a, 's> {
    text: &'a str,
    bytes: &'a [u8],
    at: usize,
    depth: usize,
    doc: Doc,
    /// Whether this is the document itself, not an entity's text.
    top: bool,
    probe: Probe<'s>,
}

/// Elements nested deeper than this end the read, as in libxml2, so a
/// hostile document cannot exhaust the native stack.
const MAX_DEPTH: usize = 256;

fn space(b: u8) -> bool {
    matches!(b, b' ' | b'\t' | b'\r' | b'\n')
}

impl Reader<'_, '_> {
    fn peek(&self) -> Step<u8> {
        self.bytes.get(self.at).copied().ok_or(Stop::Declined)
    }

    fn starts(&self, prefix: &str) -> bool {
        self.bytes[self.at..].starts_with(prefix.as_bytes())
    }

    fn skip_space(&mut self) {
        while self.bytes.get(self.at).is_some_and(|&b| space(b)) {
            self.at += 1;
        }
    }

    /// The name at point.
    fn name(&mut self) -> Step<String> {
        self.probe.step()?;
        let start = self.at;
        let mut chars = self.text[start..].chars();
        if !chars.next().is_some_and(xml_name_start) {
            return Err(Stop::Declined);
        }
        let rest = chars.as_str();
        let end = rest.find(|c| !xml_name_char(c)).unwrap_or(rest.len());
        self.at = self.text.len() - rest.len() + end;
        Ok(self.text[start..self.at].to_string())
    }

    /// The element whose `<` is at point.
    fn element(&mut self) -> Step<Node> {
        self.depth += 1;
        if self.depth > MAX_DEPTH {
            return Err(Stop::Declined);
        }
        self.doc.enter_element();
        let node = self.element_body();
        self.doc.leave_element();
        self.depth -= 1;
        node
    }

    fn element_body(&mut self) -> Step<Node> {
        self.at += 1;
        let name = self.name()?;
        let mut attrs = AttrSet::default();
        loop {
            self.skip_space();
            match self.peek()? {
                b'/' => {
                    self.at += 1;
                    if self.peek()? != b'>' { return Err(Stop::Declined); }
                    self.at += 1;
                    let (name, attrs) = self.resolve(name, attrs.items);
                    return Ok(Node::Element { name, attrs, children: Vec::new() });
                }
                b'>' => {
                    self.at += 1;
                    let (resolved, attrs) = self.resolve(name.clone(), attrs.items);
                    let children = self.content(Some((&name, &resolved)))?;
                    return Ok(Node::Element { name: resolved, attrs, children });
                }
                _ => {
                    let (attr, value) = self.attribute(&name, &attrs)?;
                    attrs.push(attr, value);
                }
            }
        }
    }

    fn attribute(&mut self, element: &str, others: &AttrSet) -> Step<(String, String)> {
        let attr = self.name()?;
        self.skip_space();
        if self.peek()? != b'=' { return Err(Stop::Declined); }
        self.at += 1;
        self.skip_space();
        let quote = self.peek()?;
        if quote != b'"' && quote != b'\'' { return Err(Stop::Declined); }
        self.at += 1;
        let start = self.at;
        let len = self.bytes[start..].iter().position(|&b| b == quote).ok_or(Stop::Declined)?;
        if others.contains(&attr) { return Err(Stop::Declined); }
        let value = self.attribute_value(element, &attr, start + len)?;
        self.at = start + len + 1;
        match self.peek()? {
            b if space(b) || matches!(b, b'/' | b'>') => Ok((attr, value)),
            _ => Err(Stop::Declined),
        }
    }

    /// The end tag at point, which closes the element NAME.
    fn end_tag(&mut self, name: &str) -> Step<()> {
        self.at += 2;
        let end = self.name()?;
        self.skip_space();
        if self.peek()? != b'>' {
            return Err(Stop::Declined);
        }
        self.at += 1;
        if end == name { Ok(()) } else { Err(Stop::Declined) }
    }
}

/// libxml2's entities nested deeper than this end the document.
const MAX_ENTITY_DEPTH: usize = 19;
/// Content models nested deeper than this end it too.
const MAX_MODEL_DEPTH: usize = 256;
/// parser.c's `XML_ENT_FIXED_COST`, `XML_PARSER_ALLOWED_EXPANSION` and
/// `XML_MAX_AMPLIFICATION_DEFAULT`.
const ENTITY_FIXED_COST: u64 = 20;
const ALLOWED_EXPANSION: u64 = 1_000_000;
const MAX_AMPLIFICATION: u64 = 5;

/// XML 1.0's Char.
fn xml_char(c: char) -> bool {
    matches!(c, '\t' | '\n' | '\r' | '\u{20}'..='\u{D7FF}' | '\u{E000}'..='\u{FFFD}' | '\u{10000}'..)
}

/// XML 1.0 fifth edition's `NameStartChar`.
fn xml_name_start(c: char) -> bool {
    matches!(c, ':' | '_' | 'a'..='z' | 'A'..='Z' | '\u{C0}'..='\u{D6}' | '\u{D8}'..='\u{F6}' | '\u{F8}'..='\u{2FF}'
             | '\u{370}'..='\u{37D}' | '\u{37F}'..='\u{1FFF}' | '\u{200C}'..='\u{200D}' | '\u{2070}'..='\u{218F}'
             | '\u{2C00}'..='\u{2FEF}' | '\u{3001}'..='\u{D7FF}' | '\u{F900}'..='\u{FDCF}' | '\u{FDF0}'..='\u{FFFD}'
             | '\u{10000}'..='\u{EFFFF}')
}

/// XML 1.0 fifth edition's `NameChar`.
fn xml_name_char(c: char) -> bool {
    xml_name_start(c) || matches!(c, '-' | '.' | '0'..='9' | '\u{B7}' | '\u{300}'..='\u{36F}' | '\u{203F}'..='\u{2040}')
}

fn predefined(name: &str) -> Option<char> {
    Some(match name {
        "lt" => '<',
        "gt" => '>',
        "amp" => '&',
        "apos" => '\'',
        "quot" => '"',
        _ => return None,
    })
}

/// NAME's prefix and local part when it has the form PREFIX:LOCAL, with no
/// second colon; libxml2 keeps any other name whole.
fn qname(name: &str) -> Option<(&str, &str)> {
    let (prefix, local) = name.split_once(':')?;
    let start = local.chars().next()?;
    (!prefix.is_empty() && xml_name_start(start) && !local.contains(':')).then_some((prefix, local))
}

/// A general entity of the internal subset.
#[derive(Clone)]
enum Entity {
    /// Its replacement text: character references replaced, others kept.
    Internal(String),
    /// SYSTEM or PUBLIC, never read (NONET, and no NOENT).
    External,
    Unparsed,
}

/// xml:space while an element is read, libxml2's `ctxt->space`.
#[derive(Clone, Copy, PartialEq)]
enum Space {
    /// The default: blank runs are judged.
    Unset,
    /// The element has kept text, so its blank runs are all kept.
    Text,
    Preserve,
    Default,
}

/// What a read keeps beyond one element.
#[derive(Default)]
struct Doc {
    entities: HashMap<String, Entity>,
    parameters: HashMap<String, Option<String>>,
    /// Whether an element's declared content is mixed (xmlIsMixedElement).
    mixed: HashMap<String, bool>,
    /// ELEMENT\0ATTRIBUTE names declared with a type other than CDATA.
    tokenized: HashSet<String>,
    /// An undefined entity is then no error: the external subset or a
    /// parameter entity may define it.
    external: bool,
    standalone: bool,
    /// Entities proven well-formed, in content and in attributes, and those
    /// being checked or expanded, never more than `MAX_ENTITY_DEPTH`.
    content_ok: HashSet<String>,
    attribute_ok: HashSet<String>,
    checking: Vec<String>,
    /// xmlParserEntityCheck's account: what each checked entity expands to,
    /// what the references so far came to, and the input consumed so far.
    expanded: HashMap<String, u64>,
    cost: u64,
    consumed: u64,
    space: Vec<Space>,
    /// The number of open declarations of each namespace prefix, and the
    /// prefixes each open element declared.
    prefixes: HashMap<String, usize>,
    declared: Vec<Vec<String>>,
}

impl Doc {
    fn enter_element(&mut self) {
        let inherited = match self.space.last() {
            None | Some(Space::Text) => Space::Unset,
            Some(&space) => space,
        };
        self.space.push(inherited);
        self.declared.push(Vec::new());
    }

    fn leave_element(&mut self) {
        self.space.pop();
        for prefix in self.declared.pop().unwrap_or_default() {
            if let Some(count) = self.prefixes.get_mut(&prefix) {
                *count -= 1;
            }
        }
    }

    fn bound(&self, prefix: &str) -> bool {
        prefix == "xml" || self.prefixes.get(prefix).is_some_and(|&count| count > 0)
    }

    /// Charge one reference to text of SIZE bytes to the amplification
    /// account; a document that outgrows it ends, as it does in libxml2.
    fn charge(&mut self, size: u64) -> Step<()> {
        self.cost = self.cost.saturating_add(size + ENTITY_FIXED_COST);
        if self.cost > ALLOWED_EXPANSION && self.cost / MAX_AMPLIFICATION > self.consumed { Err(Stop::Declined) } else { Ok(()) }
    }

    /// An undefined entity is fatal unless something unread may define it.
    fn undefined_is_fatal(&self) -> bool {
        self.standalone || !self.external
    }
}

/// A reference at point: a character, or an entity's name.
enum Reference {
    Char(char),
    Named(String),
}

/// The nodes of the document TEXT at top level, as libxml2 reads it with
/// xml.c's options; None when it is not well-formed.
///
/// # Errors
/// `Stopped` when STOP, asked as the read goes, says to.
pub fn parse_document(text: &str, stop: &mut impl FnMut() -> bool) -> Result<Option<Vec<Node>>, Stopped> {
    let text = text.strip_prefix('\u{FEFF}').unwrap_or(text);
    let mut probe = Probe::new(stop);
    for c in text.chars() {
        probe.step()?;
        if !xml_char(c) { return Ok(None); }
    }
    let mut reader = Reader { text, bytes: text.as_bytes(), at: 0, depth: 0, doc: Doc::default(), top: true, probe };
    match reader.document() {
        Ok(nodes) => Ok(Some(nodes)),
        Err(Stop::Stopped) => Err(Stopped),
        Err(Stop::Declined) => Ok(None),
    }
}

impl Reader<'_, '_> {
    fn at_end(&self) -> bool {
        self.at >= self.bytes.len()
    }

    /// PREFIX at point, passed; a Stop otherwise.
    fn expect(&mut self, prefix: &str) -> Step<()> {
        if !self.starts(prefix) {
            return Err(Stop::Declined);
        }
        self.at += prefix.len();
        Ok(())
    }

    /// Space at point, which must be there.
    fn required_space(&mut self) -> Step<()> {
        let start = self.at;
        self.skip_space();
        if self.at == start { Err(Stop::Declined) } else { Ok(()) }
    }

    /// F run over TEXT, with this read's document.
    fn nested<'a, T>(&mut self, text: &'a str, f: impl FnOnce(&mut Reader<'a, '_>) -> Step<T>) -> Step<T> {
        self.note_consumed();
        let probe = Probe::new(&mut *self.probe.stop);
        let mut sub = Reader { text, bytes: text.as_bytes(), at: 0, depth: self.depth, doc: std::mem::take(&mut self.doc), top: false, probe };
        let result = f(&mut sub);
        self.doc = sub.doc;
        result
    }

    fn document(&mut self) -> Step<Vec<Node>> {
        if self.starts("<?xml") && self.bytes.get(5).copied().is_some_and(space) {
            self.xml_declaration()?;
        }
        let (mut nodes, mut doctype, mut root) = (Vec::new(), false, false);
        loop {
            self.probe.step()?;
            self.skip_space();
            if self.at_end() {
                return if root { Ok(nodes) } else { Err(Stop::Declined) };
            }
            if self.starts("<!--") {
                nodes.push(self.comment()?);
            } else if self.starts("<?") {
                nodes.push(self.processing_instruction()?);
            } else if self.starts("<!DOCTYPE") && !doctype && !root {
                self.doctype()?;
                doctype = true;
                nodes.push(Node::Other);
            } else if self.starts("<") && !self.starts("<!") && !root {
                nodes.push(self.element()?);
                root = true;
            } else {
                return Err(Stop::Declined);
            }
        }
    }

    /// `=` and a quoted value made of what ACCEPT takes.
    fn declared_value(&mut self, accept: impl Fn(u8) -> bool) -> Step<String> {
        self.skip_space();
        self.expect("=")?;
        self.skip_space();
        let quote = self.peek()?;
        if quote != b'"' && quote != b'\'' {
            return Err(Stop::Declined);
        }
        self.at += 1;
        let start = self.at;
        while self.peek()? != quote {
            if !accept(self.peek()?) {
                return Err(Stop::Declined);
            }
            self.at += 1;
        }
        self.at += 1;
        Ok(self.text[start..self.at - 1].to_string())
    }

    fn xml_declaration(&mut self) -> Step<()> {
        self.at += 5;
        self.skip_space();
        self.expect("version")?;
        let version = self.declared_value(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b':' | b'-'))?;
        if !version.strip_prefix("1.").is_some_and(|minor| minor.bytes().all(|b| b.is_ascii_digit())) {
            return Err(Stop::Declined);
        }
        let mut spaced = self.at;
        self.skip_space();
        spaced = self.at - spaced;
        if self.starts("encoding") {
            if spaced == 0 {
                return Err(Stop::Declined);
            }
            self.at += "encoding".len();
            let name = self.declared_value(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b'-'))?;
            if !name.as_bytes().first().is_some_and(u8::is_ascii_alphabetic) {
                return Err(Stop::Declined);
            }
            spaced = self.at;
            self.skip_space();
            spaced = self.at - spaced;
        }
        if self.starts("standalone") {
            if spaced == 0 {
                return Err(Stop::Declined);
            }
            self.at += "standalone".len();
            let value = self.declared_value(|b| b.is_ascii_lowercase())?;
            match value.as_str() {
                "yes" => self.doc.standalone = true,
                "no" => {}
                _ => return Err(Stop::Declined),
            }
            self.skip_space();
        }
        self.expect("?>")
    }

    fn comment(&mut self) -> Step<Node> {
        self.at += "<!--".len();
        let len = self.text[self.at..].find("--").ok_or(Stop::Declined)?;
        let body = line_ends(&self.text[self.at..self.at + len]);
        self.at += len;
        self.expect("-->")?;
        Ok(Node::Comment(body))
    }

    fn processing_instruction(&mut self) -> Step<Node> {
        self.at += "<?".len();
        if self.name()?.eq_ignore_ascii_case("xml") {
            return Err(Stop::Declined);
        }
        if !self.starts("?>") {
            self.required_space()?;
            self.at += self.text[self.at..].find("?>").ok_or(Stop::Declined)?;
        }
        self.at += "?>".len();
        Ok(Node::Other)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A stop is seen whatever makes the text long, and is not a text that
    /// is not well-formed.
    #[test]
    fn a_long_read_stops_when_asked() {
        let entity = format!("<!DOCTYPE r [<!ENTITY e \"{}\">]><r>&e;</r>", "<a/>".repeat(20_000));
        for text in [format!("<r>{}</r>", "<!-- --><?p?><![CDATA[c]]>".repeat(5_000)), entity] {
            let mut asks = 0;
            assert!(matches!(parse_document(&text, &mut || { asks += 1; false }), Ok(Some(_))));
            // Past the first pass over the characters, which asks as well.
            let mut left = text.len() / 1024 + 2;
            assert!(asks > left, "asked {asks} times");
            assert_eq!(parse_document(&text, &mut || { left -= 1; left == 0 }), Err(Stopped));
        }
    }

    #[test]
    fn a_repeated_attribute_is_declined_in_large_tags_too() {
        let read = |text: &str| parse_document(text, &mut || false).expect("never stopped");
        for n in [1, 8, 9, 30] {
            let attrs = (0..n).map(|i| format!(" a{i}='{i}'")).collect::<Vec<_>>().concat();
            let nodes = read(&format!("<r{attrs}/>")).expect("well-formed");
            let [Node::Element { attrs: kept, .. }] = nodes.as_slice() else { panic!("{n}") };
            assert_eq!(kept.len(), n);
            for i in [0, n - 1] {
                assert_eq!(read(&format!("<r{attrs} a{i}=''/>")), None, "{i} of {n}");
            }
        }
    }

    #[test]
    fn nesting_past_the_limit_is_declined() {
        let nested = |n: usize| parse_document(&format!("{}{}", "<a>".repeat(n), "</a>".repeat(n)), &mut || false);
        assert_eq!(nested(MAX_DEPTH + 1), Ok(None));
        assert!(matches!(nested(MAX_DEPTH), Ok(Some(_))));
    }
}
