//! The scanner against the terminal's own parser on random streams.

use alacritty_terminal::vte::{Parser, Perform};

use super::{CODES, Scanner};

/// The codes that Romacs reads, as the terminal's own parser finds them.
#[derive(Default)]
struct Terminal {
    byte: u8,
    found: Vec<String>,
}

impl Perform for Terminal {
    fn osc_dispatch(&mut self, params: &[&[u8]], _bell: bool) {
        // What a program takes back is dropped here, not there.
        if params.len() > 1 && CODES.contains(&params[0]) && !matches!(self.byte, 0x18 | 0x1a) {
            self.found.push(String::from_utf8_lossy(&params.join(&b';')).into_owned());
        }
    }
}

fn read(scanner: &mut Scanner, mut bytes: &[u8]) -> Vec<String> {
    let mut found = Vec::new();
    while let Some((end, payload)) = scanner.scan(bytes) {
        found.push(String::from_utf8(payload).unwrap());
        bytes = &bytes[end..];
    }
    found
}

/// Programs that are interrupted anywhere. The strings that tmux passes on
/// are left out, as those are not read alike.
#[test]
fn scanner_finds_what_the_terminal_does_however_programs_are_cut() {
    let pieces = [
        "\x1b]7;file:///a\x07",
        "\x1b]133;A\x1b\\",
        "\x1b]133;D;1\x07",
        "\x1b]0;title\x07",
        "\x1b_Ga=T,m=1;AAAA\x1b\\",
        "\x1b_K;other\x1b\\",
        "\x1b^pm\x1b\\",
        "\x1bXsos\x1b\\",
        "\x1b[1;32m",
        "\x1b[16t",
        "\x1b(B",
        "\x1b",
        "^C\r\n",
        "$ ",
        "\x18",
        "\r\n",
        "]133;C\x07",
    ];
    let mut dice = 1u64;
    let mut roll = |sides: usize| {
        dice = dice.wrapping_mul(6_364_136_223_846_793_005).wrapping_add(1_442_695_040_888_963_407);
        usize::try_from(dice >> 33).unwrap() % sides
    };
    for _ in 0..20_000 {
        let mut stream = String::new();
        for _ in 0..12 {
            let piece = pieces[roll(pieces.len())];
            stream += if roll(2) == 0 { piece } else { &piece[..=roll(piece.len())] };
        }
        // The scanner waits for what follows an escape.
        stream.push('$');
        let (mut parser, mut terminal) = (Parser::new(), Terminal::default());
        for byte in stream.bytes() {
            terminal.byte = byte;
            parser.advance(&mut terminal, &[byte]);
        }
        let mut scanner = Scanner::default();
        let (first, rest) = stream.as_bytes().split_at(roll(stream.len()));
        let found = [first, rest].into_iter().flat_map(|chunk| read(&mut scanner, chunk));
        // The decoder does what the terminal does to these.
        let found: Vec<_> = found.map(|payload| payload.replace(char::is_control, "")).collect();
        assert_eq!(found, terminal.found, "{stream:?}");
    }
}
