//! Full text finds a word however its accents were typed, and what it found
//! as typed stays found.

use crate::support::loaded;
use romacs_core::search_fold::fold;
use romacs_mail::db::eval::{Clock, matching};
use romacs_mail::db::hits::thread_matches;
use romacs_mail::db::schema::open_writer;
use romacs_mail::query::parser::parse_query;
use rusqlite::Connection;

const NOW: Clock = Clock { now: 1_800_000_000, utc_offset: 0 };

/// An index of mails 1, 2, ..., each a (sender, body).
fn index<'a>(mails: impl IntoIterator<Item = (&'a str, &'a str)>) -> (tempfile::TempDir, Connection) {
    let dir = tempfile::tempdir().unwrap();
    let mut conn = open_writer(&dir.path().join("index.sqlite")).unwrap();
    let tx = conn.transaction().unwrap();
    for (id, (from, body)) in (1..).zip(mails) {
        tx.execute(
            "INSERT INTO messages (id, message_id, name, thread_id, date, from_addr, from_name, to_addr, cc_addr, subject)
             VALUES (?1, 'm' || ?1, 'm' || ?1, 1, 0, ?2, '', '', '', '')",
            (id, from),
        )
        .unwrap();
        tx.execute("INSERT INTO fts (rowid, subject, from_addr, to_addr, body) VALUES (?1, '', ?2, '', ?3)", (id, from, body)).unwrap();
    }
    tx.commit().unwrap();
    (dir, conn)
}

/// The mails `query` finds: as a list, and as a thread opened from it marks them.
fn found(conn: &Connection, query: &str) -> Vec<i64> {
    let (fast, expr) = (loaded(conn), parse_query(query).unwrap());
    let list: Vec<i64> = matching(&fast, conn, &expr, NOW, true).unwrap().iter().map(|id| i64::try_from(id).unwrap()).collect();
    let all: Vec<i64> = conn.prepare("SELECT id FROM messages ORDER BY id").unwrap().query_map([], |row| row.get(0)).unwrap().map(Result::unwrap).collect();
    assert_eq!(thread_matches(&fast, conn, &expr, NOW, &all).unwrap(), list, "{query}");
    list
}

#[test]
fn accents_need_not_be_typed() {
    let (_dir, conn) = index([
        ("Μαρία Παππά <m@example.org>", "Καλημέρα, ο καφές είναι έτοιμος."),
        ("ΜΑΡΙΑ <n@example.org>", "ΚΑΛΗΜΕΡΑ ο καφες"),
        ("Ann <ann@example.org>", "ὁ καφὲς της Straße 한국어 がく"),
        ("Bo <bo@example.org>", "tea"),
    ]);
    for (query, mails) in [
        ("καλημερα", &[1, 2][..]),
        ("καλημέρα", &[1, 2]),
        ("ΚΑΦΕΣ", &[1, 2, 3]),
        ("\"ο καφες\"", &[1, 2, 3]),
        ("\"ο καφες ειναι\"", &[1]),
        ("\"καφες ο\"", &[]),
        ("ετοι*", &[1]),
        ("from:μαρ", &[1, 2]),
        ("from:\"μαρια παπ\"", &[1]),
        ("subject:καφες", &[]),
        // An accented word leaves out what it finds.
        ("not καφες", &[4]),
        ("not from:μαρια tea", &[4]),
        ("strasse", &[3]),
        // As one types: within a letter that is two when folded, and a syllable.
        ("stras*", &[3]),
        ("하*", &[3]),
        // The index splits a word at a mark, so one with a mark is asked for as
        // written, also beside a word that is not.
        ("\"strasse 한국어 がく\"", &[3]),
        // That mark makes another letter, which no prefix is within.
        ("が*", &[3]),
        ("か*", &[]),
    ] {
        assert_eq!(found(&conn, query), mails, "{query}");
    }
}

/// A generator of numbers below `n`, the same every time.
fn numbers() -> impl FnMut(usize) -> usize {
    let mut state = 7_u64;
    move |n| {
        state = state.wrapping_mul(6_364_136_223_846_793_005).wrapping_add(1_442_695_040_888_963_407);
        usize::try_from(state >> 33).unwrap() % n
    }
}

/// Every mail whose text has the phrase, letters folded, and no other; also
/// where the phrase has more spellings than are asked for unseen.
#[test]
fn phrases_are_found_as_a_plain_reading_does() {
    let spelled = [["ανω", "άνω", "ἄνω", "ἀνω"], ["οσα", "όσα", "ὅσα", "ὁσα"], ["cafe", "café", "cafè", "CAFÉ"]];
    let mut below = numbers();
    let mut text = |words: usize| (0..words).map(|_| spelled[below(3)][below(4)]).collect::<Vec<_>>().join(" ");
    let bodies: Vec<String> = (0..60).map(|_| text(7)).collect();
    let (_dir, conn) = index(bodies.iter().map(|body| ("a@example.org", body.as_str())));
    let plain = |text: &str| format!(" {} ", fold(text).into_iter().collect::<String>());
    let mut most = 0;
    for length in (1..=5).cycle().take(100) {
        let phrase = text(length);
        let mails: Vec<i64> = (1..).zip(&bodies).filter(|(_, body)| plain(body).contains(&plain(&phrase))).map(|(id, _)| id).collect();
        assert_eq!(found(&conn, &format!("\"{phrase}\"")), mails, "{phrase}");
        most = most.max(if length > 2 { mails.len() } else { 0 });
    }
    assert!(most > 1, "no long phrase was in several mails");
}

/// However many spellings the index has of a word, and of all those of a
/// phrase together, none is left out.
#[test]
fn every_spelling_is_found() {
    let vowels = ["α", "ά", "ὰ", "ἀ", "ἁ", "ἄ", "ἂ", "ἅ"];
    let spelled = (0..512).map(|n: usize| [n / 64, n / 8 % 8, n % 8].map(|at| vowels[at]).concat());
    let mut bodies: Vec<String> = spelled.map(|word| format!("{word} η {word}β")).collect();
    bodies[511].push_str(" σπάνιο");
    let (_dir, conn) = index(bodies.iter().map(|body| (body.as_str(), body.as_str())));
    let all: Vec<i64> = (1..=512).collect();
    for query in ["ααα", "ααα*", "αα*", "\"ααα η\"", "from:\"η ααα\"", "\"ααα η αααβ\"", "from:ααα", "ααα αααβ η"] {
        assert_eq!(found(&conn, query), all, "{query}");
    }
    assert_eq!(found(&conn, "\"ααα η αααβ σπανιο\""), [512]);
    assert!(found(&conn, "not ααα not \"αααβ σπανιο\"").is_empty());
    assert_eq!(found(&conn, "(not ααα) or (not \"αααβ σπανιο\")"), all[..511]);
    assert_eq!(found(&conn, "ααα not \"αααβ σπανιο\""), all[..511]);
    assert_eq!(found(&conn, "subject:ααα or \"αααβ σπανιο\""), [512]);
}

/// What is typed becomes words as mails do: a newer emoji is in the word.
#[test]
fn words_are_as_in_the_index() {
    let (_dir, conn) = index(["foo🫖bar", "foo bar", "foo☕bar", "x καφές🫖", "5 μm καφές"].map(|body| ("a@example.org", body)));
    for (query, mails) in [
        ("foo🫖bar", &[1][..]),
        ("not foo🫖bar", &[2, 3, 4, 5]),
        ("foo☕bar", &[2, 3]),
        ("καφες🫖", &[4]),
        ("x καφες", &[]),
        // The micro sign, which the index has as the letter.
        ("\"µm καφες\"", &[5]),
    ] {
        assert_eq!(found(&conn, query), mails, "{query}");
    }
}

/// One `MATCH` for all of many words could not be stopped: they are asked in
/// parts, and all of them count.
#[test]
fn many_words_are_asked_in_parts() {
    let words: Vec<String> = (0..1200).map(|n| format!("word{n}")).collect();
    let bodies = [words.join(" "), words[..1199].join(" "), "word1199".into(), "none".into()];
    let (_dir, conn) = index(bodies.iter().map(|body| ("a@example.org", body.as_str())));
    assert_eq!(found(&conn, &words.join(" ")), [1]);
    assert_eq!(found(&conn, &words.join(" or ")), [1, 2, 3]);
    assert_eq!(found(&conn, &format!("not ({})", words.join(" or "))), [4]);
}

/// A character that folds to nothing is an accent, but the index has newer
/// ones as letters: such a word is asked for as it is written.
#[test]
fn what_folds_to_nothing_can_be_typed() {
    let marks: Vec<char> = ('\0'..=char::MAX).filter(|&c| fold(c.encode_utf8(&mut [0; 4])).is_empty()).collect();
    let bodies: Vec<String> = marks.iter().map(|mark| format!("{mark} a{mark} hello {mark}")).collect();
    let (_dir, conn) = index(bodies.iter().map(|body| ("a@example.org", body.as_str())));
    let fast = loaded(&conn);
    let mut kept = 0;
    for mark in &marks {
        for phrase in [format!("x{mark}"), format!("a{mark}"), format!("hello {mark}")] {
            let phrase = format!("\"{phrase}\"");
            let own: Vec<usize> = conn.prepare_cached("SELECT rowid FROM fts WHERE fts MATCH ?1").unwrap()
                .query_map([&phrase], |row| row.get::<_, u32>(0)).unwrap().map(|id| id.unwrap() as usize).collect();
            let found: Vec<usize> = matching(&fast, &conn, &parse_query(&phrase).unwrap(), NOW, true).unwrap().iter().collect();
            assert_eq!(found, own, "{}", phrase.escape_unicode());
            kept += usize::from(own.len() == 1);
        }
    }
    assert!(marks.len() > 500 && kept > 100, "{} {kept}", marks.len());
}
