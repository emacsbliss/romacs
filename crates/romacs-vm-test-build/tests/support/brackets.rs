use super::rust_tokens::Token;

/// The matching close of each bracket opened at an index.
pub fn matches(toks: &[Token]) -> Vec<Option<usize>> {
    let mut close = vec![None; toks.len()];
    let mut open = vec![];
    for (i, t) in toks.iter().enumerate() {
        match t {
            Token::Punct('(' | '[' | '{') => open.push(i),
            Token::Punct(')' | ']' | '}') => {
                if let Some(o) = open.pop() {
                    close[o] = Some(i);
                }
            }
            _ => {}
        }
    }
    close
}
