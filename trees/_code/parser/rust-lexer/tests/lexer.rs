use lexer::{Location, TkType, Token, lex};

fn token(line: u32, column: u32, start: u32, end: u32, token_type: TkType, value: &str) -> Token {
    Token(Location::new("main.x", line, column, start, end), token_type, value.to_string())
}

#[test]
fn lexes_keywords_identifiers_and_integers_with_locations() {
    assert_eq!(
        lex("main.x", "let x1 42\n  foo"),
        vec![
            token(1, 0, 0, 3, TkType::KeywordLet, "let"),
            token(1, 4, 4, 6, TkType::Identifier, "x1"),
            token(1, 7, 7, 9, TkType::Integer, "42"),
            token(2, 2, 12, 15, TkType::Identifier, "foo"),
            token(2, 5, 15, 15, TkType::EOF, ""),
        ]
    );
}

#[test]
fn empty_source_gives_only_eof() {
    assert_eq!(lex("main.x", ""), vec![token(1, 0, 0, 0, TkType::EOF, "")]);
}
