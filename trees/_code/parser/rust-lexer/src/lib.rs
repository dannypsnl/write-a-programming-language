#[derive(Clone, Debug, PartialEq)]
pub struct Location {
    pub file_name: String,
    pub line: u32,
    pub column: u32,
    pub start: u32,
    pub end: u32,
}

impl Location {
    pub fn new<T: ToString>(file_name: T, line: u32, column: u32, start: u32, end: u32) -> Location {
        Location {
            file_name: file_name.to_string(),
            line,
            column,
            start,
            end,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum TkType {
    EOF,
    Identifier,
    KeywordLet,
    Integer,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Token(pub Location, pub TkType, pub String);

enum State {
    Fn(fn(&mut Lexer) -> State),
    EOF,
}

struct Lexer {
    file_name: String,
    code: Vec<char>,
    tokens: Vec<Token>,
    state_fn: State,
    start: usize,
    offset: usize,
    pos: u32,
    line: u32,
}

impl Lexer {
    fn new<T: Into<String>>(file_name: T, code: T) -> Lexer {
        Lexer {
            file_name: file_name.into(),
            code: code.into().chars().collect(),
            tokens: vec![],
            state_fn: State::Fn(whitespace),
            start: 0,
            offset: 0,
            pos: 0,
            line: 1,
        }
    }

    fn ignore(&mut self) {
        self.pos += (self.offset - self.start) as u32;
        self.start = self.offset;
    }
    fn peek(&self) -> Option<char> {
        self.code.get(self.offset).copied()
    }
    fn next(&mut self) -> Option<char> {
        self.offset += 1;
        self.peek()
    }
    fn new_token(&mut self, token_type: TkType, value: String) -> Token {
        Token(
            Location::new(
                self.file_name.clone(),
                self.line,
                self.pos,
                self.start as u32,
                self.offset as u32,
            ),
            token_type,
            value,
        )
    }
    fn emit(&mut self, token_type: TkType) {
        let s: String = self.code[self.start..self.offset].iter().collect();
        let tok = match s.as_str() {
            "let" => self.new_token(TkType::KeywordLet, s),
            _ => self.new_token(token_type, s),
        };
        self.tokens.push(tok);
        self.ignore();
    }
}

fn whitespace(lexer: &mut Lexer) -> State {
    while let Some(c) = lexer.peek() {
        if c == '\n' {
            lexer.next();
            lexer.start = lexer.offset;
            lexer.pos = 0;
            lexer.line += 1;
        } else if c == ' ' || c == '\r' {
            lexer.next();
        } else {
            break;
        }
    }
    lexer.ignore();

    match lexer.peek() {
        Some('0'..='9') => State::Fn(number),
        Some(c) if in_identifier_set(c) => State::Fn(ident),
        Some(c) => unimplemented!("char: `{}`", c),
        None => State::EOF,
    }
}

fn in_identifier_set(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}
fn ident(lexer: &mut Lexer) -> State {
    while let Some(c) = lexer.next() {
        if !in_identifier_set(c) {
            break;
        }
    }
    lexer.emit(TkType::Identifier);
    State::Fn(whitespace)
}
fn number(lexer: &mut Lexer) -> State {
    while let Some(c) = lexer.next() {
        if !c.is_ascii_digit() {
            break;
        }
    }
    lexer.emit(TkType::Integer);
    State::Fn(whitespace)
}

pub fn lex<T: Into<String>>(file_name: T, source: T) -> Vec<Token> {
    let mut lexer = Lexer::new(file_name, source);
    while let State::Fn(f) = lexer.state_fn {
        lexer.state_fn = f(&mut lexer);
    }
    lexer.emit(TkType::EOF);
    lexer.tokens
}
