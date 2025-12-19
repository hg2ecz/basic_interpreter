#[derive(Clone, Debug, PartialEq)]
pub enum Tok {
    Eol,
    Eof,

    Number(f64),
    Str(String),
    Ident(String),

    Colon,
    Comma,
    Semicolon,
    LParen,
    RParen,

    Plus,
    Minus,
    Star,
    Slash,
    Caret,

    Eq,
    Lt,
    Gt,
    Le,
    Ge,
    Ne, // <>
}

pub struct Lexer<'a> {
    s: &'a str,
    i: usize,
    pub line_no_hint: usize,
}

impl<'a> Lexer<'a> {
    pub fn new(s: &'a str) -> Self {
        Self {
            s,
            i: 0,
            line_no_hint: 1,
        }
    }

    fn peek(&self) -> Option<char> {
        self.s[self.i..].chars().next()
    }

    fn bump(&mut self) -> Option<char> {
        let c = self.peek()?;
        self.i += c.len_utf8();
        Some(c)
    }

    fn skip_ws(&mut self) {
        while let Some(c) = self.peek() {
            if c == ' ' || c == '\t' || c == '\r' {
                self.bump();
            } else {
                break;
            }
        }
    }

    fn read_while<F: Fn(char) -> bool>(&mut self, f: F) -> String {
        let mut out = String::new();
        while let Some(c) = self.peek() {
            if f(c) {
                out.push(c);
                self.bump();
            } else {
                break;
            }
        }
        out
    }

    pub fn next(&mut self) -> Tok {
        self.skip_ws();
        let c = match self.peek() {
            None => return Tok::Eof,
            Some(c) => c,
        };

        // newline
        if c == '\n' {
            self.bump();
            self.line_no_hint += 1;
            return Tok::Eol;
        }

        // strings
        if c == '"' {
            self.bump();
            let mut out = String::new();
            while let Some(ch) = self.peek() {
                self.bump();
                if ch == '"' {
                    break;
                }
                out.push(ch);
            }
            return Tok::Str(out);
        }

        // numbers (simple)
        if c.is_ascii_digit() || c == '.' {
            let num = self.read_while(|x| x.is_ascii_digit() || x == '.');
            if let Ok(v) = num.parse::<f64>() {
                return Tok::Number(v);
            }
            // fallthrough to ident if weird
            return Tok::Ident(num);
        }

        // identifiers / keywords (case-insensitive in BASIC)
        if c.is_ascii_alphabetic() || c == '?' {
            if c == '?' {
                self.bump();
                return Tok::Ident("?".into());
            }
            let ident = self.read_while(|x| x.is_ascii_alphanumeric() || x == '$' || x == '%');
            return Tok::Ident(ident);
        }

        // operators / punctuation
        match c {
            ':' => {
                self.bump();
                Tok::Colon
            }
            ',' => {
                self.bump();
                Tok::Comma
            }
            ';' => {
                self.bump();
                Tok::Semicolon
            }
            '(' => {
                self.bump();
                Tok::LParen
            }
            ')' => {
                self.bump();
                Tok::RParen
            }
            '+' => {
                self.bump();
                Tok::Plus
            }
            '-' => {
                self.bump();
                Tok::Minus
            }
            '*' => {
                self.bump();
                Tok::Star
            }
            '/' => {
                self.bump();
                Tok::Slash
            }
            '^' => {
                self.bump();
                Tok::Caret
            }
            '=' => {
                self.bump();
                Tok::Eq
            }
            '<' => {
                self.bump();
                match self.peek() {
                    Some('=') => {
                        self.bump();
                        Tok::Le
                    }
                    Some('>') => {
                        self.bump();
                        Tok::Ne
                    }
                    _ => Tok::Lt,
                }
            }
            '>' => {
                self.bump();
                match self.peek() {
                    Some('=') => {
                        self.bump();
                        Tok::Ge
                    }
                    _ => Tok::Gt,
                }
            }
            _ => {
                // unknown char, consume it and treat as EOL-ish separator
                self.bump();
                Tok::Eol
            }
        }
    }
}
