use crate::ast::*;
use crate::lexer::{Lexer, Tok};

pub struct Parser<'a> {
    lx: Lexer<'a>,
    cur: Tok,
}

impl<'a> Parser<'a> {
    pub fn new(src: &'a str) -> Self {
        let mut lx = Lexer::new(src);
        let cur = lx.next();
        Self { lx, cur }
    }

    fn bump(&mut self) {
        self.cur = self.lx.next();
    }

    fn expect(&mut self, t: Tok) -> Result<()> {
        if self.cur == t {
            self.bump();
            Ok(())
        } else {
            Err(BasicError(format!(
                "Expected {:?}, got {:?} near input line {}",
                t, self.cur, self.lx.line_no_hint
            )))
        }
    }

    fn take_ident(&mut self) -> Result<String> {
        match &self.cur {
            Tok::Ident(s) => {
                let out = s.clone();
                self.bump();
                Ok(out)
            }
            _ => Err(BasicError(format!(
                "Expected identifier, got {:?} near input line {}",
                self.cur, self.lx.line_no_hint
            ))),
        }
    }

    fn take_number_i32(&mut self) -> Result<i32> {
        match self.cur.clone() {
            Tok::Number(v) => {
                self.bump();
                Ok(v.floor() as i32)
            }
            _ => Err(BasicError(format!(
                "Expected number, got {:?} near input line {}",
                self.cur, self.lx.line_no_hint
            ))),
        }
    }

    pub fn parse_program(&mut self) -> Result<Program> {
        let mut lines = Vec::new();
        while self.cur != Tok::Eof {
            // skip blank lines
            while self.cur == Tok::Eol {
                self.bump();
            }
            if self.cur == Tok::Eof {
                break;
            }

            // line number optional; if absent, auto-number by 10s starting at 10
            let line_num = match self.cur {
                Tok::Number(_) => self.take_number_i32()?,
                _ => {
                    let next = (lines.len() as i32 + 1) * 10;
                    next
                }
            };

            let statements = self.parse_stmt_list_until_eol()?;
            // consume EOL if present
            if self.cur == Tok::Eol {
                self.bump();
            }

            lines.push(Line {
                number: line_num,
                statements,
            });
        }

        // sort lines by number (like BASIC stores program)
        lines.sort_by_key(|l| l.number);
        Ok(Program { lines })
    }

    fn parse_stmt_list_until_eol(&mut self) -> Result<Vec<Stmt>> {
        let mut out = Vec::new();
        while self.cur != Tok::Eol && self.cur != Tok::Eof {
            let st = self.parse_stmt()?;
            out.push(st);

            if self.cur == Tok::Colon {
                self.bump();
                continue;
            }
            // otherwise stop at EOL/EOF
            if self.cur == Tok::Eol || self.cur == Tok::Eof {
                break;
            }
        }
        Ok(out)
    }

    //fn kw(s: &str) -> String { s.to_ascii_uppercase() }

    fn parse_stmt(&mut self) -> Result<Stmt> {
        // keyword or assignment
        let ident = match &self.cur {
            Tok::Ident(s) => s.clone(),
            _ => {
                // try implicit LET (assignment)
                let lv = self.parse_lvalue()?;
                self.expect(Tok::Eq)?;
                let e = self.parse_expr()?;
                return Ok(Stmt::Let(lv, e));
            }
        };
        let up = ident.to_ascii_uppercase();

        // consume ident now
        self.bump();

        match up.as_str() {
            "REM" => {
                // rest of line becomes comment until EOL/EOF
                //let mut buf = String::new();
                while self.cur != Tok::Eol && self.cur != Tok::Eof {
                    //buf.push_str(&format!("{:?} ", self.cur));
                    self.bump();
                }
                Ok(Stmt::Rem)
            }
            "PRINT" | "?" => {
                let items = self.parse_print_items()?;
                Ok(Stmt::Print(items))
            }
            "INPUT" => {
                let mut vars = Vec::new();
                loop {
                    let lv = self.parse_lvalue()?;
                    vars.push(lv);
                    if self.cur == Tok::Comma {
                        self.bump();
                        continue;
                    }
                    break;
                }
                Ok(Stmt::Input(vars))
            }
            "LET" => {
                let lv = self.parse_lvalue()?;
                self.expect(Tok::Eq)?;
                let e = self.parse_expr()?;
                Ok(Stmt::Let(lv, e))
            }
            "IF" => {
                let cond = self.parse_expr()?;
                // THEN
                let then_kw = self.take_ident()?.to_ascii_uppercase();
                if then_kw != "THEN" {
                    return Err(BasicError("Expected THEN".into()));
                }

                // THEN line-number or inline statements
                match self.cur.clone() {
                    Tok::Number(_) => {
                        let n = self.take_number_i32()?;
                        Ok(Stmt::IfThen(cond, ThenPart::Line(n)))
                    }
                    _ => {
                        let inline = self.parse_stmt_list_until_eol()?;
                        Ok(Stmt::IfThen(cond, ThenPart::Inline(inline)))
                    }
                }
            }
            "GOTO" => Ok(Stmt::Goto(self.take_number_i32()?)),
            "GOSUB" => Ok(Stmt::Gosub(self.take_number_i32()?)),
            "RETURN" => Ok(Stmt::Return),
            "FOR" => {
                // FOR I = start TO end [STEP step]
                let var = self.take_ident()?.to_ascii_uppercase();
                self.expect(Tok::Eq)?;
                let start = self.parse_expr()?;
                let to_kw = self.take_ident()?.to_ascii_uppercase();
                if to_kw != "TO" {
                    return Err(BasicError("Expected TO".into()));
                }
                let end = self.parse_expr()?;
                let step = if matches!(&self.cur, Tok::Ident(s) if s.to_ascii_uppercase() == "STEP")
                {
                    self.bump();
                    Some(self.parse_expr()?)
                } else {
                    None
                };
                Ok(Stmt::For {
                    var,
                    start,
                    end,
                    step,
                })
            }
            "NEXT" => {
                let v = if matches!(self.cur, Tok::Ident(_)) {
                    Some(self.take_ident()?.to_ascii_uppercase())
                } else {
                    None
                };
                Ok(Stmt::Next(v))
            }
            "DIM" => {
                let mut decls = Vec::new();
                loop {
                    let name = self.take_ident()?.to_ascii_uppercase();
                    self.expect(Tok::LParen)?;
                    let mut dims = Vec::new();
                    loop {
                        dims.push(self.parse_expr()?);
                        if self.cur == Tok::Comma {
                            self.bump();
                            continue;
                        }
                        break;
                    }
                    self.expect(Tok::RParen)?;
                    decls.push(DimDecl { name, dims });
                    if self.cur == Tok::Comma {
                        self.bump();
                        continue;
                    }
                    break;
                }
                Ok(Stmt::Dim(decls))
            }
            "POKE" => {
                let a = self.parse_expr()?;
                self.expect(Tok::Comma)?;
                let v = self.parse_expr()?;
                Ok(Stmt::Poke(a, v))
            }
            "END" => Ok(Stmt::End),
            "STOP" => Ok(Stmt::Stop),
            _ => {
                // might be implicit LET where we already consumed ident, so rebuild as lvalue
                // if followed by '(' treat as array element, else variable
                let name = ident.to_ascii_uppercase();
                let lv = if self.cur == Tok::LParen {
                    self.bump();
                    let mut idx = Vec::new();
                    loop {
                        idx.push(self.parse_expr()?);
                        if self.cur == Tok::Comma {
                            self.bump();
                            continue;
                        }
                        break;
                    }
                    self.expect(Tok::RParen)?;
                    LValue::ArrayElem { name, idx }
                } else {
                    LValue::Var(name)
                };
                self.expect(Tok::Eq)?;
                let e = self.parse_expr()?;
                Ok(Stmt::Let(lv, e))
            }
        }
    }

    fn parse_print_items(&mut self) -> Result<Vec<PrintItem>> {
        let mut items = Vec::new();
        // PRINT [list]
        while self.cur != Tok::Eol && self.cur != Tok::Eof && self.cur != Tok::Colon {
            match self.cur {
                Tok::Comma => {
                    self.bump();
                    items.push(PrintItem::Comma);
                }
                Tok::Semicolon => {
                    self.bump();
                    items.push(PrintItem::Semicolon);
                }
                _ => {
                    let e = self.parse_expr()?;
                    items.push(PrintItem::Expr(e));
                }
            }
        }
        Ok(items)
    }

    fn parse_lvalue(&mut self) -> Result<LValue> {
        let name = self.take_ident()?.to_ascii_uppercase();
        if self.cur == Tok::LParen {
            self.bump();
            let mut idx = Vec::new();
            loop {
                idx.push(self.parse_expr()?);
                if self.cur == Tok::Comma {
                    self.bump();
                    continue;
                }
                break;
            }
            self.expect(Tok::RParen)?;
            Ok(LValue::ArrayElem { name, idx })
        } else {
            Ok(LValue::Var(name))
        }
    }

    // Pratt-ish precedence
    fn parse_expr(&mut self) -> Result<Expr> {
        self.parse_or()
    }

    fn parse_or(&mut self) -> Result<Expr> {
        let mut e = self.parse_and()?;
        while matches!(&self.cur, Tok::Ident(s) if s.to_ascii_uppercase() == "OR") {
            self.bump();
            let r = self.parse_and()?;
            e = Expr::Binary {
                op: BinOp::Or,
                lhs: Box::new(e),
                rhs: Box::new(r),
            };
        }
        Ok(e)
    }

    fn parse_and(&mut self) -> Result<Expr> {
        let mut e = self.parse_cmp()?;
        while matches!(&self.cur, Tok::Ident(s) if s.to_ascii_uppercase() == "AND") {
            self.bump();
            let r = self.parse_cmp()?;
            e = Expr::Binary {
                op: BinOp::And,
                lhs: Box::new(e),
                rhs: Box::new(r),
            };
        }
        Ok(e)
    }

    fn parse_cmp(&mut self) -> Result<Expr> {
        let mut e = self.parse_add()?;
        loop {
            let op = match self.cur {
                Tok::Eq => Some(BinOp::Eq),
                Tok::Ne => Some(BinOp::Ne),
                Tok::Lt => Some(BinOp::Lt),
                Tok::Le => Some(BinOp::Le),
                Tok::Gt => Some(BinOp::Gt),
                Tok::Ge => Some(BinOp::Ge),
                _ => None,
            };
            if let Some(op) = op {
                self.bump();
                let r = self.parse_add()?;
                e = Expr::Binary {
                    op,
                    lhs: Box::new(e),
                    rhs: Box::new(r),
                };
            } else {
                break;
            }
        }
        Ok(e)
    }

    fn parse_add(&mut self) -> Result<Expr> {
        let mut e = self.parse_mul()?;
        loop {
            let op = match self.cur {
                Tok::Plus => Some(BinOp::Add),
                Tok::Minus => Some(BinOp::Sub),
                _ => None,
            };
            if let Some(op) = op {
                self.bump();
                let r = self.parse_mul()?;
                e = Expr::Binary {
                    op,
                    lhs: Box::new(e),
                    rhs: Box::new(r),
                };
            } else {
                break;
            }
        }
        Ok(e)
    }

    fn parse_mul(&mut self) -> Result<Expr> {
        let mut e = self.parse_pow()?;
        loop {
            let op = match self.cur {
                Tok::Star => Some(BinOp::Mul),
                Tok::Slash => Some(BinOp::Div),
                _ => None,
            };
            if let Some(op) = op {
                self.bump();
                let r = self.parse_pow()?;
                e = Expr::Binary {
                    op,
                    lhs: Box::new(e),
                    rhs: Box::new(r),
                };
            } else {
                break;
            }
        }
        Ok(e)
    }

    fn parse_pow(&mut self) -> Result<Expr> {
        let mut e = self.parse_unary()?;
        while self.cur == Tok::Caret {
            self.bump();
            let r = self.parse_unary()?;
            e = Expr::Binary {
                op: BinOp::Pow,
                lhs: Box::new(e),
                rhs: Box::new(r),
            };
        }
        Ok(e)
    }

    fn parse_unary(&mut self) -> Result<Expr> {
        match self.cur {
            Tok::Minus => {
                self.bump();
                Ok(Expr::Unary {
                    op: UnOp::Neg,
                    rhs: Box::new(self.parse_unary()?),
                })
            }
            _ => {
                if matches!(&self.cur, Tok::Ident(s) if s.to_ascii_uppercase() == "NOT") {
                    self.bump();
                    Ok(Expr::Unary {
                        op: UnOp::Not,
                        rhs: Box::new(self.parse_unary()?),
                    })
                } else {
                    self.parse_primary()
                }
            }
        }
    }

    fn parse_primary(&mut self) -> Result<Expr> {
        match self.cur.clone() {
            Tok::Number(v) => {
                self.bump();
                Ok(Expr::Number(v))
            }
            Tok::Str(s) => {
                self.bump();
                Ok(Expr::Str(s))
            }
            Tok::Ident(name) => {
                let up = name.to_ascii_uppercase();
                self.bump();

                // function call or var/array
                if self.cur == Tok::LParen {
                    self.bump();
                    let mut args = Vec::new();
                    if self.cur != Tok::RParen {
                        loop {
                            args.push(self.parse_expr()?);
                            if self.cur == Tok::Comma {
                                self.bump();
                                continue;
                            }
                            break;
                        }
                    }
                    self.expect(Tok::RParen)?;

                    // If it's a known function name, represent as Call;
                    // otherwise treat as array element.
                    let funs = [
                        "ABS", "INT", "SGN", "RND", "LEN", "LEFT$", "RIGHT$", "MID$", "PEEK",
                    ];
                    if funs.contains(&up.as_str()) {
                        Ok(Expr::Call { name: up, args })
                    } else {
                        Ok(Expr::ArrayElem {
                            name: up,
                            idx: args,
                        })
                    }
                } else {
                    Ok(Expr::Var(up))
                }
            }
            Tok::LParen => {
                self.bump();
                let e = self.parse_expr()?;
                self.expect(Tok::RParen)?;
                Ok(e)
            }
            _ => Err(BasicError(format!(
                "Unexpected token {:?} near input line {}",
                self.cur, self.lx.line_no_hint
            ))),
        }
    }
}
