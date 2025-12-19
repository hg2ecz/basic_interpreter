use crate::ast::*;
use rand::Rng;
use std::collections::HashMap;
use std::io::{self, Write};

#[derive(Clone, Debug)]
enum Value {
    Num(f64),
    Str(String),
}

impl Value {
    fn as_num(&self) -> f64 {
        match self {
            Value::Num(n) => *n,
            Value::Str(s) => s.parse::<f64>().unwrap_or(0.0),
        }
    }
    fn as_str(&self) -> String {
        match self {
            Value::Num(n) => {
                // BASIC-ish formatting: trim trailing .0
                let mut s = format!("{}", n);
                if s.contains('.') {
                    while s.ends_with('0') {
                        s.pop();
                    }
                    if s.ends_with('.') {
                        s.pop();
                    }
                }
                s
            }
            Value::Str(s) => s.clone(),
        }
    }
    fn truthy(&self) -> bool {
        self.as_num() != 0.0
    }
}

#[derive(Clone, Debug)]
struct ForFrame {
    var: String,
    end: f64,
    step: f64,
    return_line: usize,
    return_stmt: usize,
}

#[derive(Clone, Debug)]
struct ArrayStore {
    dims: Vec<usize>, // stores (declared_dim + 1) per dimension, BASIC-style
    is_string: bool,
    data_num: Vec<f64>,
    data_str: Vec<String>,
}

impl ArrayStore {
    fn new(dims: Vec<usize>, is_string: bool) -> Self {
        let total = dims.iter().product::<usize>().max(1);
        if is_string {
            Self {
                dims,
                is_string,
                data_num: vec![],
                data_str: vec![String::new(); total],
            }
        } else {
            Self {
                dims,
                is_string,
                data_num: vec![0.0; total],
                data_str: vec![],
            }
        }
    }

    fn index(&self, idx: &[usize]) -> Result<usize> {
        if idx.len() != self.dims.len() {
            return Err(BasicError("BAD SUBSCRIPT".into()));
        }

        // Row-major flattening, last index changes fastest.
        let mut mul = 1usize;
        let mut out = 0usize;

        for (i, &v) in idx.iter().rev().enumerate() {
            let d = self.dims[self.dims.len() - 1 - i];
            if v >= d {
                return Err(BasicError("BAD SUBSCRIPT".into()));
            }
            out += v * mul;
            mul *= d;
        }
        Ok(out)
    }
}

pub struct Runtime {
    vars: HashMap<String, Value>,
    arrays: HashMap<String, ArrayStore>,

    gosub_stack: Vec<(usize, usize)>, // (line_idx, stmt_idx)
    for_stack: Vec<ForFrame>,

    mem: Vec<u8>, // 64KB for PEEK/POKE

    last_rnd: f64,
    rng: rand::rngs::ThreadRng,
}

impl Runtime {
    pub fn new() -> Self {
        Self {
            vars: HashMap::new(),
            arrays: HashMap::new(),
            gosub_stack: vec![],
            for_stack: vec![],
            mem: vec![0u8; 65536],
            last_rnd: 0.0,
            rng: rand::rng(),
        }
    }

    pub fn run_program(&mut self, prog: &Program) -> Result<()> {
        let mut line_map = HashMap::<i32, usize>::new();
        for (i, l) in prog.lines.iter().enumerate() {
            line_map.insert(l.number, i);
        }

        let mut line_i: usize = 0;
        let mut stmt_i: usize = 0;

        while line_i < prog.lines.len() {
            let line = &prog.lines[line_i];
            if stmt_i >= line.statements.len() {
                line_i += 1;
                stmt_i = 0;
                continue;
            }

            let st = line.statements[stmt_i].clone();
            match self.exec_stmt(&st, prog, &line_map, &mut line_i, &mut stmt_i)? {
                Flow::Next => stmt_i += 1,
                Flow::Jump { new_line, new_stmt } => {
                    line_i = new_line;
                    stmt_i = new_stmt;
                }
                Flow::Stop => break,
            }
        }

        Ok(())
    }

    fn exec_stmt(
        &mut self,
        st: &Stmt,
        _prog: &Program,
        line_map: &HashMap<i32, usize>,
        line_i: &mut usize,
        stmt_i: &mut usize,
    ) -> Result<Flow> {
        match st {
            Stmt::Rem => Ok(Flow::Next),

            Stmt::Print(items) => {
                self.do_print(items)?;
                Ok(Flow::Next)
            }

            Stmt::Input(lvs) => {
                self.do_input(lvs)?;
                Ok(Flow::Next)
            }

            Stmt::Let(lv, e) => {
                let v = self.eval(e)?;
                self.assign(lv, v)?;
                Ok(Flow::Next)
            }

            Stmt::IfThen(cond, then_part) => {
                if self.eval(cond)?.truthy() {
                    match then_part {
                        ThenPart::Line(n) => {
                            let li = *line_map
                                .get(n)
                                .ok_or_else(|| BasicError("UNDEF'D STATEMENT".into()))?;
                            Ok(Flow::Jump {
                                new_line: li,
                                new_stmt: 0,
                            })
                        }
                        ThenPart::Inline(stmts) => {
                            for s in stmts {
                                match self.exec_stmt(s, _prog, line_map, line_i, stmt_i)? {
                                    Flow::Next => {}
                                    Flow::Jump { new_line, new_stmt } => {
                                        return Ok(Flow::Jump { new_line, new_stmt });
                                    }
                                    Flow::Stop => return Ok(Flow::Stop),
                                }
                            }
                            Ok(Flow::Next)
                        }
                    }
                } else {
                    Ok(Flow::Next)
                }
            }

            Stmt::Goto(n) => {
                let li = *line_map
                    .get(n)
                    .ok_or_else(|| BasicError("UNDEF'D STATEMENT".into()))?;
                Ok(Flow::Jump {
                    new_line: li,
                    new_stmt: 0,
                })
            }

            Stmt::Gosub(n) => {
                self.gosub_stack.push((*line_i, *stmt_i + 1));
                let li = *line_map
                    .get(n)
                    .ok_or_else(|| BasicError("UNDEF'D STATEMENT".into()))?;
                Ok(Flow::Jump {
                    new_line: li,
                    new_stmt: 0,
                })
            }

            Stmt::Return => {
                let (li, si) = self
                    .gosub_stack
                    .pop()
                    .ok_or_else(|| BasicError("RETURN WITHOUT GOSUB".into()))?;
                Ok(Flow::Jump {
                    new_line: li,
                    new_stmt: si,
                })
            }

            Stmt::For {
                var,
                start,
                end,
                step,
            } => {
                let start_v = self.eval(start)?.as_num();
                let end_v = self.eval(end)?.as_num();
                let step_v = match step {
                    Some(e) => self.eval(e)?.as_num(),
                    None => 1.0,
                };

                let vkey = self.norm_var(var);
                self.vars.insert(vkey.clone(), Value::Num(start_v));

                self.for_stack.push(ForFrame {
                    var: vkey,
                    end: end_v,
                    step: step_v,
                    return_line: *line_i,
                    return_stmt: *stmt_i + 1,
                });

                Ok(Flow::Next)
            }

            Stmt::Next(opt_name) => {
                let idx = if let Some(name) = opt_name {
                    let want = self.norm_var(name);
                    self.for_stack
                        .iter()
                        .rposition(|f| f.var == want)
                        .ok_or_else(|| BasicError("NEXT WITHOUT FOR".into()))?
                } else {
                    if self.for_stack.is_empty() {
                        return Err(BasicError("NEXT WITHOUT FOR".into()));
                    }
                    self.for_stack.len() - 1
                };

                let frame = self.for_stack[idx].clone();
                let cur = self
                    .vars
                    .get(&frame.var)
                    .cloned()
                    .unwrap_or(Value::Num(0.0))
                    .as_num();

                let next = cur + frame.step;
                self.vars.insert(frame.var.clone(), Value::Num(next));

                let done = if frame.step >= 0.0 {
                    next > frame.end
                } else {
                    next < frame.end
                };
                if done {
                    self.for_stack.truncate(idx);
                    Ok(Flow::Next)
                } else {
                    Ok(Flow::Jump {
                        new_line: frame.return_line,
                        new_stmt: frame.return_stmt,
                    })
                }
            }

            Stmt::Dim(decls) => {
                for d in decls {
                    let is_string = d.name.ends_with('$');
                    let mut dims = Vec::with_capacity(d.dims.len());
                    for e in &d.dims {
                        let n = self.eval(e)?.as_num().floor() as i64;
                        if n < 0 {
                            return Err(BasicError("BAD SUBSCRIPT".into()));
                        }
                        dims.push((n as usize) + 1);
                    }
                    self.arrays
                        .insert(self.norm_var(&d.name), ArrayStore::new(dims, is_string));
                }
                Ok(Flow::Next)
            }

            Stmt::Poke(a, v) => {
                let addr = self.eval(a)?.as_num().floor() as i64;
                let val = self.eval(v)?.as_num().floor() as i64;
                if !(0..=65535).contains(&addr) {
                    return Err(BasicError("ILLEGAL QUANTITY".into()));
                }
                self.mem[addr as usize] = (val & 0xFF) as u8;
                Ok(Flow::Next)
            }

            Stmt::End | Stmt::Stop => Ok(Flow::Stop),
        }
    }

    fn do_print(&mut self, items: &[PrintItem]) -> Result<()> {
        // Approx CBM zones: 14 columns per comma zone
        let mut col: usize = 0;
        let mut suppress_nl = false;

        for it in items {
            match it {
                PrintItem::Expr(e) => {
                    let v = self.eval(e)?;
                    let s = v.as_str();
                    print!("{}", s);
                    col += s.len();
                    suppress_nl = false;
                }
                PrintItem::Semicolon => suppress_nl = true,
                PrintItem::Comma => {
                    let zone = 14usize;
                    let next = ((col / zone) + 1) * zone;
                    let spaces = next.saturating_sub(col);
                    for _ in 0..spaces {
                        print!(" ");
                    }
                    col = next;
                    suppress_nl = true;
                }
            }
        }

        if !suppress_nl {
            println!();
        }
        io::stdout().flush().ok();
        Ok(())
    }

    fn do_input(&mut self, lvs: &[LValue]) -> Result<()> {
        for lv in lvs {
            print!("? ");
            io::stdout().flush().ok();

            let mut line = String::new();
            io::stdin()
                .read_line(&mut line)
                .map_err(|e| BasicError(e.to_string()))?;
            let line = line.trim_end_matches(&['\r', '\n'][..]).trim().to_string();

            let is_string = match lv {
                LValue::Var(n) => n.ends_with('$'),
                LValue::ArrayElem { name, .. } => name.ends_with('$'),
            };

            let v = if is_string {
                let s = line
                    .strip_prefix('"')
                    .and_then(|x| x.strip_suffix('"'))
                    .unwrap_or(&line);
                Value::Str(s.to_string())
            } else {
                Value::Num(line.parse::<f64>().unwrap_or(0.0))
            };

            self.assign(lv, v)?;
        }
        Ok(())
    }

    fn assign(&mut self, lv: &LValue, v: Value) -> Result<()> {
        match lv {
            LValue::Var(name) => {
                let key = self.norm_var(name);
                if key.ends_with('$') {
                    self.vars.insert(key, Value::Str(v.as_str()));
                } else {
                    self.vars.insert(key, Value::Num(v.as_num()));
                }
                Ok(())
            }

            LValue::ArrayElem { name, idx } => {
                let key = self.norm_var(name);

                // IMPORTANT: compute subs BEFORE borrowing arrays mutably
                let mut subs = Vec::with_capacity(idx.len());
                for e in idx {
                    let n = self.eval(e)?.as_num().floor() as i64;
                    if n < 0 {
                        return Err(BasicError("BAD SUBSCRIPT".into()));
                    }
                    subs.push(n as usize);
                }

                let arr = self
                    .arrays
                    .get_mut(&key)
                    .ok_or_else(|| BasicError("REDIM'D ARRAY".into()))?;

                let flat = arr.index(&subs)?;
                if arr.is_string {
                    arr.data_str[flat] = v.as_str();
                } else {
                    arr.data_num[flat] = v.as_num();
                }
                Ok(())
            }
        }
    }

    fn eval(&mut self, e: &Expr) -> Result<Value> {
        match e {
            Expr::Number(n) => Ok(Value::Num(*n)),
            Expr::Str(s) => Ok(Value::Str(s.clone())),

            Expr::Var(name) => {
                let k = self.norm_var(name);
                Ok(self.vars.get(&k).cloned().unwrap_or_else(|| {
                    if k.ends_with('$') {
                        Value::Str(String::new())
                    } else {
                        Value::Num(0.0)
                    }
                }))
            }

            Expr::ArrayElem { name, idx } => {
                let key = self.norm_var(name);

                // IMPORTANT: compute subs BEFORE borrowing arrays
                let mut subs = Vec::with_capacity(idx.len());
                for ee in idx {
                    let n = self.eval(ee)?.as_num().floor() as i64;
                    if n < 0 {
                        return Err(BasicError("BAD SUBSCRIPT".into()));
                    }
                    subs.push(n as usize);
                }

                let arr = self
                    .arrays
                    .get(&key)
                    .ok_or_else(|| BasicError("UNDEF'D ARRAY".into()))?;

                let flat = arr.index(&subs)?;
                if arr.is_string {
                    Ok(Value::Str(arr.data_str[flat].clone()))
                } else {
                    Ok(Value::Num(arr.data_num[flat]))
                }
            }

            Expr::Unary { op, rhs } => {
                let r = self.eval(rhs)?;
                match op {
                    UnOp::Neg => Ok(Value::Num(-r.as_num())),
                    UnOp::Not => {
                        // Rough BASIC-ish NOT: treat numeric as i64 and bitwise invert
                        let x = r.as_num() as i64;
                        Ok(Value::Num((!x) as f64))
                    }
                }
            }

            Expr::Binary { op, lhs, rhs } => {
                let a = self.eval(lhs)?;
                let b = self.eval(rhs)?;
                use BinOp::*;

                Ok(match op {
                    Add => {
                        if matches!(a, Value::Str(_)) || matches!(b, Value::Str(_)) {
                            Value::Str(format!("{}{}", a.as_str(), b.as_str()))
                        } else {
                            Value::Num(a.as_num() + b.as_num())
                        }
                    }
                    Sub => Value::Num(a.as_num() - b.as_num()),
                    Mul => Value::Num(a.as_num() * b.as_num()),
                    Div => Value::Num(a.as_num() / b.as_num()),
                    Pow => Value::Num(a.as_num().powf(b.as_num())),

                    // CBM/MS BASIC uses -1 for true and 0 for false
                    Eq => Value::Num(if a.as_str() == b.as_str() { -1.0 } else { 0.0 }),
                    Ne => Value::Num(if a.as_str() != b.as_str() { -1.0 } else { 0.0 }),
                    Lt => Value::Num(if a.as_num() < b.as_num() { -1.0 } else { 0.0 }),
                    Le => Value::Num(if a.as_num() <= b.as_num() { -1.0 } else { 0.0 }),
                    Gt => Value::Num(if a.as_num() > b.as_num() { -1.0 } else { 0.0 }),
                    Ge => Value::Num(if a.as_num() >= b.as_num() { -1.0 } else { 0.0 }),

                    And => Value::Num(((a.as_num() as i64) & (b.as_num() as i64)) as f64),
                    Or => Value::Num(((a.as_num() as i64) | (b.as_num() as i64)) as f64),
                })
            }

            Expr::Call { name, args } => self.eval_call(name, args),
        }
    }

    fn eval_call(&mut self, name: &str, args: &[Expr]) -> Result<Value> {
        let up = name.to_ascii_uppercase();
        match up.as_str() {
            "ABS" => Ok(Value::Num(self.eval_arg_num(args, 0)?.abs())),
            "INT" => Ok(Value::Num(self.eval_arg_num(args, 0)?.floor())),
            "SGN" => {
                let x = self.eval_arg_num(args, 0)?;
                Ok(Value::Num(if x < 0.0 {
                    -1.0
                } else if x > 0.0 {
                    1.0
                } else {
                    0.0
                }))
            }
            "RND" => {
                let x = if args.is_empty() {
                    1.0
                } else {
                    self.eval(&args[0])?.as_num()
                };

                if x < 0.0 {
                    // Approx "reseed": burn some RNG outputs
                    let toss = (-x).abs() as usize % 1024;
                    for _ in 0..toss {
                        let _ = self.rng.random::<u32>();
                    }
                    self.last_rnd = self.rng.random::<f64>();
                    Ok(Value::Num(self.last_rnd))
                } else if x == 0.0 {
                    Ok(Value::Num(self.last_rnd))
                } else {
                    self.last_rnd = self.rng.random::<f64>();
                    Ok(Value::Num(self.last_rnd))
                }
            }
            "LEN" => Ok(Value::Num(self.eval_arg_str(args, 0)?.len() as f64)),
            "LEFT$" => {
                let s = self.eval_arg_str(args, 0)?;
                let n = self.eval_arg_num(args, 1)?.floor().max(0.0) as usize;
                Ok(Value::Str(s.chars().take(n).collect()))
            }
            "RIGHT$" => {
                let s = self.eval_arg_str(args, 0)?;
                let n = self.eval_arg_num(args, 1)?.floor().max(0.0) as usize;
                let chars: Vec<char> = s.chars().collect();
                let start = chars.len().saturating_sub(n);
                Ok(Value::Str(chars[start..].iter().collect()))
            }
            "MID$" => {
                let s = self.eval_arg_str(args, 0)?;
                let start1 = self.eval_arg_num(args, 1)?.floor().max(1.0) as usize; // 1-based
                let start0 = start1 - 1;
                let len = if args.len() >= 3 {
                    self.eval_arg_num(args, 2)?.floor().max(0.0) as usize
                } else {
                    usize::MAX
                };

                let chars: Vec<char> = s.chars().collect();
                if start0 >= chars.len() {
                    return Ok(Value::Str(String::new()));
                }
                let end = (start0 + len).min(chars.len());
                Ok(Value::Str(chars[start0..end].iter().collect()))
            }
            "PEEK" => {
                let a = self.eval_arg_num(args, 0)?.floor() as i64;
                if !(0..=65535).contains(&a) {
                    return Err(BasicError("ILLEGAL QUANTITY".into()));
                }
                Ok(Value::Num(self.mem[a as usize] as f64))
            }
            _ => Err(BasicError(format!("UNKNOWN FUNCTION {}", up))),
        }
    }

    fn eval_arg_num(&mut self, args: &[Expr], i: usize) -> Result<f64> {
        if i >= args.len() {
            return Err(BasicError("MISSING ARGUMENT".into()));
        }
        Ok(self.eval(&args[i])?.as_num())
    }

    fn eval_arg_str(&mut self, args: &[Expr], i: usize) -> Result<String> {
        if i >= args.len() {
            return Err(BasicError("MISSING ARGUMENT".into()));
        }
        Ok(self.eval(&args[i])?.as_str())
    }

    fn norm_var(&self, name: &str) -> String {
        // Two-character significance like Microsoft 6502 BASIC:
        // keep suffix ($ or %) if present.
        let mut n = name.trim().to_ascii_uppercase();

        let suffix = if n.ends_with('$') || n.ends_with('%') {
            let s = n.pop().unwrap();
            Some(s)
        } else {
            None
        };

        let base: String = n.chars().filter(|c| c.is_ascii_alphanumeric()).collect();
        let sig: String = base.chars().take(2).collect();

        match suffix {
            Some(s) => format!("{}{}", sig, s),
            None => sig,
        }
    }
}

enum Flow {
    Next,
    Jump { new_line: usize, new_stmt: usize },
    Stop,
}
