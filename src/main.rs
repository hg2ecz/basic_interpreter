mod ast;
mod lexer;
mod parser;
mod runtime;

use std::env;
use std::fs;

fn main() {
    let args: Vec<String> = env::args().collect();
    if args.len() < 2 {
        eprintln!("Usage: {} <file.bas>", args[0]);
        std::process::exit(2);
    }

    let src = match fs::read_to_string(&args[1]) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("Error reading {}: {}", args[1], e);
            std::process::exit(2);
        }
    };

    let mut p = parser::Parser::new(&src);
    let prog = match p.parse_program() {
        Ok(pr) => pr,
        Err(e) => {
            eprintln!("Parse error: {}", e);
            std::process::exit(1);
        }
    };

    let mut rt = runtime::Runtime::new();
    if let Err(e) = rt.run_program(&prog) {
        eprintln!("Runtime error: {}", e);
        std::process::exit(1);
    }
}
