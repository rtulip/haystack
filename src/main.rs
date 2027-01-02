use core::panic;
use std::{format, path::Path};

use crate::{
    codegen::CCodeGen,
    error::HayError,
    lex::{scanner::Scanner, token::Loc},
    parse::parser::Parser,
    typecheck::{GenericWorld, TypeCheck},
};

mod codegen;
mod error;
mod lex;
mod parse;
mod typecheck;

fn main() -> Result<(), HayError> {
    let args: Vec<String> = std::env::args().collect();

    if args.len() < 2 {
        eprintln!("Usage: {} <File> [-r/--run]", args[0]);
        std::process::exit(1);
    }

    let file = Path::new(&args[1]);
    let filename = file.file_stem().unwrap();

    let source = std::fs::read_to_string(file).map_err(|e| {
        HayError::new(
            "Failed to open file",
            Loc::new(file.to_str().unwrap(), 1, 0, 0),
        )
        .with_hint(format!("{e}"))
    })?;

    let tokens = Scanner::new(file.to_str().unwrap(), &source).scan_tokens()?;
    let mut parser = Parser::new()?;
    parser.parse(tokens)?;

    let statements = parser.finish();

    let GenericWorld {
        world,
        mut typestore,
        mut env,
        extern_info,
        entry,
    } = TypeCheck::build_world(statements)?;
    let Some(entry) = entry else {
        eprintln!("No main function found. Exiting after type checking");
        return Ok(());
    };

    let mono_world = world.monomorphize(&mut typestore, &mut env, entry);
    let lower_world = mono_world.lower_representation(&mut typestore);
    let mut s = String::new();
    CCodeGen::generate(
        &mut s,
        &mut typestore,
        &extern_info,
        lower_world
    )
    .unwrap();

    let c_exe_path = Path::new("target/").join(filename);
    let c_source_path = c_exe_path.with_extension("c");

    std::fs::create_dir_all("target/").unwrap();
    std::fs::write(&c_source_path, &s).unwrap();
    let output = std::process::Command::new("gcc")
        .args([
            c_source_path.to_str().unwrap(),
            "-g",
            "-o",
            c_exe_path.to_str().unwrap(),
            &format!("-I{}", std::env::current_dir().unwrap().to_str().unwrap()),
        ])
        .output()
        .unwrap();

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        eprintln!("GCC Error:\n{}", stderr);
        panic!()
    }

    if args.len() >= 3 && (args[2] == "-r" || args[2] == "--run") {
        let status = std::process::Command::new(format!("./{}", c_exe_path.display()))
            .status()
            .unwrap();

        std::process::exit(status.code().unwrap_or(1));
    } else {
        eprintln!("All done");
    }

    Ok(())
}
