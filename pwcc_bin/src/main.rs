use std::env;
use std::fs;
use std::path::PathBuf;
use std::str::FromStr;

use miette::IntoDiagnostic;
use miette::Report;
use miette::Result;
use miette::WrapErr;
use miette::diagnostic;

use functional::Functor;
use pwcc::{codegen, emitter, lexer, parser, printer, semantic, tacky};

mod stages;
use crate::stages::Stages;
use crate::stages::Stages::*;
use crate::stages::print_help;

fn main() -> Result<()> {
    let mut stage = NoExplicitStage;
    let mut filename: Option<String> = None;

    for arg in env::args().skip(1) {
        match arg.as_str() {
            "-h" | "--help" => {
                print_help();
                return Ok(());
            }
            "-v" | "--version" => {
                println!("{} v{}", env!("CARGO_PKG_NAME"), env!("CARGO_PKG_VERSION"));
                return Ok(());
            }
            option if option.starts_with("--") => {
                let stage_str = option.strip_prefix("--").unwrap();
                match Stages::from_str(stage_str) {
                    Err(()) => {
                        print_help();
                        return Err(diagnostic!("Unexpected option \"{}\"", option).into());
                    }
                    Ok(new_stage) => {
                        if stage == NoExplicitStage {
                            stage = new_stage;
                        } else {
                            stage = std::cmp::max(stage, new_stage);
                        }
                    }
                }
            }
            other => match filename {
                None => filename = Some(other.to_string()),
                Some(existing) => {
                    print_help();
                    return Err(diagnostic!(
                        "Passed multiple filenames! {} and {}",
                        existing,
                        other
                    )
                    .into());
                }
            },
        };
    }

    let filename = match filename {
        None => {
            print_help();
            return Err(diagnostic!("Must provide a filename").into());
        }
        Some(f) => f,
    };

    // TODO: make source be a stream, for larger files
    let source = fs::read_to_string(filename.clone())
        .into_diagnostic()
        .wrap_err("Error reading file")?;

    let tokens = lexer::lex(&source);

    if stage == Lex {
        // Normally, lexing doesn't produce a `Result<>` because we want the parser to be resilient
        // to bad tokens/bad structure. But for the "--lex" flag, we should return whether we have
        // any error tokens or not.
        let mut has_err = false;
        for token in tokens.into_iter() {
            println!("{}: {}", token.0, token.1);
            has_err |= matches!(token.0, lexer::Token::Error);
        }
        // TODO: make these use miette diagnostics
        return if has_err {
            Err(diagnostic!("lex error").into())
        } else {
            Ok(())
        };
    }

    let tree = parser::parse(&tokens).map_err(|e| {
        Report::from(e)
            .with_source_code(source.clone())
            .wrap_err("Error parsing")
    })?;

    if stage == Parse {
        println!("{}", printer::printable(tree));
        return Ok(());
    }

    let (tree, symbol_table) =
        semantic::validate(tree).map_err(|e| Report::from(e).with_source_code(source.clone()))?;

    if stage == Validate {
        println!("{}", printer::printable(tree));
        return Ok(());
    }

    let ir = tacky::Program::new(&symbol_table, tree);

    if stage == Tacky {
        println!("{ir}");
        return Ok(());
    }

    let pass0 = codegen::Program::<codegen::pseudo::State>::from(ir);
    if stage == Codegen {
        println!("{pass0:?}");
    }

    let pass1 = pass0.fmap(codegen::stack::pass);
    if stage == Codegen {
        println!("{pass1:?}");
    }

    let pass2 = pass1.fmap(codegen::hardware::pass);

    if stage == Codegen {
        println!("{pass2:?}");
        return Ok(());
    }

    let code = pass2;

    let mut output_path = PathBuf::from(filename);
    output_path.set_extension("s");

    let mut output = fs::File::create(output_path)
        .into_diagnostic()
        .wrap_err("Error opening output file")?;

    emitter::emit(&mut output, &symbol_table, &code)
        .into_diagnostic()
        .wrap_err("Error writing to output file")?;

    Ok(())
}
