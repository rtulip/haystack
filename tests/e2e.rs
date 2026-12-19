#[cfg(test)]
mod compilation_test {
    use std::{path::Path, process::Command};

    struct Cleanup(std::path::PathBuf);

    impl Drop for Cleanup {
        fn drop(&mut self) {
            if let Err(err) = std::fs::remove_file(&self.0) {
                if err.kind() != std::io::ErrorKind::NotFound {
                    eprintln!("Failed to clean up {}: {err}", self.0.display());
                }
            }
        }
    }

    fn assert_snapshot(path: &Path, actual: &str) {
        let normalized = actual.replace("\r\n", "\n");

        if !path.exists() {
            std::fs::write(path, actual).unwrap();
            println!("Created snapshot: {}", path.display());
            return;
        }

        let expected = std::fs::read_to_string(path).unwrap();
        let expected = expected.replace("\r\n", "\n");

        assert_eq!(
            normalized,
            expected,
            "Snapshot mismatch: {}",
            path.display()
        );
    }

    fn run_test<P>(path: P)
    where
        P: AsRef<Path> + Copy,
    {
        run_test_with_meta_path(path, path);
    }

    fn run_test_with_meta_path<P1, P2>(source_path: P1, meta_path: P2)
    where
        P1: AsRef<Path>,
        P2: AsRef<Path>,
    {
        let path = source_path.as_ref();
        let metapath = meta_path.as_ref();

        let executable = path.with_extension("");
        let _cleanup = Cleanup(executable);

        let output = Command::new(env!("CARGO_BIN_EXE_haystack"))
            .arg(path)
            .arg("--run")
            .output()
            .expect("Failed to execute compiler");

        let stdout = String::from_utf8(output.stdout).unwrap();
        let stderr = String::from_utf8(output.stderr).unwrap();
        let exitcode = output.status.code().unwrap();

        assert_snapshot(&metapath.with_extension("stderr"), &stderr);
        assert_snapshot(&metapath.with_extension("stdout"), &stdout);
        assert_snapshot(&metapath.with_extension("exitcode"), &exitcode.to_string());
    }

    mod functional {
        use super::*;
        #[test]
        fn add() {
            run_test("tests/functional/add.hay");
        }

        #[test]
        fn hello_world() {
            run_test("tests/functional/hello_world.hay");
        }

        #[test]
        fn fib() {
            run_test("tests/functional/fib.hay");
        }

        #[test]
        fn sizeof() {
            run_test("tests/functional/sizeof.hay");
        }

        #[test]
        fn pointer() {
            run_test("tests/functional/pointer.hay");
        }

        #[test]
        fn pointer_subtyping() {
            run_test("tests/functional/pointer_subtyping.hay");
        }

        #[test]
        fn enum_subtyping() {
            run_test("tests/functional/enum_subtyping.hay");
        }

        #[test]
        fn loop_header_return() {
            run_test("tests/functional/loop_header_return.hay");
        }

        #[test]
        fn cat() {
            run_test("tests/functional/cat.hay");
        }

        #[test]
        fn iterator() {
            run_test("tests/functional/iterator.hay");
        }

        // Self-contained so the test can run on its own without fixture files:
        // the inner match consumes an item below the matched enum.
        #[test]
        fn nested_match() {
            const SOURCE: &str = r#"fn both(Option<u64> Option<u64>) -> [Option<u64>] {
    match {
        Option::Some {
            as [a]
            match {
                Option::Some {
                    as [b]
                    a b + Option::Some
                }
                Option::None { Option::None }
            }
        }
        Option::None { drop Option::None }
    }
}

fn show(Option<u64>) {
    match {
        Option::Some { as [v] v println }
        Option::None { "none" println }
    }
}

fn main() {
    1 Option::Some
    2 Option::Some
    both show
    1 Option::Some
    Option::None
    both show
    Option::None
    2 Option::Some
    both show
    Option::None
    Option::None
    both show
    "done" println
}
"#;
            let dir =
                std::env::temp_dir().join(format!("haystack_nested_match_{}", std::process::id()));
            std::fs::create_dir_all(&dir).unwrap();
            for sub in ["std", "src"] {
                copy_dir(
                    &Path::new(env!("CARGO_MANIFEST_DIR")).join(sub),
                    &dir.join(sub),
                );
            }
            let source = dir.join("nested_match.hay");
            std::fs::write(&source, SOURCE).unwrap();

            let output = Command::new(env!("CARGO_BIN_EXE_haystack"))
                .current_dir(&dir)
                .arg(&source)
                .arg("--run")
                .output()
                .expect("Failed to execute compiler");
            let _ = std::fs::remove_dir_all(&dir);

            let stdout = String::from_utf8_lossy(&output.stdout).to_string();
            let stderr = String::from_utf8_lossy(&output.stderr).to_string();
            assert!(output.status.success(), "Compiler failed: {stderr}");
            assert_eq!(stdout, "3\nnone\nnone\nnone\ndone\n");
        }
    }

    mod typecheck {
        use super::*;

        #[test]
        fn fn_pointer() {
            run_test("tests/typecheck/fn_pointer.hay");
        }

        #[test]
        fn variadics() {
            run_test("tests/typecheck/variadics.hay");
        }

        #[test]
        fn loop_header() {
            run_test("tests/typecheck/loop_header.hay");
        }

        #[test]
        fn loop_header_constrained() {
            run_test("tests/typecheck/loop_header_constrained.hay");
        }

        #[test]
        fn bad_return() {
            run_test("tests/typecheck/bad_return.hay");
        }

        #[test]
        fn conflicting_impl() {
            run_test("tests/typecheck/conflicting_impl.hay");
        }

        #[test]
        fn redefined_function() {
            run_test("tests/typecheck/redefined_function.hay");
        }

        #[test]
        fn redefined_free_var() {
            run_test("tests/typecheck/redefined_free_var.hay");
        }

        #[test]
        fn bad_metatype() {
            run_test("tests/typecheck/bad_metatype.hay");
        }

        #[test]
        fn bad_metatype2() {
            run_test("tests/typecheck/bad_metatype2.hay");
        }

        #[test]
        fn bad_enum_variant() {
            run_test("tests/typecheck/bad_enum_variant.hay");
        }

        #[test]
        fn bad_struct_member() {
            run_test("tests/typecheck/bad_struct_member.hay");
        }

        #[test]
        fn non_enum_inner_type() {
            run_test("tests/typecheck/non_enum_inner_type.hay");
        }

        #[test]
        fn mutable_pointer() {
            run_test("tests/typecheck/mutable_pointer.hay");
        }

        #[test]
        fn call_after_swap() {
            run_test("tests/typecheck/call_after_swap.hay");
        }

        #[test]
        fn unreachable1() {
            run_test("tests/typecheck/unreachable1.hay");
        }

        #[test]
        fn unreachable2() {
            run_test("tests/typecheck/unreachable2.hay");
        }

        #[test]
        fn unreachable3() {
            run_test("tests/typecheck/unreachable3.hay");
        }

        #[test]
        fn unreachable4() {
            run_test("tests/typecheck/unreachable4.hay");
        }

        #[test]
        fn unreachable5() {
            run_test("tests/typecheck/unreachable5.hay");
        }

        #[test]
        fn unreachable6() {
            run_test("tests/typecheck/unreachable6.hay");
        }

        #[test]
        fn unreachable7() {
            run_test("tests/typecheck/unreachable7.hay");
        }

        #[test]
        fn unreachable8() {
            run_test("tests/typecheck/unreachable8.hay");
        }

        #[test]
        fn unreachable9() {
            run_test("tests/typecheck/unreachable9.hay");
        }

        #[test]
        fn unreachable10() {
            run_test("tests/typecheck/unreachable10.hay");
        }

        #[test]
        fn unreachable11() {
            run_test("tests/typecheck/unreachable11.hay");
        }
    }

    mod scanning {
        use super::*;

        #[test]
        fn bad_number() {
            run_test("tests/scanning/bad_number.hay");
        }

        #[test]
        fn bad_u8() {
            run_test("tests/scanning/bad_u8.hay");
        }

        #[test]
        fn u8() {
            run_test("tests/scanning/u8.hay");
        }

        #[test]
        fn hex() {
            run_test("tests/scanning/hex.hay");
        }

        #[test]
        fn octal() {
            run_test("tests/scanning/octal.hay");
        }

        #[test]
        fn binary() {
            run_test("tests/scanning/binary.hay");
        }

        #[test]
        fn char() {
            run_test("tests/scanning/char.hay");
        }

        #[test]
        fn unknown_escaped_char() {
            run_test("tests/scanning/unknown_escaped_char.hay");
        }

        #[test]
        fn unterminated_char() {
            run_test("tests/scanning/unterminated_char.hay");
        }

        #[test]
        fn unterminated_string() {
            run_test("tests/scanning/unterminated_string.hay");
        }

        #[test]
        fn unexpected_character() {
            run_test("tests/scanning/unexpected_character.hay");
        }

        #[test]
        fn unknown_equals() {
            run_test("tests/scanning/unknown_equals.hay");
        }
    }

    mod parsing {
        use super::*;
        #[test]
        fn bad_const_pointer() {
            run_test("tests/parsing/bad_const_pointer.hay");
        }

        #[test]
        fn pointer_missing_type() {
            run_test("tests/parsing/pointer_missing_type.hay");
        }

        #[test]
        fn tuple_type() {
            run_test("tests/parsing/tuple_type.hay");
        }

        #[test]
        fn empty_tuple() {
            run_test("tests/parsing/empty_tuple.hay");
        }

        #[test]
        fn bad_function_output() {
            run_test("tests/parsing/bad_function_output.hay");
        }

        #[test]
        fn unmatched_block() {
            run_test("tests/parsing/unmatched_block.hay");
        }

        #[test]
        fn missing_argument_name() {
            run_test("tests/parsing/missing_argument_name.hay");
        }

        #[test]
        fn function_pointer() {
            run_test("tests/parsing/function_pointer.hay");
        }

        #[test]
        fn type_expr_whitespace() {
            run_test("tests/parsing/type_expr_whitespace.hay");
        }

        #[test]
        fn type_expr_not_a_type() {
            run_test("tests/parsing/type_expr_not_a_type.hay");
        }

        #[test]
        fn unclosed_tuple_expr() {
            run_test("tests/parsing/unclosed_tuple_expr.hay");
        }

        #[test]
        fn bad_include() {
            run_test("tests/parsing/bad_include.hay");
        }

        #[test]
        fn generic_extern() {
            run_test("tests/parsing/generic_extern.hay");
        }

        #[test]
        fn pointer_syntax() {
            run_test("tests/parsing/pointer_syntax.hay");
        }
    }

    fn copy_dir(from: &Path, to: &Path) {
        std::fs::create_dir_all(to).unwrap();
        for entry in std::fs::read_dir(from).unwrap() {
            let entry = entry.unwrap();
            let dest = to.join(entry.file_name());
            if entry.file_type().unwrap().is_dir() {
                copy_dir(&entry.path(), &dest);
            } else {
                std::fs::copy(entry.path(), dest).unwrap();
            }
        }
    }

    // The compiler writes its C output into `target/`, which must be created
    // on demand (it is absent when CARGO_TARGET_DIR points elsewhere).
    #[test]
    fn missing_target_dir() {
        let dir =
            std::env::temp_dir().join(format!("haystack_missing_target_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        // The compiler resolves `std/` and `src/codegen/errno.h` relative to the
        // working directory, so copy them in.
        for sub in ["std", "src"] {
            copy_dir(
                &Path::new(env!("CARGO_MANIFEST_DIR")).join(sub),
                &dir.join(sub),
            );
        }
        let source = dir.join("missing_target_dir_hello.hay");
        std::fs::write(&source, "fn main() {\n    \"Hello World!\" println\n}\n").unwrap();

        // Run from a working directory without a `target/` folder.
        let output = Command::new(env!("CARGO_BIN_EXE_haystack"))
            .current_dir(&dir)
            .arg(&source)
            .output()
            .expect("Failed to execute compiler");

        let stderr = String::from_utf8_lossy(&output.stderr).to_string();
        let _ = std::fs::remove_dir_all(&dir);

        assert!(
            output.status.success(),
            "Compiler failed to write its output: {stderr}"
        );
    }

    mod examples {

        mod tutorial {
            use crate::compilation_test::run_test_with_meta_path;

            #[test]
            fn _02() {
                run_test_with_meta_path(
                    "examples/tutorial/02_hello_world.hay",
                    "tests/examples/tutorial/02_hello_world",
                );
            }

            #[test]
            fn _03_operators() {
                run_test_with_meta_path(
                    "examples/tutorial/03_operators.hay",
                    "tests/examples/tutorial/03_operators",
                );
            }

            #[test]
            fn _03_printing_numbers() {
                run_test_with_meta_path(
                    "examples/tutorial/03_printing_numbers.hay",
                    "tests/examples/tutorial/03_printing_numbers",
                );
            }

            #[test]
            fn _04() {
                run_test_with_meta_path(
                    "examples/tutorial/04_variables.hay",
                    "tests/examples/tutorial/04_variables",
                );
            }

            #[test]
            fn _05() {
                run_test_with_meta_path(
                    "examples/tutorial/05_functions.hay",
                    "tests/examples/tutorial/05_functions",
                );
            }

            #[test]
            fn _06() {
                run_test_with_meta_path(
                    "examples/tutorial/06_loops_and_branching.hay",
                    "tests/examples/tutorial/06_loops_and_branching",
                );
            }

            #[test]
            fn _07_enums() {
                run_test_with_meta_path(
                    "examples/tutorial/07_enums.hay",
                    "tests/examples/tutorial/07_enums",
                );
            }

            #[test]
            fn _07_structs() {
                run_test_with_meta_path(
                    "examples/tutorial/07_structs.hay",
                    "tests/examples/tutorial/07_structs",
                );
            }

            #[test]
            fn _08() {
                run_test_with_meta_path(
                    "examples/tutorial/08_match.hay",
                    "tests/examples/tutorial/08_match",
                );
            }

            #[test]
            fn _09() {
                run_test_with_meta_path(
                    "examples/tutorial/09_tuples.hay",
                    "tests/examples/tutorial/09_tuples",
                );
            }

            #[test]
            fn _10() {
                run_test_with_meta_path(
                    "examples/tutorial/10_generics.hay",
                    "tests/examples/tutorial/10_generics",
                );
            }

            #[test]
            fn _11() {
                run_test_with_meta_path(
                    "examples/tutorial/11_pointers.hay",
                    "tests/examples/tutorial/11_pointers",
                );
            }
        }
    }
}
