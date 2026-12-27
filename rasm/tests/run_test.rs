use std::path::Path;
use std::process::{Command, Stdio};

use rasm_core::codegen::asm::code_gen_asm::AsmOptions;
use rasm_core::codegen::c::options::COptions;
use rasm_core::codegen::compile_target::{C, CompileTarget, NASMI386};

use rasm_core::commandline::{CommandLineAction, RasmProfile};

use tempdir::TempDir;

#[cfg(test)]
#[test]
fn test_helloworld() {
    run_test("helloworld", Vec::new(), "Hello world\n");
}

/*
#[test]
fn test_helloworld_c() {
    run_test_with_target("helloworld", Vec::new(), "Hello world\n", CompileTarget::C);
}

 */

#[test]
fn test_fibonacci() {
    run_test("fibonacci", vec!["10"], "55\n");
}

/*
#[test]
fn test_fibonacci_c() {
    run_test_with_target("fibonacci", vec!["10"], "55\n", CompileTarget::C);
}

 */

/*
#[test]
fn test_fibonacci_fixed_c() {
    run_test_with_target("fibonacci_fixed", vec![], "55\n", CompileTarget::C);
}

 */

#[test]
fn test_inline() {
    run_test("inline", Vec::new(), "29\n");
}

#[test]
fn test_cmdlineargs() {
    run_test("cmdlineargs", vec!["hello", "world"], "3\nhello\nworld\n");
}

#[test]
fn test_str_to_int() {
    run_test("str_toInt", vec!["1000"], "Some(1000)\nNone\n");
}

#[test]
fn test_conditionals() {
    run_test(
        "conditionals",
        Vec::new(),
        "False\nTrue\nequal\nnot equal\nless\nnot less\ngreater\nnot greater\nless or equal\nless or equal\nnot less or equal\n200\n100\n",
    );
}

#[test]
fn test_conditionals2() {
    run_test(
        "conditionals2",
        Vec::new(),
        "[Some(first),Some(first),Some(first)]\n[Some(second),Some(second),Some(second)]\n[Some(third),Some(third),Some(third)]\n",
    );
}

#[test]
fn test_mc91() {
    run_test("mc91", Vec::new(), "91\n");
}

#[test]
fn test_enum() {
    run_test(
        "enum",
        Vec::new(),
        "Some(a value)\nNone\nT1\n10\n20\nSome(a value 2)\nT2\n10\nSome(a value 3)\n",
    );
}

/*
#[test]
fn test_enum_c() {
    run_test_with_target(
        "enum",
        Vec::new(),
        "Some(a value)\nNone\nT1\n10\n20\nSome(a value 2)\nT2\n10\nSome(a value 3)\n",
        CompileTarget::C,
    );
}

 */

#[test]
fn test_lambda_0() {
    run_test("lambda", vec!["0"], "0\n");
}

#[test]
fn test_lambda_1() {
    run_test("lambda", vec!["1"], "1\n");
}

#[test]
fn test_lambda_2() {
    run_test("lambda", vec!["2"], "2\n");
}

#[test]
fn test_lambda_3() {
    run_test("lambda", vec!["3"], "3\n");
}

#[test]
fn test_lambda1() {
    run_test("lambda1", vec![], "10\n");
}

/*
#[test]
fn test_lambda1_c() {
    run_test_with_target("lambda1", vec![], "10\n", CompileTarget::C);
}

 */

#[test]
fn test_lambda2() {
    run_test("lambda2", vec![], "Some(10)\n");
}
#[test]
fn test_lambda_params() {
    run_test("lambda_params", vec!["20"], "35\n");
}

#[test]
fn test_list() {
    run_test(
        "list",
        vec!["5"],
        "0,1,2,3,4\n4,3,2,1,0\n4\n0-A,1-B\nSome(20)\nNone\n",
    );
}

#[test]
fn test_list_map() {
    run_test("list_map", Vec::new(), "25,35\n");
}

#[test]
fn test_list_combine() {
    run_test("list_combine", Vec::new(), "6,6\n6,5,7,6\n");
}

#[test]
fn test_recurse() {
    run_test("recurse", Vec::new(), "5\n4\n3\n2\n1\n0\n");
}

#[test]
fn test_val() {
    run_test("val", vec!["10"], "10\n10\n10\n");
}

#[test]
fn test_val_in_lambda() {
    run_test("val_in_lambda", vec!["10"], "10\n");
}

#[test]
#[ignore] // it has no sense, we cannot rely on the evaluation order of parameters
fn test_params_order() {
    run_test("params_order", vec![], "0\n1\n");
}

#[test]
fn test_list_fmap() {
    run_test("list_fmap", vec![], "0,5,1,5\n");
}

#[test]
fn test_list_fold() {
    run_test("list_fold", vec!["3"], "4\n10\n");
}

#[test]
fn test_function_as_arg() {
    run_test("function_as_arg", vec!["3"], "13\n");
}

#[test]
fn test_inner_context() {
    run_test("inner_context", vec![], "13\n");
}

#[test]
fn test_list_append() {
    run_test("list_append", vec![], "1,2\n");
}

#[test]
fn test_list_flatten() {
    run_test("list_flatten", vec![], "1,2,3,4\n");
}

#[test]
fn test_gameoflife_runs() {
    run(
        "resources/examples/gameoflife",
        vec!["resources/examples/simple.cells", "5"],
        None,
    );
}

#[test]
fn test_structs() {
    run_test("structs", vec![], "10, 20\n");
}

/*
#[test]
fn test_structs_c() {
    run_test_with_target("structs", vec![], "10, 20\n", CompileTarget::C);
}

 */

#[test]
fn test_read_file() {
    run_test(
        "read_file",
        vec!["resources/test/test.txt"],
        "hello\nworld\n",
    );
}

#[test]
#[ignore]
// TODO find a way to re enable it
fn test_malloc() {
    run_test(
        "malloc",
        vec![],
        "Some(1)\nSome(2)\nSome(3)\nSome(4)\nSome(5)\n24 bytes allocated\n",
    );
}

#[test]
fn test_list_filter() {
    run_test("list_filter", vec![], "0,1,2,3,4\n");
}

#[test]
fn test_print() {
    run_test(
        "print",
        Vec::new(),
        "Hello world\nHi\n10\n40\n45\none\ntwo\n",
    );
}

#[test]
fn test_str() {
    run_test(
        "str",
        Vec::new(),
        "😀\nHello world!\nHello world!\n12\nfirst\nsecond\nthird\ntrue\nfalse\nfalse\nfalse\n9999\n     Hello\n-10\na'a\na\"a\na\na\nHello1è☀😀world\n",
    );
}

#[test]
#[ignore] // it needs external printf, but for now there's not a support to supply it to a "single file project"
fn test_libc() {
    run_test("libc", Vec::new(), "number:\t\t10\nnumber:\t\t10\n");
}

#[test]
fn test_lines() {
    run_test("lines", Vec::new(), "first,second,third\n3\nSome(first)\n");
}

#[test]
fn test_chars() {
    run_test("chars", Vec::new(), "a\nè\n😀\ntrue\nfalse\n'\nH,e,l,l,o\n");
}

#[test]
fn test_let() {
    run_test("let", vec![], "20\n20,10\n10\nè\ntrue\na string\n");
}

#[test]
fn test_let_as_return() {
    run_test("let_as_return", vec![], "5\n");
}

#[test]
fn test_let1() {
    run_test("let1", vec![], "[10]\n[10]\n10\n5\n");
}

#[test]
fn test_dereference() {
    run_test(
        "dereference",
        vec![],
        "true\ntrue\nfalse\nfalse\ntrue\ntrue\n",
    );
}

#[test]
fn test_vec() {
    /*
    TODO we need a toString(float)

    run_test_with_target(
        "vec",
        vec![],
        "[0,1]\n[10,11]\ntrue\nfalse\ntrue\nfalse\n1\n6\n2\n[0,1,2,3,4,5]\n[5]\n[10,15,21,2,2,1,4,5]\n10\n[1,2,3]\n[1,11,2,12]\n[0,1,2]\n10\nNone\nSome(Some(Hello))\n[1,2]\nSome(2)\n[1]\nfalse\ntrue\n[1.100000020,2.200000044]\nNone\nSome(20)\nSome(20)\n",
        CompileTarget::Nasmi386(AsmOptions::default())
    );
    */

    // because the print of a float is different
    run_test_with_target(
        "vec",
        vec![],
        "[0,1]\n[10,11]\ntrue\nfalse\ntrue\nfalse\n1\n6\n2\n[0,1,2,3,4,5]\n[5]\n[10,15,21,2,2,1,4,5]\n10\n[1,2,3]\n[1,11,2,12]\n[0,1,2]\n10\nNone\nSome(Some(Hello))\n[1,2]\nSome(2)\n[1]\nfalse\ntrue\n[1.100000000,2.200000000]\nNone\nSome(20)\nSome(20)\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_vec_simple() {
    run_test(
        "vec_simple",
        vec![],
        "2\nSome(10)\n2\nSome(Hello)\n2\nSome(Some(Hello))\nSome(Hello)\n",
    );
}

/*
#[test]
fn test_vec_simple_c() {
    run_test_with_target(
        "vec_simple",
        vec![],
        "2\nSome(10)\n2\nSome(Hello)\n2\nSome(Some(Hello))\nSome(Hello)\n",
        CompileTarget::C,
    );
}

 */

#[test]
fn test_vec2() {
    run_test("vec2", vec![], "[]\n[]\n");
}

#[test]
fn test_vec3() {
    run_test("vec3", vec![], "1\n😀\nè\n5\n4\n");
}
#[test]
fn test_vec_combine() {
    run_test("vec_combine", vec![], "[6,6]\n[0,1,2,1,2,3]\n");
}

#[test]
fn test_vec1() {
    run_test(
        "vec1",
        vec![],
        "[1,2,3,4]\nfalse\nfalse\ntrue\n[1,2,3]\n[1,2,3]\n[1,2,3]\n[1,2,3]\n[1,2,3]\n[1,2,3]\n[1,2,3]\n[10,20]\n20\n0\n",
    );
}

#[test]
fn test_function_overloading() {
    run_test(
        "function_overloading",
        vec![],
        "a number\nHello\nHello world\n11\n",
    );
}

#[test]
fn test_type_check_1() {
    run_test("type_check/type_check_1", vec![], "a string\n");
}

#[test]
fn test_type_check_2() {
    run_test("type_check/type_check_2", vec![], "true\n");
}

#[test]
fn test_type_check_3() {
    run_test(
        "type_check/type_check_3",
        vec![],
        "Value: 10\nError: an error\n",
    );
}

#[test]
fn test_println() {
    run_test("println", vec![], "a string\n10\n");
}

#[test]
fn test_const() {
    run_test("const", vec![], "10\nè\ntrue\na string\n");
}

#[test]
fn test_write_file() {
    run_test("write_file", vec![], "Hello world\n1000\n");
}

#[test]
fn test_lambda_as_return_value() {
    run_test(
        "lambda_as_return_value",
        vec![],
        "2,3\n0,1\nSome(1),Some(1)\nSome(1),Some(1)\n",
    );
}

#[test]
fn test_lambda_in_struct() {
    run_test("lambda_in_struct", vec![], "1,1\n2,2\n3,3\n4,4\n5,5\n6,6\n");
}

#[test]
fn test_lambda_in_enum() {
    run_test("lambda_in_enum", vec![], "One 11\nTwo 9\n");
}

#[test]
fn test_root() {
    run_test("root", vec![], "Less\nEqual\nGreater\n");
}

#[test]
fn test_float_nasm() {
    run_test_with_target(
        "float",
        vec![],
        "-7.375000000\n-7.400000092\n-1.375000000\n-1.375432131\n-1.123456712\n-0.375000000\n-0.399999973\n-0.375432071\n0.000000000\n10.000000000\n20.100000379\n20.000999449\n-0.000000000\n-10.000000000\n-20.100000379\n-20.000999449\n10.000000000\n123456.000000000\n-10.000000000\n-123456.000000000\nSome(10)\nSome(-10)\n2.000000000\n5.000000000\n10.199999806\n9.800000188\n17.500000000\n8.199999806\n-8.199999806\ntrue\nfalse\nfalse\ntrue\nfalse\ntrue\ntrue\nfalse\n7.500000000\n7.500000000\n",
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
}

#[test]
fn test_float_c() {
    run_test_with_target(
        "float",
        vec![],
        "-7.375000000\n-7.400000000\n-1.375000000\n-1.375432100\n-1.123456700\n-0.375000000\n-0.400000000\n-0.375432100\n0.000000000\n10.000000000\n20.100000000\n20.001000000\n0.000000000\n-10.000000000\n-20.100000000\n-20.001000000\n10.000000000\n123456.000000000\n-10.000000000\n-123456.000000000\nSome(10)\nSome(-10)\n2.000000000\n5.000000000\n10.200000000\n9.800000000\n17.500000000\n8.200000000\n-8.200000000\ntrue\nfalse\nfalse\ntrue\nfalse\ntrue\ntrue\nfalse\n7.500000000\n7.500000000\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_uniform() {
    run_test("uniform", vec![], "30\n60\n60\n200\n10\n30\n");
}

#[test]
fn test_structpropertysetter() {
    run_test(
        "structpropertysetter",
        vec![],
        "p (10,20)\np1 (15,20)\np2 (30,20)\np (10,20)\nmoved (110,120)\n",
    );
}

#[ignore = "Is not reliable"]
#[test]
fn test_allocation() {
    run_test_with_target(
        "allocation",
        vec![],
        "92 bytes allocated and referenced\n1,2\n92 bytes allocated and referenced\n",
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
    // TODO C
}

#[test]
// #[timeout(1000)]
fn test_oop() {
    run_test(
        "oop",
        vec![],
        "[Circle(1,1,2),Rect(10,20,5,5),Point(4,5)]\n[Circle(101,101,2),Rect(110,120,5,5),Point(104,105)]\n[Point(1,1),Point(12,22),Point(4,5)]\n",
    );
}

#[test]
// #[timeout(1000)]
fn test_oopv2() {
    run_test(
        "oopv2",
        vec![],
        "[Circle(1,1,2),Rect(10,20,5,5),Point(4,5)]\n[Circle(101,101,2),Rect(110,120,5,5),Point(104,105)]\n[Point(1,1),Point(12,22),Point(4,5)]\n",
    );
}

#[test]
fn test_namespaces() {
    run_test("namespaces", vec![], "str ok\nint ok\nstr ok\nint ok\n");
}

#[test]
fn test_option() {
    run_test(
        "option",
        vec![],
        "Some(value = 2)\nSome(10)\nSome(1)\nSome(10)\nSome(1)\n10\n",
    );
}

#[test]
fn test_error_handling() {
    run_test(
        "error_handling",
        vec!["/tmp/error_handling.txt"],
        "c\nHello\n",
    );
}

#[test]
fn test_error_handling1() {
    run_test_with_target(
        "error_handling",
        vec!["unknown_folder/error_handling.txt"],
        "IOError(Error writing to file.)\n",
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
}

#[test]
fn test_error_handling1_c() {
    run_test_with_target(
        "error_handling",
        vec!["unknown_folder/error_handling.txt"],
        "IOError(Error creating file unknown_folder/error_handling.txt: No such file or directory)\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_list_pop_replace() {
    run_test(
        "list_pop_replace",
        Vec::new(),
        "Some(25)\n10,20\nSome(25)\n10,20,30\n",
    );
}

#[test]
fn test_result() {
    run_test(
        "result",
        Vec::new(),
        "ok(0)\nerr: An error\nok(2)\nok(value=0)\n",
    );
}

#[test]
fn test_if() {
    run_test("if", Vec::new(), "");
}

#[test]
fn test_curry() {
    run_test("curry", Vec::new(), "");
}

#[test]
fn test_assertions() {
    run_test("assertions", Vec::new(), "");
}

/*
#[test]
fn test_assertions_c() {
    run_test_with_target("assertions", Vec::new(), "", CompileTarget::C);
}

 */

#[test]
fn test_single_match() {
    run_test("single_match", Vec::new(), "Found\nNotFound\n");
}

#[test]
fn test_call_with_generics() {
    run_test("call_with_generics", Vec::new(), "Ok\nError: an error\n");
}

#[test]
fn test_printref() {
    run_test_no_verify("printref", Vec::new());
}

#[test]
fn test_structpropertysetter1() {
    run_test(
        "structpropertysetter1",
        Vec::new(),
        "p (Some(10),Some(20))\np1 (Some(20),Some(20))\n",
    );
}

#[test]
fn test_escape() {
    run_test("escape", vec![], "true\n'\n\"\n");
}

#[test]
fn test_test() {
    run_test_no_verify("test", vec![]);
}

#[test]
fn test_complex_expression2_asm() {
    run_test_with_target(
        "complex_expression2",
        vec![],
        "10\n10.100000379\n",
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
}

#[test]
fn test_complex_expression2_c() {
    run_test_with_target(
        "complex_expression2",
        vec![],
        "10\n10.100000000\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_iter() {
    run_test(
        "iter",
        vec![],
        "10,\n\n0,1,\n0,\n1,2,\n01\ntrue\nfalse\n1\n0,1,2,3,\n0,1,1,2,\n0,1,2,3,\n",
    );
}

#[test]
fn test_poly() {
    run_test("poly", vec![], "f\n20\n");
}

#[test]
fn test_matchmacro() {
    run_test_no_verify("matchmacro", vec![]);
}

#[test]
fn test_match() {
    run_test("match", vec![], "A\n");
}

#[test]
fn test_function_reference() {
    run_test_with_target(
        "function_reference",
        vec![],
        "101.200000000,102.200000000\n101,102\nint: 1\nint: 2\nfloat: 1.100000000\nfloat: 2.100000000\n2\n2\n",
        CompileTarget::C(COptions::default()),
    );

    run_test_with_target(
        "function_reference",
        vec![],
        "101.199996946,102.199996946\n101,102\nint: 1\nint: 2\nfloat: 1.100000020\nfloat: 2.099999901\n2\n2\n",
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
}

#[test]
fn test_consts() {
    run_test(
        "consts",
        vec![],
        "consts pub string: pub string\nconsts priv string: consts priv string\nanother priv string: another priv string\n",
    );
}

#[test]
fn test_type_classes() {
    run_test("type_classes", vec![], "11\n");
}

#[test]
fn test_print_macro() {
    // TODO: asm
    run_test_with_target(
        "macro/print_macro",
        vec![],
        "Hello Joe, how do you do?\nHello world\nNumber 1\nan int 10\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_tostring_macro() {
    // TODO: asm
    run_test_with_target(
        "macro/tostring_macro",
        vec![],
        "Circle(Point(10, 20), 5)\nShape(CircleShape(Circle(Point(10, 20), 5)))\nShape(NoShape())\nSVGLengthType(percentage())\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_format_macro() {
    // TODO: asm
    run_test_with_target(
        "macro/format_macro",
        vec![],
        "Hello Joe, how do you do?\nNumber 1\nan int 10\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_vec_macro() {
    // TODO: asm
    run_test_with_target(
        "macro/vec_macro",
        vec![],
        "[1,2,3,4,5,6,7,8,9,10]\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_testmock() {
    run_test_with_action(
        "testmock",
        vec![],
        "saved Amount(User(mocked user), 10)\n",
        CommandLineAction::Run,
        RasmProfile::Test,
    );
    /*

    let test_name = "testmock";

    let dir = TempDir::new("rasm_int_test").unwrap();

    let main = format!("resources/test/{}", test_name);

    let target = CompileTarget::C(COptions::default());
    let project = RasmProject::new(PathBuf::from(main));
    let mut command_line_options = CommandLineOptions::new(CommandLineAction::Run);
    command_line_options.profile = RasmProfile::Test;
    command_line_options.out = Some(dir.path().to_string_lossy().to_string());
    target.run(project, command_line_options);
    */
}

#[test]
fn test_recursion() {
    run_test("recursion", vec![], "\n");
}

#[test]
fn test_lens() {
    run_test(
        "lens",
        vec![],
        r#"Circle(Point(3, 3), 10)
Circle(Point(10, 3), 10)
Shape(Circle(Point(3, 3), 10))
Shape(Circle(Point(10, 3), 10))
Shapes(Shape(Circle(Point(3, 3), 10)))
Shapes(Shape(Circle(Point(10, 3), 10)))
Circle(Point(3, 3), 10)
Circle(Point(10, 3), 10)
"#,
    );
}

#[test]
fn test_lambda_vec() {
    run_test(
        "lambda_vec",
        vec![],
        "called aFunction 10\ncalled anotherFunction 10\nlambda1 10\nlambda2 10\n",
    );
}

#[test]
fn native_generic_call() {
    run_test_with_target(
        "native_generic_call",
        vec![],
        "Some(1)\nNone\nOk(20)\nErr(an error)\nNone\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn native_calls_in_line() {
    run_test_with_target(
        "native_calls_in_line",
        vec![],
        "1020\nhello\nT\nT1\n",
        CompileTarget::C(COptions::default()),
    );
}

#[test]
fn test_generic_visibility() {
    run_test(
        "generic_visibility",
        vec![],
        "my struct 3: MyStruct(hello, 3)\nmy struct: MyStruct(Hello)\nmy struct 4: MyStruct(hello, 4)\nmy struct: MyStruct(Hello, 10)\n",
    );
}

#[test]
fn test_generic_visibility_2() {
    run_test("generic_visibility_2", vec![], "someFunction\n");
}

// Compile tests

#[test]
fn test_gameoflife_compile() {
    compile_example("resources/examples/gameoflife", true);
}

#[test]
fn test_gameoflife_sdl_compile() {
    if std::env::var("SKIP_SDL_TESTS").is_err() {
        compile_example("resources/examples/gameoflife_sdl", true);
    }
}

#[test]
fn test_gameoflife_vec_compile() {
    compile_example("resources/examples/gameoflife_vec", true);
}

#[test]
fn test_gameoflife_vec_sdl_compile() {
    if std::env::var("SKIP_SDL_TESTS").is_err() {
        compile_example("resources/examples/gameoflife_vec_sdl", true);
    }
}

#[test]
fn test_breakout() {
    if std::env::var("SKIP_SDL_TESTS").is_err() {
        compile_example("resources/examples/breakout", true);
    }
}

#[test]
fn test_showimage() {
    if std::env::var("SKIP_SDL_TESTS").is_err() {
        compile_example("resources/examples/showimage", true);
    }
}

#[test]
fn test_bouncing_quads() {
    if std::env::var("SKIP_SDL_TESTS").is_err() {
        compile_example("resources/examples/bouncing_quads", true);
    }
}

#[test]
fn test_gameoflife_tc() {
    compile_example("resources/examples/gameoflife_tc", true);
}

fn run_test(test_name: &str, args: Vec<&str>, expected_output: &str) {
    run_test_with_target(
        test_name,
        args.clone(),
        expected_output,
        CompileTarget::Nasmi386(AsmOptions::default()),
    );
    run_test_with_target(
        test_name,
        args,
        expected_output,
        CompileTarget::C(COptions::default()),
    );
}

fn run_test_with_action(
    test_name: &str,
    args: Vec<&str>,
    expected_output: &str,
    action: CommandLineAction,
    profile: RasmProfile,
) {
    run_test_with_target_with_action(
        test_name,
        args.clone(),
        expected_output,
        CompileTarget::Nasmi386(AsmOptions::default()),
        action.clone(),
        profile.clone(),
    );
    run_test_with_target_with_action(
        test_name,
        args,
        expected_output,
        CompileTarget::C(COptions::default()),
        action,
        profile,
    );
}

fn run_test_with_target(
    test_name: &str,
    args: Vec<&str>,
    expected_output: &str,
    target: CompileTarget,
) {
    let dir = TempDir::new("rasm_int_test").unwrap();

    let mut main = format!("resources/test/{}", test_name);

    if !Path::new(&main).is_dir() {
        main = format!("{main}.rasm");
    }

    let executable = compile_with_target(&dir, &main, false, target);
    println!("Executable: {}", executable);
    execute(&executable, args, Some(expected_output));
}

fn run_test_with_target_with_action(
    test_name: &str,
    args: Vec<&str>,
    expected_output: &str,
    target: CompileTarget,
    action: CommandLineAction,
    profile: RasmProfile,
) {
    let dir = TempDir::new("rasm_int_test").unwrap();

    let mut main = format!("resources/test/{}", test_name);

    if !Path::new(&main).is_dir() {
        main = format!("{main}.rasm");
    }

    let executable = compile_with_target_with_action(&dir, &main, false, target, action, profile);
    execute(&executable, args, Some(expected_output));
}

fn run_test_no_verify(test_name: &str, args: Vec<&str>) {
    let dir = TempDir::new("rasm_int_test").unwrap();

    let mut main = format!("resources/test/{}", test_name);

    if !Path::new(&main).is_dir() {
        main = format!("{main}.rasm");
    }

    let executable = compile(&dir, &main, false);
    execute(&executable, args, None);
}

fn run(source: &str, args: Vec<&str>, expected_output: Option<&str>) {
    let dir = TempDir::new("rasm_int_test").unwrap();
    let executable = compile(&dir, source, false);
    execute(&executable, args.clone(), expected_output);
    let executable =
        compile_with_target(&dir, source, false, CompileTarget::C(COptions::default()));
    execute(&executable, args, expected_output);
}

fn compile_example(source: &str, only_compile: bool) {
    let dir = TempDir::new("rasm_int_test").unwrap();
    compile(&dir, source, only_compile);
    compile_with_target(
        &dir,
        source,
        only_compile,
        CompileTarget::C(COptions::default()),
    );
}

fn compile(dir: &TempDir, source: &str, only_compile: bool) -> String {
    compile_with_target(
        dir,
        source,
        only_compile,
        CompileTarget::Nasmi386(AsmOptions::default()),
    )
}

fn compile_with_target(
    dir: &TempDir,
    source: &str,
    only_compile: bool,
    target: CompileTarget,
) -> String {
    compile_with_target_with_action(
        dir,
        source,
        only_compile,
        target,
        CommandLineAction::Build,
        RasmProfile::Main,
    )
}

fn compile_with_target_with_action(
    dir: &TempDir,
    source: &str,
    only_compile: bool,
    target: CompileTarget,
    action: CommandLineAction,
    profile: RasmProfile,
) -> String {
    let source_without_extension = Path::new(source).with_extension("");
    let file_name = source_without_extension
        .file_name()
        .unwrap()
        .to_str()
        .unwrap();
    let dest = dir.path().to_str().unwrap();

    let target_name = match target {
        CompileTarget::Nasmi386(_) => NASMI386,
        CompileTarget::C(_) => C,
    };

    let mut args = vec![
        format!("{action}").to_lowercase(),
        source.to_owned(),
        "-o".to_string(),
        dest.to_owned(),
        "-t".to_string(),
        target_name.to_string(),
        "-P".to_string(),
        profile.path().to_string(),
    ];

    if only_compile {
        // it's needed for running some tests on github since we are not able to link
        args.push("--compile".to_owned());
    }

    let output = test_bin::get_test_bin("rasm")
        .args(args)
        .stdout(Stdio::inherit())
        .stderr(Stdio::inherit())
        .output()
        .expect("failed to start rasm");

    assert!(output.status.success());

    if profile == RasmProfile::Main {
        format!("{dest}/{file_name}")
    } else {
        format!("{dest}/{file_name}_{}", profile.safe_name())
    }
}

fn execute(executable: &str, args: Vec<&str>, expected_output: Option<&str>) {
    let failure_message = format!("failed to execute {}", executable);

    let output = Command::new(executable)
        .args(args)
        .stderr(Stdio::inherit())
        .output()
        .expect(&failure_message);

    if !output.status.success() {
        println!("{}", String::from_utf8_lossy(&output.stdout));
    }
    assert!(output.status.success());

    if let Some(eo) = expected_output {
        assert_eq!(String::from_utf8_lossy(&output.stdout), eo);
    }
}
