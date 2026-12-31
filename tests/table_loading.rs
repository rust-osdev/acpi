mod test_infra;

use aml_test_tools::{
    RunTestResult,
    handlers::null_handler::NullHandler,
    new_interpreter,
    result::ExpectedResult,
    run_test_for_string,
};
use std::assert_matches;

#[test]
fn direct_root_table_return() {
    const AML: &str = r#"
DefinitionBlock("", "DSDT", 2, "RSACPI", "TABLES", 1) {
    Return (4)
}
"#;

    let interpreter = new_interpreter(NullHandler);
    assert_matches!(
        run_test_for_string(AML, interpreter, &Some(ExpectedResult::Integer(4)), None),
        RunTestResult::Pass(_)
    );
}
