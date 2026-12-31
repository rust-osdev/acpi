mod test_infra;

use aml_test_tools::{
    RunTestResult,
    handlers::{
        null_handler::NullHandler,
        std_test_handler::{construct_std_handler, create_mutex, read_u8},
    },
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

#[test]
fn load_from_field_unit() {
    // "Borrowed" from uacpi-table-loading-0.asl
    //
    // Method (PRT0, 0, NotSerialized) {
    //     Return(Concatenate("Hello ", \MAIN.WRLD))
    // }
    const TABLE: [u8; 64] = [
        0x53, 0x53, 0x44, 0x54, 0x40, 0x00, 0x00, 0x00, /* 00000000    "SSDT@..." */
        0x02, 0x86, 0x75, 0x54, 0x45, 0x53, 0x54, 0x00, /* 00000008    "..uTEST." */
        0x54, 0x45, 0x53, 0x54, 0x54, 0x41, 0x42, 0x4C, /* 00000010    "TESTTAB0" */
        0xF0, 0xF0, 0xF0, 0xF0, 0x49, 0x4E, 0x54, 0x4C, /* 00000018    "....INTL" */
        0x31, 0x03, 0x22, 0x20, 0x14, 0x1B, 0x50, 0x52, /* 00000020    "1." ..PR" */
        0x54, 0x30, 0x00, 0xA4, 0x73, 0x0D, 0x48, 0x65, /* 00000028    "T0..s.He" */
        0x6C, 0x6C, 0x6F, 0x20, 0x00, 0x5C, 0x2E, 0x4D, /* 00000030    "llo .\.M" */
        0x41, 0x49, 0x4E, 0x57, 0x52, 0x4C, 0x44, 0x00, /* 00000038    "AINWRLD." */
    ];

    const AML: &str = r#"DefinitionBlock("", "DSDT", 1, "RSACPI", "OPREG", 1) {
    OperationRegion(MEM, SystemMemory, 0x40000, 0x1000)
    Field(MEM, ByteAcc, NoLock, Preserve) {
        TABL, 512
    }

    External(\PRT0, MethodObj)

    Method (MAIN) {
        Name (WRLD, "World")
        Load (TABL, Local0)

        Local0 = PRT0()
        Return (Local0 != "Hello World")
    }
}
"#;

    let mut expected_commands = vec![create_mutex()];
    for i in 0..64 {
        expected_commands.push(read_u8(0x40000 + i, TABLE[i]));
    }

    let handler = construct_std_handler(expected_commands);
    test_infra::run_aml_test(AML, handler);
}
