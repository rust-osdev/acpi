mod test_infra;

use acpi::{
    Handle,
    Handler,
    MappedAmlTable,
    RawPhysicalMapping,
    aml::AmlError,
    sdt::{OemId, OemTableId, Signature},
};
use aml_test_tools::{
    RunTestResult,
    handlers::{
        null_handler::NullHandler,
        std_test_handler::{construct_std_handler, create_mutex, read_u8},
    },
    new_interpreter,
    result::ExpectedResult,
    run_test_for_string,
    tables::TestAcpiTable,
};
use pci_types::PciAddress;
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

    const AML: &str = r#"DefinitionBlock("", "DSDT", 1, "RSACPI", "TABLES", 1) {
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

#[test]
fn missing_table_returns_zero() {
    const AML: &str = r#"DefinitionBlock("", "DSDT", 1, "RSACPI", "TABLES", 1) {
    Method (MAIN) {
        // This table is not present in a NullHandler
        Local0 = LoadTable("EXTR", "OEMID", "OEMTID", "", "", 0);

        // Local0 should be zero - indicating that the load failed, but the test passed.
        Return (Local0)
    }
}
"#;

    test_infra::run_aml_test(AML, NullHandler);
}

#[test]
fn bad_length_is_rejected() {
    // There's a bit hidden behind the scenes here - the "BadTableHandler" returns a wrongly sized
    // table to the `LoadTable` request, so `LoadTable` should fail.
    const AML: &str = r#"DefinitionBlock("", "DSDT", 1, "RSACPI", "TABLES", 1) {
    Method (MAIN) {
        Local0 = LoadTable("EXTR", "OEMID", "OEMTID", "", "", 0);

        // Local0 should be zero - indicating that the load failed, but the test passed.
        Return (Local0)
    }
}
"#;

    test_infra::run_aml_test(AML, BadTableHandler);
}

#[derive(Clone)]
// Simply returns a table that has the wrong length, to check it is rejected.
struct BadTableHandler;

impl Handler for BadTableHandler {
    unsafe fn map_physical_region<T>(&self, _physical_address: usize, _size: usize) -> RawPhysicalMapping<T> {
        todo!()
    }

    unsafe fn unmap_physical_region<T>(&self, _region: RawPhysicalMapping<T>) {}

    fn read_u8(&self, _address: usize) -> u8 {
        0
    }

    fn read_u16(&self, _address: usize) -> u16 {
        0
    }

    fn read_u32(&self, _address: usize) -> u32 {
        0
    }

    fn read_u64(&self, _address: usize) -> u64 {
        0
    }

    fn write_u8(&self, _address: usize, _value: u8) {}

    fn write_u16(&self, _address: usize, _value: u16) {}

    fn write_u32(&self, _address: usize, _value: u32) {}

    fn write_u64(&self, _address: usize, _value: u64) {}

    fn read_io_u8(&self, _port: u16) -> u8 {
        0
    }

    fn read_io_u16(&self, _port: u16) -> u16 {
        0
    }

    fn read_io_u32(&self, _port: u16) -> u32 {
        0
    }

    fn write_io_u8(&self, _port: u16, _value: u8) {}

    fn write_io_u16(&self, _port: u16, _value: u16) {}

    fn write_io_u32(&self, _port: u16, _value: u32) {}

    fn read_pci_u8(&self, _address: PciAddress, _offset: u16) -> u8 {
        0
    }

    fn read_pci_u16(&self, _address: PciAddress, _offset: u16) -> u16 {
        0
    }

    fn read_pci_u32(&self, _address: PciAddress, _offset: u16) -> u32 {
        0
    }

    fn write_pci_u8(&self, _address: PciAddress, _offset: u16, _value: u8) {}

    fn write_pci_u16(&self, _address: PciAddress, _offset: u16, _value: u16) {}

    fn write_pci_u32(&self, _address: PciAddress, _offset: u16, _value: u32) {}

    fn nanos_since_boot(&self) -> u64 {
        1000
    }

    fn stall(&self, _microseconds: u64) {}

    fn sleep(&self, _milliseconds: u64) {}

    fn create_mutex(&self) -> Handle {
        Handle(0)
    }

    fn acquire(&self, _mutex: Handle, _timeout: u16) -> Result<(), AmlError> {
        Ok(())
    }

    fn release(&self, _mutex: Handle) {}

    fn get_table_stream(
        &self,
        _signature: &Signature,
        _oem_id: &OemId,
        _oem_table_id: &OemTableId,
    ) -> Option<impl MappedAmlTable> {
        // `TestAcpiTable::try_from` will only construct *valid* tables. So to make an *invalid*
        // one, such as we wish to return, it's necessary to corrupt the table after creation - this
        // is done through the `raw_mut` call.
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
        let mut t = TestAcpiTable::try_from(&TABLE[..]).unwrap();

        let raw_buf = t.raw_mut();
        raw_buf[4] = 0x41;

        Some(t)
    }
}
