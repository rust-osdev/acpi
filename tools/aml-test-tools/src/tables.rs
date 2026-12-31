//! A basic interpreter to extract ACPI tables from byte-slices.

use acpi::{
    AcpiTable,
    MappedAmlTable,
    sdt::{SdtHeader, Signature},
};
use std::mem::transmute;

const AML_TABLE_HEADER_LENGTH: usize = size_of::<SdtHeader>();

/// An ACPI table separated into header and content.
///
/// This is not provided in the main crate as it is unnecessary - but it is useful for testing.
#[derive(Clone, Debug)]
pub struct TestAcpiTable {
    /// A parsed copy of the table's header
    header: SdtHeader,

    /// The raw bytecode for the table, including the header
    raw: Vec<u8>,
}

unsafe impl AcpiTable for TestAcpiTable {
    // Not strictly true, but good enough for these purposes.
    const SIGNATURE: Signature = Signature::SSDT;

    fn header(&self) -> &SdtHeader {
        &self.header
    }

    unsafe fn raw(&self) -> &[u8] {
        self.raw.as_slice()
    }
}

impl MappedAmlTable for TestAcpiTable {}

impl TryFrom<&[u8]> for TestAcpiTable {
    type Error = &'static str;

    fn try_from(bytes: &[u8]) -> Result<Self, Self::Error> {
        if bytes.len() < AML_TABLE_HEADER_LENGTH {
            return Err("Buffer shorter than table header");
        }

        let mut header_bytes: [u8; AML_TABLE_HEADER_LENGTH] = [0; AML_TABLE_HEADER_LENGTH];
        header_bytes.copy_from_slice(&bytes[..AML_TABLE_HEADER_LENGTH]);
        let header: SdtHeader = unsafe { transmute(header_bytes) };

        if header.length < AML_TABLE_HEADER_LENGTH as u32 {
            return Err("AML table header reported length too short");
        }

        let content = bytes[0..header.length as usize].to_vec();

        Ok(Self { header, raw: content })
    }
}

/// Provide accessor functions for the two fields - don't provide write access so that `content`
/// and `header` can't get out of sync with each other.
impl TestAcpiTable {
    /// The contents of the table (i.e. without the header)
    pub fn content(&self) -> &[u8] {
        &self.raw[AML_TABLE_HEADER_LENGTH..]
    }

    pub fn header(&self) -> &SdtHeader {
        &self.header
    }
}

/// Construct a Vec of AML tables from a slice of bytes.
pub fn bytes_to_tables(bytes: &[u8]) -> Result<Vec<TestAcpiTable>, &'static str> {
    let mut tables = Vec::new();
    let mut offset = 0;

    while offset < bytes.len() {
        let table = TestAcpiTable::try_from(&bytes[offset..])?;
        offset += table.header.length as usize;
        tables.push(table);
    }

    Ok(tables)
}
