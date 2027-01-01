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
pub struct TestAcpiTable(Vec<u8>);

unsafe impl AcpiTable for TestAcpiTable {
    // Not strictly true, but good enough for these purposes.
    const SIGNATURE: Signature = Signature::SSDT;

    fn header(&self) -> &SdtHeader {
        unsafe { &*(self.raw().as_ptr().cast::<SdtHeader>()) }
    }

    unsafe fn raw(&self) -> &[u8] {
        self.0.as_slice()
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

        Ok(Self(content))
    }
}

impl TestAcpiTable {
    /// The contents of the table (i.e. without the header)
    pub fn content(&self) -> &[u8] {
        &self.0[AML_TABLE_HEADER_LENGTH..]
    }

    /// The header for the table
    // Saves users importing `AcpiTable` if they don't need it.
    pub fn header(&self) -> &SdtHeader {
        AcpiTable::header(self)
    }

    /// Allows editing a table in test scenarios.
    ///
    /// This may be useful for adding "corruption" to test certain error handling paths.
    pub fn raw_mut(&mut self) -> &mut [u8] {
        self.0.as_mut_slice()
    }
}

/// Construct a Vec of AML tables from a slice of bytes.
pub fn bytes_to_tables(bytes: &[u8]) -> Result<Vec<TestAcpiTable>, &'static str> {
    let mut tables = Vec::new();
    let mut offset = 0;

    while offset < bytes.len() {
        let table = TestAcpiTable::try_from(&bytes[offset..])?;
        offset += table.header().length as usize;
        tables.push(table);
    }

    Ok(tables)
}
