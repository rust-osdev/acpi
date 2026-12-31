//! Creates fake mappings and responds to requests to read/write them.

use acpi::{
    Handle,
    Handler,
    MappedAmlTable,
    RawPhysicalMapping,
    aml::{AmlError, object::Object},
    sdt::{OemId, OemTableId, Signature},
};
use log::warn;
use pci_types::PciAddress;
use std::{
    mem::transmute_copy,
    ptr,
    ptr::{NonNull, copy_nonoverlapping},
    sync::{Arc, Mutex},
};

/// A [`Handler`] wrapper that logs every call to `info!` and then forwards it to an inner handler.
///
/// Use this Handler to have a logging style consistent with the [`acpi`] crate's tests.
#[derive(Clone)]
pub struct SystemMemoryHandler<H> {
    next_handler: H,
    storage: Arc<Mutex<Vec<u8>>>,
    start: usize,
}

impl<H> SystemMemoryHandler<H>
where
    H: Handler,
{
    /// Create a new instance of `SystemMemoryHandler`.
    ///
    /// For safety reasons, this should only be used when testing the Interpreter, and not if
    /// writing tests for other parts of the `acpi` crate.
    ///
    /// These reasons are discussed more in [`Self::map_physical_region`]
    pub fn new(next_handler: H, start: usize, length: usize) -> Self {
        Self { next_handler, storage: Arc::new(Mutex::new(vec![0u8; length])), start }
    }

    fn read<T>(&self, address: usize) -> T {
        let end = address + size_of::<T>();
        let store = self.storage.lock().unwrap();
        assert!(end < self.start + store.len());

        let offset = address - self.start;
        // Safety: We've checked the sizes, and know the target is readable. We know the result is
        // valid because this function is only used for primitive types, by this struct.
        let copy: T = unsafe { transmute_copy(&store[offset..offset + size_of::<T>()]) };

        copy
    }

    fn write<T>(&self, address: usize, data: &T) {
        warn!("Write {}", address);
        let end = address + size_of::<T>();
        let mut store = self.storage.lock().unwrap();
        assert!(end < self.start + store.len());

        let offset = address - self.start;

        let raw_bytes = ptr::from_ref(data) as *const u8;
        let store = &mut store.as_mut_slice()[offset..offset + size_of::<T>()];
        // Safety: We know the target is OK to write to, within the constraints of this Handler
        unsafe { copy_nonoverlapping(raw_bytes, store.as_mut_ptr(), size_of::<T>()) };
    }
}

impl<H> Handler for SystemMemoryHandler<H>
where
    H: Handler,
{
    unsafe fn map_physical_region<T>(&self, physical_address: usize, size: usize) -> RawPhysicalMapping<T> {
        assert!(size_of::<T>() <= size);

        let range_end = self.start + self.storage.lock().unwrap().len();
        let request_end = physical_address + size;
        assert!(physical_address >= self.start && physical_address < range_end);
        assert!(request_end >= self.start && request_end < range_end);

        // Shouldn't be possible to fail if the maths above is correct - this is belt and braces.
        let offset = physical_address.checked_sub(self.start).unwrap();

        // Safety: Let's face it, this isn't sound. It definitely allows violation of the Rust
        // aliasing rules. The mitigation is that this is test-only code, and we're not actually
        // too worried about plausible unsound side effects. If we find them appearing, we should
        // probably revisit this.
        let ptr = unsafe { self.storage.lock().unwrap().as_mut_ptr().add(offset) } as *mut T;
        let nn = NonNull::new(ptr).unwrap();

        // Safety: As above.
        unsafe { RawPhysicalMapping::new(physical_address, nn, size, size) }
    }

    unsafe fn unmap_physical_region<T>(&self, _region: RawPhysicalMapping<T>) {
        // Nothing to do.
    }

    fn read_u8(&self, address: usize) -> u8 {
        self.read(address)
    }

    fn read_u16(&self, address: usize) -> u16 {
        self.read(address)
    }

    fn read_u32(&self, address: usize) -> u32 {
        self.read(address)
    }

    fn read_u64(&self, address: usize) -> u64 {
        self.read(address)
    }

    fn write_u8(&self, address: usize, value: u8) {
        self.write(address, &value)
    }

    fn write_u16(&self, address: usize, value: u16) {
        self.write(address, &value)
    }

    fn write_u32(&self, address: usize, value: u32) {
        self.write(address, &value)
    }

    fn write_u64(&self, address: usize, value: u64) {
        self.write(address, &value)
    }

    fn read_io_u8(&self, port: u16) -> u8 {
        self.next_handler.read_io_u8(port)
    }

    fn read_io_u16(&self, port: u16) -> u16 {
        self.next_handler.read_io_u16(port)
    }

    fn read_io_u32(&self, port: u16) -> u32 {
        self.next_handler.read_io_u32(port)
    }

    fn write_io_u8(&self, port: u16, value: u8) {
        self.next_handler.write_io_u8(port, value);
    }

    fn write_io_u16(&self, port: u16, value: u16) {
        self.next_handler.write_io_u16(port, value);
    }

    fn write_io_u32(&self, port: u16, value: u32) {
        self.next_handler.write_io_u32(port, value);
    }

    fn read_pci_u8(&self, address: PciAddress, offset: u16) -> u8 {
        self.next_handler.read_pci_u8(address, offset)
    }

    fn read_pci_u16(&self, address: PciAddress, offset: u16) -> u16 {
        self.next_handler.read_pci_u16(address, offset)
    }

    fn read_pci_u32(&self, address: PciAddress, offset: u16) -> u32 {
        self.next_handler.read_pci_u32(address, offset)
    }

    fn write_pci_u8(&self, address: PciAddress, offset: u16, value: u8) {
        self.next_handler.write_pci_u8(address, offset, value);
    }

    fn write_pci_u16(&self, address: PciAddress, offset: u16, value: u16) {
        self.next_handler.write_pci_u16(address, offset, value);
    }

    fn write_pci_u32(&self, address: PciAddress, offset: u16, value: u32) {
        self.next_handler.write_pci_u32(address, offset, value);
    }

    fn nanos_since_boot(&self) -> u64 {
        self.next_handler.nanos_since_boot()
    }

    fn stall(&self, microseconds: u64) {
        self.next_handler.stall(microseconds);
    }

    fn sleep(&self, milliseconds: u64) {
        self.next_handler.sleep(milliseconds);
    }

    fn create_mutex(&self) -> Handle {
        self.next_handler.create_mutex()
    }

    fn acquire(&self, mutex: Handle, timeout: u16) -> Result<(), AmlError> {
        self.next_handler.acquire(mutex, timeout)
    }

    fn release(&self, mutex: Handle) {
        self.next_handler.release(mutex);
    }

    fn handle_debug(&self, object: &Object) {
        self.next_handler.handle_debug(object);
    }

    fn get_table_stream(
        &self,
        signature: &Signature,
        oem_id: &OemId,
        oem_table_id: &OemTableId,
    ) -> Option<impl MappedAmlTable> {
        self.next_handler.get_table_stream(signature, oem_id, oem_table_id)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::handlers::null_handler::NullHandler;

    #[test]
    fn basic_read_and_write() {
        let h = SystemMemoryHandler::new(NullHandler {}, 0, 0x1000);

        assert_eq!(h.read_u8(0x102), 0);
        h.write_u32(0x100, 0xffffffff);
        assert_eq!(h.read_u16(0x102), 0xffff);
    }
}
