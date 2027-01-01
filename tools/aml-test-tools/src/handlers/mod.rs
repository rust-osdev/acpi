//! A collection of [`handlers`](acpi::Handler) that might be useful when testing AML.
//!
//! These are all used by the [`acpi`] integration tests, or by `aml-tester`.

pub mod check_cmd_handler;
pub mod listed_response_handler;
pub mod logging_handler;
pub mod null_handler;
pub mod std_test_handler;
pub mod sys_memory_handler;
pub mod sys_timer_handler;
pub mod table_store_handler;
