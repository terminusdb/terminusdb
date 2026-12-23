//! TerminusDB webserver crate.
//!
//! This crate provides an Axum/Tokio webserver that runs inside the
//! SWI-Prolog process and is loaded through the existing `librust.dylib`.

pub mod config;
pub mod connection;
pub mod dispatch;
pub mod index_handoff;
pub mod indexer;
pub mod log;
pub mod plugin;
pub mod routes;
pub mod server;

/// Install the webserver predicates into the Prolog runtime.
///
/// Called from `terminusdb_community::install()` during dylib load.
pub fn install() {
    crate::log::install_log_shim();
    plugin::register();
    indexer::register();
    connection::register();
}
