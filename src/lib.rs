#[cfg(feature = "window")]
pub mod audio;
pub mod compiler;
pub mod external;
pub mod external_functions;
pub mod format;
pub mod interpreter;
pub mod literal;
#[cfg(all(feature = "window", not(target_arch = "wasm32")))]
pub mod midi;
#[cfg(all(feature = "window", target_arch = "wasm32"))]
#[path = "midi_web.rs"]
pub mod midi;
pub(crate) mod midi_out;
pub mod parse;
pub mod precompiled;
pub mod preserve;
pub mod render_settings;
#[cfg(feature = "window")]
pub(crate) mod resample;
pub mod thread_sync;
pub(crate) mod value_text;
pub(crate) mod video;
pub mod vm;
pub mod web_bundle;
#[cfg(feature = "window")]
pub mod window;

#[derive(Debug)]
pub(crate) enum Never {}

pub use compiler::core::compile_easl_file_to_target;
pub use compiler::core::compile_easl_file_to_wgsl;
pub use compiler::core::compile_easl_source_to_target;
pub use compiler::core::compile_easl_source_to_wgsl;
pub use compiler::core::get_easl_program_info;
pub use compiler::core::load_easl_program_from_file;
pub use compiler::core::load_easl_program_from_sources;
pub use compiler::program::CompilerTarget;
pub use format::format_easl_source;
