use std::env::current_dir;

use anyhow::anyhow;
use clap::Parser;
use scan_core::{Oracle, Scan, Tracer};

use crate::CliScheduler;

const ALL_PROPS_ERR: &str =
    "the --all flag is incompatible with individually-specified properties.\n
Examples:
'scan PATH/TO/MODEL trace' executes the model once and writes the trace to disk
'scan PATH/TO/MODEL verify PROPERTY_1 PROPERTY_2' executes the model once and writes the trace to disk, classifying it according to verification outcome of the properties PROPERTY_1 and PROPERTY_2 together over the model
'scan PATH/TO/MODEL verify --all' executes the model once and writes the trace to disk, and classifying it according to verification outcome of all specified properties together over the model";

/// Produce execution traces.
#[derive(Debug, Clone, Parser)]
#[deny(missing_docs)]
pub(crate) struct TraceArgs {
    /// Scheduling strategy used to sample executions.
    #[arg(long, value_enum)]
    pub(crate) scheduler: Option<CliScheduler>,
    /// Space-separated list of properties to verify while tracing.
    pub(crate) properties: Vec<String>,
    /// Space-separated list of properties to assume.
    #[arg(long)]
    pub(crate) assume: Vec<String>,
    /// Verify all properties found in the model specification while tracing.
    /// It is equivalent to listing all of the properties.
    #[arg(short, long)]
    pub(crate) all: bool,
    /// Number of traces to save.
    #[arg(long, default_value_t = 1)]
    pub(crate) traces: usize,
    /// Run the model execution on a single thread.
    ///
    /// By default, SCAN uses multi-threading.
    /// Use this flag to run the model on a single thread.
    ///
    /// WARNING: only the running of the model is single-threaded.
    /// Other related functionalities, including model parsing and building, etc.,
    /// might still be running multiple threads.
    #[arg(long)]
    pub(crate) single_thread: bool,
    // /// TODO: Do not compress the saved traces.
    // #[arg(long)]
    // pub(crate) uncompressed: bool,
}

impl TraceArgs {
    pub(crate) fn validate(&self) -> anyhow::Result<()> {
        if !self.properties.is_empty() && self.all {
            Err(anyhow!(ALL_PROPS_ERR))
        } else {
            Ok(())
        }
    }

    pub(crate) fn trace<'a, Od, Tr>(
        &self,
        model: &str,
        scan: &'a Scan<Od>,
        model_data: &'a Tr::ModelData,
    ) -> anyhow::Result<()>
    where
        Od: Oracle + Clone + Sync + 'a,
        Tr: Tracer<'a>,
        Tr::ModelData: Sync,
    {
        let path = new_traces_dir()?;
        scan.traces::<Tr>(
            self.traces,
            &path,
            model_data,
            self.scheduler.unwrap_or(CliScheduler::Uniform).into(),
            self.single_thread,
        )?;
        println!("trace computation for model '{model}' completed");
        Ok(())
    }
}

fn new_traces_dir() -> std::io::Result<std::path::PathBuf> {
    const FOLDER: &str = "traces";

    let mut path = current_dir()?;
    for i in 0.. {
        path.push(format!("{}_{i:02}", FOLDER));
        if std::fs::exists(&path)? {
            assert!(path.pop());
        } else {
            break;
        }
    }
    Ok(path)
}
