//! `seismon-bench client`: the full game, with a window, renderer, audio and listen server.

use std::{
    path::PathBuf,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};

use bevy::{
    diagnostic::{DiagnosticsStore, EntityCountDiagnosticsPlugin},
    prelude::*,
    render::{
        diagnostic::RenderDiagnosticsPlugin,
        view::window::screenshot::{Screenshot, ScreenshotCaptured, save_to_disk},
    },
    time::TimeUpdateStrategy,
    window::PresentMode,
};
use seismon::{
    app::{ClientAppConfig, ListenServerKind, build_client_app, stuff_cmds},
    client::{ClientGameState, ScriptedInput, SendInputSystems},
    common::{
        net::{ClientMessage, ClientPayload},
        perf::{self, PerfCountersPlugin},
    },
    listen::NoFocusPause,
};

use crate::{
    CommonArgs,
    hooks::ServerHooks,
    input::{InputSource, Recorder},
    report::{Report, Samples},
};

#[derive(clap::Args, Debug)]
pub struct ClientArgs {
    #[command(flatten)]
    pub common: CommonArgs,

    /// How many frames to measure, after the warmup.
    #[arg(long, default_value_t = 1200)]
    pub frames: usize,

    /// How to run the listen server.
    #[arg(long, value_enum, default_value_t)]
    pub listen_server_mode: ListenServerKind,

    /// Advance game time by exactly this many seconds each frame, instead of by the real time.
    /// Only deterministic with `--listen-server-mode single-threaded`, as the server thread paces
    /// itself with the real time.
    #[arg(long)]
    pub fixed_dt: Option<f64>,

    /// The window size.
    #[arg(long, default_value = "1920x1080", value_parser = parse_resolution)]
    pub resolution: (u32, u32),

    /// Pause the server shortly after spawning, to measure the client and renderer alone.
    #[arg(long)]
    pub pause_server: bool,

    /// Give up if the level isn't running after this many seconds.
    #[arg(long, default_value_t = 120.)]
    pub load_timeout: f64,

    /// Don't add Bevy's `RenderDiagnosticsPlugin` (CPU and, where supported, GPU time of each
    /// render pass). On Metal only CPU times are recorded.
    #[arg(long)]
    pub no_render_diagnostics: bool,

    /// Save a screenshot of the window here once the measurement ends (e.g. to compare how a
    /// change looks).
    #[arg(long)]
    pub screenshot: Option<PathBuf>,

    /// Extra client console commands, as for `seismon` (e.g. `+r_drawviewmodel 0`).
    #[arg(last = true)]
    pub client_cmds: Vec<String>,
}

fn parse_resolution(s: &str) -> Result<(u32, u32), String> {
    let (w, h) = s.split_once('x').ok_or_else(|| format!("expected WxH, found {s:?}"))?;
    Ok((
        w.parse().map_err(|e| format!("{w:?}: {e}"))?,
        h.parse().map_err(|e| format!("{h:?}: {e}"))?,
    ))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Loading,
    Warmup,
    Measuring,
    /// Waiting for `--screenshot` to be saved.
    Screenshot,
    Done,
}

#[derive(Resource)]
struct Bench {
    phase: Phase,
    /// Frames since the level started running (for input).
    frame: usize,
    /// Frames in the current phase.
    phase_frames: usize,
    warmup: usize,
    frames: usize,
    tick_len: Duration,
    started: Instant,
    load_timeout: Duration,
    measure_start: Option<Instant>,
    frame_start: Option<Instant>,
    last_frame_start: Option<Instant>,
    input: InputSource,
    recorder: Option<Recorder>,
    samples: Samples,
    /// Where the finished report goes, as the app owns this resource.
    result: Arc<Mutex<Option<Result<Report, String>>>>,
    report: Option<Report>,
    screenshot: Option<PathBuf>,
    /// Set once the screenshot has been saved.
    screenshot_saved: Arc<AtomicBool>,
}

pub fn run(args: ClientArgs) -> Result<Report, String> {
    let ClientArgs {
        common,
        frames,
        listen_server_mode,
        fixed_dt,
        resolution,
        pause_server,
        load_timeout,
        no_render_diagnostics,
        screenshot,
        client_cmds,
    } = args;

    let base_dir = common.base_dir()?;
    seismon::client::check_game_dirs(&base_dir, common.game.as_deref())
        .map_err(|e| e.to_string())?;

    let hooks = ServerHooks {
        cmds: std::iter::once(format!("sv_seed {}", common.seed))
            .chain(common.server_cmds())
            .collect(),
        pos: common.pos()?,
        god: common.god,
        pause: pause_server,
    };

    let mut cmds = vec!["+map".to_owned(), common.map.clone()];
    cmds.extend(client_cmds);
    let tick_len = fixed_dt.map(Duration::from_secs_f64).unwrap_or(common.tick());

    let mut app = build_client_app(ClientAppConfig {
        game: common.game.clone(),
        listen_server: listen_server_mode,
        commands: stuff_cmds(&cmds),
        resolution,
        present_mode: PresentMode::AutoNoVsync,
        configure_server: Some(Arc::new(move |server: &mut App| hooks.install(server))),
        log_filter: Some(common.log_filter()),
        ..ClientAppConfig::new(base_dir)
    });

    app.insert_resource(NoFocusPause)
        .add_plugins(EntityCountDiagnosticsPlugin::default());
    if perf::COUNTERS_ENABLED {
        app.add_plugins(PerfCountersPlugin);
    }
    // `trace_tracy` adds it already, for GPU zones.
    if !no_render_diagnostics && !app.is_plugin_added::<RenderDiagnosticsPlugin>() {
        app.add_plugins(RenderDiagnosticsPlugin);
    }
    if let Some(dt) = fixed_dt {
        app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_secs_f64(dt)));
    }

    let result = Arc::new(Mutex::new(None));
    let mut report =
        Report::new("client", common.label(), common.game.clone(), common.map.clone());
    if fixed_dt.is_some() && listen_server_mode == ListenServerKind::MultiThreaded {
        report.notes.push(
            "--fixed-dt with a multi-threaded listen server: the server still runs in real time"
                .into(),
        );
    }
    if !perf::COUNTERS_ENABLED {
        report.notes.push("Built without `perf-counters`, so there are no counters".into());
    }

    app.insert_resource(Bench {
        phase: Phase::Loading,
        frame: 0,
        phase_frames: 0,
        warmup: common.warmup,
        frames,
        tick_len,
        started: Instant::now(),
        load_timeout: Duration::from_secs_f64(load_timeout),
        measure_start: None,
        frame_start: None,
        last_frame_start: None,
        input: InputSource::new(common.input.clone(), frames)?,
        recorder: common.record_input.as_deref().map(Recorder::create).transpose()?,
        samples: Samples::default(),
        result: result.clone(),
        report: Some(report),
        screenshot,
        screenshot_saved: default(),
    })
    .add_systems(First, start_frame)
    .add_systems(PreUpdate, drive_input.before(SendInputSystems))
    .add_systems(PostUpdate, record_input)
    .add_systems(Last, end_frame.after(perf::report_counters));

    app.run();

    let result = result.lock().unwrap().take();
    result.unwrap_or_else(|| Err("The app exited before the benchmark finished".into()))
}

fn start_frame(mut bench: ResMut<Bench>) {
    let now = Instant::now();
    bench.last_frame_start = bench.frame_start.replace(now);
}

fn drive_input(
    mut bench: ResMut<Bench>,
    state: Option<Res<State<ClientGameState>>>,
    mut scripted: ResMut<ScriptedInput>,
) {
    if !state.is_some_and(|state| *state.get() == ClientGameState::InGame) {
        return;
    }
    let frame = bench.frame;
    bench.frame += 1;
    scripted.0 = bench.input.get(frame, bench.tick_len);
}

fn record_input(mut bench: ResMut<Bench>, mut messages: MessageReader<ClientMessage>) {
    for msg in messages.read() {
        let ClientPayload::Structured(cmds) = &msg.payload else {
            continue;
        };
        if let Some(recorder) = &mut bench.recorder {
            for cmd in cmds.iter() {
                recorder.record(cmd);
            }
        }
    }
}

fn end_frame(
    mut commands: Commands,
    mut bench: ResMut<Bench>,
    state: Option<Res<State<ClientGameState>>>,
    diagnostics: Res<DiagnosticsStore>,
    mut exit: MessageWriter<AppExit>,
) {
    let bench = &mut *bench;
    let in_game = state.is_some_and(|state| *state.get() == ClientGameState::InGame);
    let now = Instant::now();

    match bench.phase {
        Phase::Loading => {
            if in_game {
                info!("Level running after {:.2}s", bench.started.elapsed().as_secs_f64());
                bench.phase = Phase::Warmup;
                bench.phase_frames = 0;
            } else if bench.started.elapsed() > bench.load_timeout {
                *bench.result.lock().unwrap() =
                    Some(Err(format!("The level wasn't running after {:?}", bench.load_timeout)));
                bench.phase = Phase::Done;
                exit.write(AppExit::error());
            }
            return;
        }
        Phase::Warmup => {
            bench.phase_frames += 1;
            if bench.phase_frames >= bench.warmup {
                bench.phase = Phase::Measuring;
                bench.phase_frames = 0;
                bench.measure_start = Some(now);
            }
            return;
        }
        Phase::Measuring => {}
        Phase::Screenshot => {
            if bench.screenshot_saved.load(Ordering::Relaxed) {
                bench.phase = Phase::Done;
                exit.write(AppExit::Success);
            }
            return;
        }
        Phase::Done => return,
    }

    if let Some(report) = &mut bench.report
        && !in_game
        && !report.notes.iter().any(|note| note.contains("stopped running"))
    {
        report.notes.push(format!(
            "The level stopped running {} frames into the measurement",
            bench.phase_frames
        ));
    }

    if let (Some(start), Some(last_start)) = (bench.frame_start, bench.last_frame_start) {
        // From the start of the last frame to the start of this one: the whole frame, including
        // waiting for the renderer.
        bench.samples.push("frame_ms", (start - last_start).as_secs_f64() * 1000.);
        // The main schedule of this frame, excluding the wait for the renderer at its start.
        bench.samples.push("main_ms", (now - start).as_secs_f64() * 1000.);
    }

    // Each diagnostic measured this frame.
    let frame_start = bench.frame_start.unwrap_or(now);
    for diagnostic in diagnostics.iter() {
        let Some(measurement) = diagnostic.measurement() else {
            continue;
        };
        if measurement.time < frame_start {
            continue;
        }
        let path = diagnostic.path().as_str();
        let name = match path.strip_prefix("seismon/") {
            Some(counter) => format!("counter/{counter}"),
            None => format!("diag/{path}"),
        };
        bench.samples.push(&name, measurement.value);
    }

    bench.phase_frames += 1;
    if bench.phase_frames >= bench.frames {
        bench.phase = Phase::Done;
        if let Some(recorder) = &mut bench.recorder {
            recorder.flush();
        }
        let mut report = bench.report.take().unwrap();
        report.wall_secs = bench.measure_start.map_or(0., |start| start.elapsed().as_secs_f64());
        if let Some(len) = bench.input.recording_len()
            && len < bench.frame
        {
            report.notes.push(format!(
                "The recording ran out after {len} of {} frames, then stood still",
                bench.frame
            ));
        }
        std::mem::take(&mut bench.samples).finish(&mut report, &["frame_ms"]);
        *bench.result.lock().unwrap() = Some(Ok(report));

        if let Some(path) = &bench.screenshot {
            let saved = bench.screenshot_saved.clone();
            commands
                .spawn(Screenshot::primary_window())
                .observe(save_to_disk(path.clone()))
                .observe(move |_: On<ScreenshotCaptured>| saved.store(true, Ordering::Relaxed));
            bench.phase = Phase::Screenshot;
        } else {
            exit.write(AppExit::Success);
        }
    }
}
