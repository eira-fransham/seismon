#[cfg(feature = "dev-tools")]
mod dev;

use std::{path::PathBuf, process::ExitCode};

use clap::Parser;
use seismon::{
    app::{ClientAppConfig, ListenServerKind, build_client_app, stuff_cmds},
    client::check_game_dirs,
    common::default_base_dir,
};

#[derive(Parser, Debug)]
#[clap(version, about, long_about = None)]
struct Opt {
    /// The path to the directory that contains `id1` (the base game).
    #[arg(long, short = 'd')]
    base_dir: Option<PathBuf>,

    /// If specified, which mod to run.
    #[arg(long)]
    game: Option<String>,

    /// How to run the listen server.
    #[arg(long, value_enum, default_value_t)]
    listen_server_mode: ListenServerKind,

    /// Supply extra commands to run by passing, for example, `+somecmd arg1 arg2 arg3`.
    ///
    /// Each `+` starts a new command, so you can run multiple commands at startup if
    /// desired.
    commands: Vec<String>,
}

/// Set when relaunching after installing LibreQuake, to avoid relaunching forever if the install
/// somehow didn't produce an `id1` that we can find.
#[cfg(all(not(target_family = "wasm"), feature = "lq-auto-download"))]
const RELAUNCH_GUARD: &str = "SEISMON_LQ_INSTALLED";

/// The per-user directory that game data can be put in, and that LibreQuake is installed into.
#[cfg(all(not(target_family = "wasm"), feature = "lq-auto-download"))]
fn data_dir() -> Option<PathBuf> {
    directories::ProjectDirs::from("com", "eira-fransham", "seismon")
        .map(|dirs| dirs.data_dir().to_owned())
}

/// Finds the directory containing `id1`: `--base-dir` if given, otherwise the current directory
/// or else the per-user data directory. If neither contains `id1`, offers to install LibreQuake
/// into the data directory. `Err` means that the process should exit with the given code.
fn find_base_dir(opt: &Opt) -> Result<PathBuf, ExitCode> {
    if let Some(base_dir) = &opt.base_dir {
        return Ok(base_dir.clone());
    }

    let cwd = default_base_dir();
    if cwd.join("id1").is_dir() {
        return Ok(cwd);
    }

    #[cfg(all(not(target_family = "wasm"), feature = "lq-auto-download"))]
    if let Some(data_dir) = data_dir() {
        if data_dir.join("id1").is_dir() {
            return Ok(data_dir);
        }

        if std::env::var_os(RELAUNCH_GUARD).is_some() {
            eprintln!(
                "error: LibreQuake was installed, but {} doesn't exist",
                data_dir.join("id1").display()
            );
            return Err(ExitCode::FAILURE);
        }

        if let Err(e) = std::fs::create_dir_all(&data_dir) {
            eprintln!("error: couldn't create {}: {e}", data_dir.display());
            return Err(ExitCode::FAILURE);
        }

        return Err(match seismon_lq_downloader::run(data_dir) {
            seismon_lq_downloader::DownloadOutcome::Installed => relaunch(),
            seismon_lq_downloader::DownloadOutcome::Quit => ExitCode::SUCCESS,
        });
    }

    // `check_game_dirs` reports the missing `id1`.
    Ok(cwd)
}

/// Runs this binary again with the same arguments. A window can't be created after the
/// downloader's has been closed, as only one event loop can ever be created per process.
#[cfg(all(not(target_family = "wasm"), feature = "lq-auto-download"))]
fn relaunch() -> ExitCode {
    let exe = match std::env::current_exe() {
        Ok(exe) => exe,
        Err(e) => {
            eprintln!("error: couldn't find the path of the seismon executable: {e}");
            return ExitCode::FAILURE;
        }
    };

    let mut command = std::process::Command::new(&exe);
    command.args(std::env::args_os().skip(1)).env(RELAUNCH_GUARD, "1");

    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt as _;

        // Only returns on failure.
        let e = command.exec();
        eprintln!("error: couldn't relaunch {}: {e}", exe.display());
        ExitCode::FAILURE
    }

    #[cfg(not(unix))]
    match command.status() {
        Ok(status) => ExitCode::from(status.code().unwrap_or(1) as u8),
        Err(e) => {
            eprintln!("error: couldn't relaunch {}: {e}", exe.display());
            ExitCode::FAILURE
        }
    }
}

fn main() -> ExitCode {
    let opt = Opt::parse();

    let base_dir = match find_base_dir(&opt) {
        Ok(base_dir) => base_dir,
        Err(code) => return code,
    };
    if let Err(e) = check_game_dirs(&base_dir, opt.game.as_deref()) {
        // Logging isn't set up until the app is built, so print directly.
        eprintln!("error: {e}");
        return ExitCode::FAILURE;
    }

    let mut app = build_client_app(ClientAppConfig {
        game: opt.game.clone(),
        listen_server: opt.listen_server_mode,
        commands: stuff_cmds(&opt.commands),
        ..ClientAppConfig::new(base_dir)
    });

    #[cfg(feature = "screen-record")]
    app.add_plugins(bevy_dev_tools::EasyScreenRecordPlugin {
        toggle: bevy::input::keyboard::KeyCode::F12,
        ..Default::default()
    });

    #[cfg(feature = "dev-tools")]
    app.add_plugins(dev::DevtoolsPlugins);

    app.run();

    0.into()
}
