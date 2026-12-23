use std::{
    io::{self, BufRead, BufReader, Write},
    path::{Path, PathBuf},
    process::{Child, ChildStdin, Command, Stdio},
    sync::{mpsc, Arc, Mutex},
    thread,
    time::Duration,
};

type Input = Arc<Mutex<Option<ChildStdin>>>;

pub struct Server {
    child: Child,
    input: Input,
    jobs: Option<PdfJobs>,
}

/// HTML files that the server wants as PDF, and the way to answer.
#[allow(dead_code)] // examples do not print
pub struct PdfJobs {
    pub requests: mpsc::Receiver<(u32, PathBuf)>,
    input: Input,
}

#[allow(dead_code)]
impl PdfJobs {
    pub fn reply(&self, id: u32, result: Result<&Path, &String>) {
        let (ok, text) = match result {
            Ok(path) => (1, path.display().to_string()),
            Err(err) => (0, err.replace(['\r', '\n'], " ")),
        };
        if let Some(input) = self.input.lock().unwrap().as_mut() {
            let line = format!("response: convert-to-pdf ({id}) {ok} \"{text}\"\n");
            if let Err(err) = input.write_all(line.as_bytes()).and_then(|_| input.flush()) {
                eprintln!("Lab: {err}");
            }
        }
    }
}

#[allow(dead_code)]
impl Server {
    pub fn pdf_jobs(&mut self) -> Option<PdfJobs> {
        self.jobs.take()
    }
}

fn pdf_request(line: &str) -> Option<(u32, PathBuf)> {
    let (id, path) = line
        .strip_prefix("request: convert-to-pdf (")?
        .split_once(") \"")?;
    Some((id.parse().ok()?, path.strip_suffix('"')?.into()))
}

impl Drop for Server {
    fn drop(&mut self) {
        drop(self.input.lock().unwrap().take());
        for _ in 0..100 {
            if let Ok(Some(_)) = self.child.try_wait() {
                return;
            }
            thread::sleep(Duration::from_millis(100));
        }
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The Contents folder of our own bundle, when it carries the runtime.
#[cfg(not(windows))]
fn bundle() -> Option<PathBuf> {
    let exe = std::env::current_exe().ok()?.canonicalize().ok()?;
    let root = exe.parent()?.parent()?;
    root.join("Resources/env.conf")
        .is_file()
        .then(|| root.to_path_buf())
}

#[cfg(not(windows))]
fn command() -> io::Result<(Command, std::path::PathBuf)> {
    // Without a bundle (cargo run) the installed LOS-stat supplies the runtime.
    let root = bundle().unwrap_or_else(|| "/Applications/LOS-stat.app/Contents".into());
    let bin = root.join("MacOS");
    let home = std::env::var_os("HOME").ok_or(io::Error::other("Brak HOME"))?;
    let recovery =
        Path::new(&home).join("Library/Application Support/pl.upwr.losstat.lab/recovery");
    std::fs::create_dir_all(&recovery)?;
    let mut cmd = Command::new(root.join("Resources/jamovi/python/bin/python3"));
    cmd.current_dir(&bin).env_clear().env("HOME", home);
    if let Some(temp) = std::env::var_os("TMPDIR") {
        cmd.env("TMPDIR", temp);
    }
    for line in std::fs::read_to_string(root.join("Resources/env.conf"))?.lines() {
        let Some((key, value)) = line.split_once('=') else {
            continue;
        };
        if key.ends_with("PATH") || key.ends_with("HOME") || key.ends_with("LIBS") {
            cmd.env(key, bin.join(value).canonicalize()?);
        } else if key == "JAMOVI_R_VERSION" {
            cmd.env(key, value);
        }
    }
    Ok((cmd, recovery))
}

#[cfg(windows)]
fn command() -> io::Result<(Command, std::path::PathBuf)> {
    use std::os::windows::process::CommandExt;
    use std::path::PathBuf;

    let exe = std::env::current_exe()?;
    let adjacent = exe.with_file_name("runtime");
    let root = if adjacent.is_dir() {
        adjacent
    } else {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("runtime")
    };
    let bin = root.join("bin");
    let python = root.join("Frameworks/python/python.exe");
    for file in [
        &python,
        &bin.join("jamovi-engine.exe"),
        &bin.join("env.conf"),
    ] {
        if !file.is_file() {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("Brak pliku backendu LOS-stat: {}", file.display()),
            ));
        }
    }
    let local = std::env::var_os("LOCALAPPDATA").ok_or(io::Error::other("Brak LOCALAPPDATA"))?;
    let recovery = PathBuf::from(local).join("pl.upwr.losstat.lab/recovery");
    std::fs::create_dir_all(&recovery)?;
    let mut cmd = Command::new(python);
    cmd.current_dir(&bin)
        .creation_flags(0x08000000) // CREATE_NO_WINDOW
        .arg("-Xutf8")
        .env("PYTHONNOUSERSITE", "1")
        .env("PYTHONDONTWRITEBYTECODE", "1")
        .env_remove("PYTHONHOME");
    for (key, _) in std::env::vars_os() {
        if key
            .to_string_lossy()
            .to_ascii_uppercase()
            .starts_with("JAMOVI_")
        {
            cmd.env_remove(key);
        }
    }
    for line in std::fs::read_to_string(bin.join("env.conf"))?.lines() {
        let Some((key, raw)) = line.split_once('=') else {
            continue;
        };
        let value = raw.trim().replace(r"\\", r"\");
        match key.trim() {
            "PATH" => {
                let paths = value.split(';').map(|part| bin.join(part));
                cmd.env(
                    "PATH",
                    std::env::join_paths(paths).map_err(io::Error::other)?,
                );
            }
            "R_HOME"
            | "R_LIBS"
            | "JAMOVI_HOME"
            | "JAMOVI_MODULES_PATH"
            | "JAMOVI_CLIENT_PATH"
            | "JAMOVI_I18N_PATH"
            | "JAMOVI_VERSION_PATH"
            | "PYTHONPATH" => {
                cmd.env(key.trim(), std::path::absolute(bin.join(value))?);
            }
            "JAMOVI_R_VERSION" => {
                cmd.env(key.trim(), value);
            }
            _ => {}
        }
    }
    Ok((cmd, recovery))
}

// The runtime supplies the platform-specific core, R and generated protobuf.
fn use_shared_sources(cmd: &mut Command) -> io::Result<()> {
    #[cfg(windows)]
    let adjacent = std::env::current_exe()?.with_file_name("shared");
    #[cfg(not(windows))]
    let adjacent = bundle().unwrap_or_default().join("Resources/shared");
    let shared = if adjacent.is_dir() {
        adjacent
    } else {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("shared")
    };
    for file in ["client/index.html", "server/jamovi/server/enginemanager.py"] {
        if !shared.join(file).is_file() {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("Brak {file}. Uruchom prepare_shared.py w katalogu lab."),
            ));
        }
    }
    let base = cmd
        .get_envs()
        .find_map(|(name, value)| (name == "PYTHONPATH").then_some(value).flatten())
        .ok_or_else(|| io::Error::other("Brak PYTHONPATH w env.conf"))?;
    let paths = std::iter::once(shared.join("server")).chain(std::env::split_paths(base));
    let python_path = std::env::join_paths(paths).map_err(io::Error::other)?;
    cmd.env("PYTHONPATH", python_path)
        .env("JAMOVI_CLIENT_PATH", shared.join("client"))
        .env("PYTHONDONTWRITEBYTECODE", "1");
    Ok(())
}

pub fn start() -> io::Result<(Server, String)> {
    let (mut cmd, recovery) = command()?;
    use_shared_sources(&mut cmd)?;
    cmd.args(["-u", "-c", include_str!("server.py")]);
    let settings = recovery.with_file_name("settings.json");
    cmd.env("JAMOVI_LANG", "pl")
        .env("JAMOVI_BACKEND", "file")
        .env("JAMOVI_LAB_SETTINGS", settings)
        .env("JAMOVI_RECOVERY_PATH", recovery)
        .args(["0", "--stdin-slave"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut child = cmd.spawn()?;
    let input: Input = Arc::new(Mutex::new(child.stdin.take()));
    let out = child.stdout.take().unwrap();
    let err = child.stderr.take().unwrap();
    let (tx, rx) = mpsc::channel();
    let (jobs, requests) = mpsc::channel();
    let server = Server {
        child,
        input: input.clone(),
        jobs: Some(PdfJobs { requests, input }),
    };
    thread::spawn(move || {
        for line in BufReader::new(err).lines().map_while(Result::ok) {
            if !line.contains("access_key") {
                eprintln!("{line}");
            }
        }
    });
    thread::spawn(move || {
        for line in BufReader::new(out).lines().map_while(Result::ok) {
            if let Some(job) = pdf_request(&line) {
                let _ = jobs.send(job);
            }
            if let Some((ports, key)) = line
                .strip_prefix("ports: ")
                .and_then(|s| s.split_once(", access_key: "))
            {
                if let Ok(port) = ports.split(',').next().unwrap().parse::<u16>() {
                    if key.len() == 32 && key.bytes().all(|b| b.is_ascii_hexdigit()) {
                        eprintln!("[Lab] Serwer lokalny 127.0.0.1:{port}");
                        let _ = tx.send(format!("http://127.0.0.1:{port}/?access_key={key}"));
                    }
                }
            }
        }
    });
    let url = rx
        .recv_timeout(Duration::from_secs(30))
        .map_err(|e| io::Error::other(format!("Start serwera: {e}")))?;
    Ok((server, url))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pdf_requests() {
        assert_eq!(
            pdf_request("request: convert-to-pdf (12) \"C:\\Temp dir\\ą.html\""),
            Some((12, PathBuf::from("C:\\Temp dir\\ą.html")))
        );
        assert!(pdf_request("request: software-update (1) \"checking\"").is_none());
    }
}
