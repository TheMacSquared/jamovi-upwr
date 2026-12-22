use std::{
    io::{self, BufRead, BufReader},
    path::Path,
    process::{Child, Command, Stdio},
    sync::mpsc,
    thread,
    time::Duration,
};

pub struct Server(Child);

impl Drop for Server {
    fn drop(&mut self) {
        drop(self.0.stdin.take());
        for _ in 0..100 {
            if let Ok(Some(_)) = self.0.try_wait() {
                return;
            }
            thread::sleep(Duration::from_millis(100));
        }
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

pub fn start() -> io::Result<(Server, String)> {
    let root = Path::new("/Applications/LOS-stat.app/Contents");
    let bin = root.join("MacOS");
    let home = std::env::var_os("HOME").ok_or(io::Error::other("Brak HOME"))?;
    let recovery =
        Path::new(&home).join("Library/Application Support/pl.upwr.losstat.lab/recovery");
    std::fs::create_dir_all(&recovery)?;
    let mut cmd = Command::new(root.join("Resources/jamovi/python/bin/python3"));
    cmd.current_dir(&bin).env_clear().env("HOME", home);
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
    cmd.env("JAMOVI_LANG", "pl")
        .env("JAMOVI_BACKEND", "none")
        .env("JAMOVI_RECOVERY_PATH", recovery)
        .args(["-u", "-m", "jamovi.server", "0", "--stdin-slave"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut server = Server(cmd.spawn()?);
    let out = server.0.stdout.take().unwrap();
    let err = server.0.stderr.take().unwrap();
    let (tx, rx) = mpsc::channel();
    thread::spawn(move || {
        for line in BufReader::new(err).lines().map_while(Result::ok) {
            if !line.contains("access_key") {
                eprintln!("{line}");
            }
        }
    });
    thread::spawn(move || {
        for line in BufReader::new(out).lines().map_while(Result::ok) {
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
