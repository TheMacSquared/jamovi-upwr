#[path = "../src/native.rs"]
mod native;

use std::{sync::mpsc, thread, time::Duration};
use tauri::{webview::WebviewBuilder, window::WindowBuilder, LogicalPosition, WebviewUrl};
#[cfg(target_os = "windows")]
const STYLE: &str = include_str!("../src/styles/webview2.css");
#[cfg(not(target_os = "windows"))]
const STYLE: &str = include_str!("../src/styles/webkit.css");

fn main() -> Result<(), Box<dyn std::error::Error>> {
    // Runs against our own server; --docker uses the one on localhost:41337.
    let mut server = None;
    let url: tauri::Url = if std::env::args().any(|arg| arg == "--docker") {
        "http://localhost:41337/".parse()?
    } else {
        let (child, address) = native::start()?;
        server = Some(child);
        address.parse()?
    };
    let startup = include_str!("../src/startup.js")
        .replace("__LAB_ORIGIN__", &url.origin().ascii_serialization())
        .replace("__ENGINE_CSS__", &format!("{STYLE:?}"));
    let builder = tauri::Builder::default();
    let configured = builder.setup(move |app| setup_test(app, url, startup));
    let app = configured.build(tauri::generate_context!())?;
    app.run(move |_, event| {
        if matches!(event, tauri::RunEvent::Exit) {
            drop(server.take());
        }
    });
    Ok(())
}
fn setup_test(
    app: &mut tauri::App,
    url: tauri::Url,
    startup: String,
) -> Result<(), Box<dyn std::error::Error>> {
    let win = |id, x, w| {
        WindowBuilder::new(app, id)
            .title(format!("Lab {id}"))
            .position(x, 60.)
            .inner_size(w, 620.)
            .build()
    };
    let a = win("A", 20., 800.)?;
    let b = win("B", 470., 720.)?;
    let (tx, rx) = mpsc::channel();
    let make = |id| {
        let sender = tx.clone();
        a.add_child(WebviewBuilder::new(id,WebviewUrl::External(url.clone())).initialization_script(&startup)
 .initialization_script("window.labSockets=[];window.WebSocket=class extends WebSocket{constructor(...args){super(...args);labSockets.push(this)}}")
 .on_document_title_changed(move |_,t|{if t.starts_with("TEST-")||t.starts_with("[Lab]"){let _=sender.send(t);}}),LogicalPosition::new(0.,0.),a.inner_size()?)
    };
    let first = make("first")?;
    let second = make("second")?;
    let handle = app.handle().clone();
    thread::spawn(move || {
        let run = || -> Result<(), Box<dyn std::error::Error>> {
            thread::sleep(Duration::from_secs(4));
            for n in 0..=40 {
                if n > 0 {
                    let dest = if n % 2 == 1 { &b } else { &a };
                    second.reparent(dest)?;
                    second.set_size(dest.inner_size()?)?;
                    second.set_position(LogicalPosition::new(0., 0.))?;
                    second.set_focus()?;
                }
                thread::sleep(Duration::from_millis(180));
                for (view, value) in [(&first, 137), (&second, 284)] {
                    let tag = format!("TEST-{n}-{value}");
                    view.eval(format!(
                        "({})({value},{n},'{tag}')",
                        include_str!("transfer.js")
                    ))?;
                    let reply = rx.recv_timeout(Duration::from_secs(10))?;
                    eprintln!("{reply}");
                    if reply != format!("{tag} OK") {
                        return Err("unexpected result".into());
                    }
                }
            }
            Ok(())
        };
        match run() {
            Ok(()) => {
                eprintln!("PASS 40");
                handle.exit(0)
            }
            Err(e) => {
                eprintln!("FAIL {e}");
                handle.exit(1)
            }
        }
    });
    Ok(())
}
