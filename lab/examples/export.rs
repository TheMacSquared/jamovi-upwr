//! Opens a document in a Lab server and exports its results to PDF.
//! cargo run --release --example export -- dokument.omv wynik.pdf
#[path = "../src/native.rs"]
mod native;
#[path = "../src/pdf.rs"]
mod pdf;

use std::{sync::mpsc, thread, time::Duration};
use tauri::{webview::WebviewWindowBuilder, WebviewUrl};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = std::env::args().skip(1);
    let source = args.next().ok_or("Podaj dokument .omv")?;
    let target = args.next().ok_or("Podaj plik wynikowy .pdf")?;
    let (mut server, address) = native::start()?;
    let jobs = server.pdf_jobs().unwrap();
    let mut server = Some(server);
    let script = include_str!("export.js")
        .replace("__SOURCE__", &source.replace('\\', "/"))
        .replace("__TARGET__", &target.replace('\\', "/"));
    // Without it the client does not start in WebKit.
    let url: tauri::Url = address.parse()?;
    let startup = include_str!("../src/startup.js")
        .replace("__LAB_ORIGIN__", &url.origin().ascii_serialization())
        .replace("__ENGINE_CSS__", "''");
    tauri::Builder::default()
        .setup(move |app| {
            let (tx, rx) = mpsc::channel();
            WebviewWindowBuilder::new(app, "sheet", WebviewUrl::External(url))
                .title("Lab export")
                .initialization_script(startup)
                .initialization_script(script)
                .on_document_title_changed(move |_, title| {
                    if title.starts_with("STEP ") || title.starts_with("[Lab]") {
                        eprintln!("{title}");
                    }
                    if title.starts_with("TEST ") {
                        let _ = tx.send(title);
                    }
                })
                .build()?;
            let handle = app.handle().clone();
            thread::spawn(move || pdf::serve(&handle, jobs));
            let handle = app.handle().clone();
            thread::spawn(move || {
                let reply = rx.recv_timeout(Duration::from_secs(200));
                eprintln!("{reply:?}");
                handle.exit(i32::from(!matches!(reply, Ok(r) if r == "TEST OK")));
            });
            Ok(())
        })
        .build(tauri::generate_context!())?
        .run(move |_, event| {
            if matches!(event, tauri::RunEvent::Exit) {
                drop(server.take());
            }
        });
    Ok(())
}
