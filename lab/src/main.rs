#![cfg_attr(windows, windows_subsystem = "windows")]

mod native;

#[cfg(target_os = "macos")]
const ENGINE_CSS: &str = include_str!("styles/webkit.css");
#[cfg(target_os = "windows")]
const ENGINE_CSS: &str = include_str!("styles/webview2.css");
#[cfg(not(any(target_os = "macos", target_os = "windows")))]
const ENGINE_CSS: &str = "";

use tauri::{AppHandle, Url, WebviewWindowBuilder};

#[cfg(windows)]
fn with_file(mut url: Url, file: &std::path::Path) -> Result<Url, std::io::Error> {
    let path = std::path::absolute(file)?;
    if !path.is_file() {
        return Err(std::io::Error::other(format!(
            "Brak pliku: {}",
            path.display()
        )));
    }
    let path = path
        .to_str()
        .ok_or_else(|| std::io::Error::other("Nieprawidłowa ścieżka"))?;
    // main.ts decodes URLSearchParams values a second time with decodeURIComponent.
    let mut args = url.clone();
    args.set_query(None);
    args.query_pairs_mut()
        .append_pair("path", &path.replace('\\', "/").replace('%', "%25"));
    url.set_fragment(Some(&format!("open?{}", args.query().unwrap())));
    Ok(url)
}

#[cfg(windows)]
fn document_id(path: &str) -> bool {
    path.len() == 36
        && path.bytes().enumerate().all(|(i, b)| match i {
            8 | 13 | 18 | 23 => b == b'-',
            _ => b.is_ascii_hexdigit(),
        })
}

fn document_window(app: &AppHandle, url: Url, label: String) -> tauri::Result<()> {
    let mut config = app.config().app.windows[0].clone();
    config.label = label;
    let script = include_str!("startup.js")
        .replace("__LAB_ORIGIN__", &url.origin().ascii_serialization())
        .replace("__ENGINE_CSS__", &format!("{ENGINE_CSS:?}"));
    config.url = tauri::WebviewUrl::External(url.clone());
    let builder = WebviewWindowBuilder::from_config(app, &config)?
        .initialization_script(script)
        .on_document_title_changed(|window, title| {
            if title.starts_with("[Lab]") {
                eprintln!("{}", title.escape_default());
            } else if let Some(name) = title.strip_prefix("LOS-stat - ") {
                #[cfg(windows)]
                let _ = window.set_title(&format!("LOS-stat Lab - {name}"));
                #[cfg(not(windows))]
                let _ = (window, name);
            }
        });
    #[cfg(windows)]
    let builder = {
        let handle = app.clone();
        let origin = url.origin();
        builder
            .initialization_script(
                include_str!("documents.js")
                    .replace("__LAB_ORIGIN__", &origin.ascii_serialization()),
            )
            .on_navigation(move |next| {
                let Some(id) = next.path().strip_prefix("/__lab_document__/") else {
                    return true;
                };
                if next.origin() == origin && document_id(id) {
                    let app = handle.clone();
                    let mut target = next.clone();
                    target.set_path(&format!("/{id}/"));
                    target.set_query(None);
                    target.set_fragment(None);
                    let label = format!("document-{id}");
                    // WebView2 must not create another webview synchronously in its callback.
                    tauri::async_runtime::spawn_blocking(move || {
                        if let Err(e) = document_window(&app, target, label) {
                            eprintln!("[Lab] Nie udało się otworzyć okna: {e}");
                        }
                    });
                }
                false
            })
    };
    builder.build()?;
    Ok(())
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut server = None;
    let docker = std::env::args_os().skip(1).any(|arg| arg == "--docker");
    let url: Url = if docker {
        "http://localhost:41337/".parse()?
    } else {
        let (child, address) = native::start()?;
        server = Some(child);
        address.parse()?
    };
    let mut documents = Vec::new();
    #[cfg(windows)]
    if !docker {
        for arg in std::env::args_os().skip(1) {
            documents.push(with_file(url.clone(), std::path::Path::new(&arg))?);
        }
    }
    if documents.is_empty() {
        documents.push(url);
    }
    tauri::Builder::default()
        .setup(move |app| {
            for (i, url) in documents.into_iter().enumerate() {
                let label = if i == 0 {
                    "main".to_string()
                } else {
                    format!("start-{i}")
                };
                document_window(app.handle(), url, label)?;
            }
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("Nie udało się uruchomić LOS-stat Lab")
        .run(move |_, event| {
            if matches!(event, tauri::RunEvent::Exit) {
                drop(server.take());
            }
        });
    Ok(())
}
