mod native;

#[cfg(target_os = "macos")]
const ENGINE_CSS: &str = include_str!("styles/webkit.css");
#[cfg(target_os = "windows")]
const ENGINE_CSS: &str = include_str!("styles/webview2.css");
#[cfg(not(any(target_os = "macos", target_os = "windows")))]
const ENGINE_CSS: &str = "";

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut server = None;
    let url: tauri::Url = if std::env::args().any(|arg| arg == "--docker") {
        "http://localhost:41337/".parse()?
    } else {
        let (child, address) = native::start()?;
        server = Some(child);
        address.parse()?
    };
    let script = include_str!("startup.js")
        .replace("__LAB_ORIGIN__", &url.origin().ascii_serialization())
        .replace("__ENGINE_CSS__", &format!("{ENGINE_CSS:?}"));
    tauri::Builder::default()
        .setup(move |app| {
            let mut config = app.config().app.windows[0].clone();
            config.url = tauri::WebviewUrl::External(url);
            tauri::WebviewWindowBuilder::from_config(app, &config)?
                .initialization_script(script)
                .on_document_title_changed(|_, title| {
                    if title.starts_with("[Lab]") {
                        eprintln!("{}", title.escape_default());
                    }
                })
                .build()?;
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
