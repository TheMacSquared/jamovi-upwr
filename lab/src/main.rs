#![cfg_attr(windows, windows_subsystem = "windows")]

mod native;
mod pdf;
mod tabs;

use tauri::Url;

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

/// The program has no console, so the user would not see an error elsewhere.
fn message(text: &str) {
    eprintln!("Lab: {text}");
    rfd::MessageDialog::new()
        .set_level(rfd::MessageLevel::Error)
        .set_title("LOS-stat Lab")
        .set_description(text)
        .show();
}

fn fail(text: &str) -> ! {
    message(&format!("Nie udało się uruchomić LOS-stat Lab.\n\n{text}"));
    std::process::exit(1)
}

#[cfg(windows)]
fn documents(home: &Url, args: &[String], dir: &std::path::Path) -> std::io::Result<Vec<Url>> {
    args.iter()
        .filter(|arg| !arg.starts_with("--"))
        .map(|arg| with_file(home.clone(), &dir.join(arg)))
        .collect()
}
#[cfg(not(windows))]
fn documents(_: &Url, _: &[String], _: &std::path::Path) -> std::io::Result<Vec<Url>> {
    Ok(Vec::new())
}

fn start() -> Result<tabs::Start, Box<dyn std::error::Error>> {
    let args: Vec<_> = std::env::args_os()
        .skip(1)
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    if args.iter().any(|arg| arg == "--docker") {
        let home: Url = "http://localhost:41337/".parse()?;
        return Ok(tabs::Start {
            documents: vec![home.clone()],
            home,
            server: None,
        });
    }
    let (server, address) = native::start()?;
    let home: Url = address.parse()?;
    let mut documents = documents(&home, &args, &std::env::current_dir()?)?;
    if documents.is_empty() {
        documents.push(home.clone());
    }
    Ok(tabs::Start {
        home,
        documents,
        server: Some(server),
    })
}

fn main() {
    #[cfg(windows)]
    if tauri::webview_version().is_err() {
        fail(
            "Brakuje składnika Microsoft Edge WebView2 Runtime. Zainstaluj go ze strony Microsoft.",
        );
    }
    tabs::run(start, documents);
}
