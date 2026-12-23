#![cfg_attr(windows, windows_subsystem = "windows")]

mod native;
mod pdf;
mod tabs;

use tauri::Url;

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
    #[cfg(windows)]
    let path = &path.replace('\\', "/");
    // main.ts decodes URLSearchParams values a second time with decodeURIComponent.
    let mut args = url.clone();
    args.set_query(None);
    args.query_pairs_mut()
        .append_pair("path", &path.replace('%', "%25"));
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

fn documents(home: &Url, args: &[String], dir: &std::path::Path) -> std::io::Result<Vec<Url>> {
    args.iter()
        .filter(|arg| !arg.starts_with("--"))
        .map(|arg| with_file(home.clone(), &dir.join(arg)))
        .collect()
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

#[cfg(test)]
mod tests {
    #[test]
    fn document_address() {
        let dir = std::env::temp_dir().join(format!("lab ą+%20#{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("wyniki.csv"), "a\n1\n").unwrap();
        let home = "http://127.0.0.1:1/?access_key=0".parse().unwrap();
        let args = ["--flaga".to_string(), "wyniki.csv".to_string()];
        let urls = super::documents(&home, &args, &dir);
        std::fs::remove_dir_all(&dir).unwrap();
        let urls = urls.unwrap();
        assert_eq!(urls.len(), 1);
        // The client decodes the path twice.
        let fragment = urls[0].fragment().unwrap().to_owned();
        let query = fragment.strip_prefix("open?").unwrap();
        let mut url: tauri::Url = "http://x/".parse().unwrap();
        url.set_query(Some(query));
        let once = url.query_pairs().next().unwrap().1.into_owned();
        let path = once.replace("%25", "%");
        assert!(path.ends_with(&format!("lab ą+%20#{}/wyniki.csv", std::process::id())));
        assert!(super::documents(&home, &["brak.csv".into()], &dir).is_err());
    }
}
