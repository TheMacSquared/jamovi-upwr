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

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut server = None;
    let docker = std::env::args_os().skip(1).any(|arg| arg == "--docker");
    let home: Url = if docker {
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
            documents.push(with_file(home.clone(), std::path::Path::new(&arg))?);
        }
    }
    if documents.is_empty() {
        documents.push(home.clone());
    }
    tabs::run(home, documents, server);
    Ok(())
}
