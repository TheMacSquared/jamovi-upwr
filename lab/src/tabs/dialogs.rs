//! Dialogs requested by a document through `tabs/dialogs.js`.
use rfd::{AsyncFileDialog, FileHandle};
use std::{
    path::{Path, PathBuf},
    thread,
};
use tauri::{async_runtime::block_on, Url, Webview, Window};

pub const PATH: &str = "/lab-dialog";

#[derive(Debug, Default, PartialEq)]
struct Request {
    id: u32,
    kind: String,
    title: String,
    path: String,
    filters: Vec<(String, Vec<String>)>,
}

fn parse(url: &Url) -> Option<Request> {
    let mut request = Request::default();
    for (name, value) in url.query_pairs() {
        match name.as_ref() {
            "id" => request.id = value.parse().ok()?,
            "type" => request.kind = value.into_owned(),
            "title" => request.title = value.into_owned(),
            "path" => request.path = value.into_owned(),
            "filters" => request.filters = serde_json::from_str(&value).ok()?,
            _ => {}
        }
    }
    matches!(request.kind.as_str(), "open" | "openMany" | "save").then_some(request)
}

/// The folder to start in and the suggested file name.
fn start(path: &str, save: bool) -> (Option<PathBuf>, Option<String>) {
    // The client writes "C:/folder", and the Windows dialog ignores a folder
    // given with such separators. Collecting the components restores them.
    let path: PathBuf = Path::new(path).components().collect();
    if path.is_dir() {
        return (Some(path), None);
    }
    let name = path.file_name().filter(|_| save);
    (
        path.parent().filter(|p| p.is_dir()).map(Into::into),
        name.map(|n| n.to_string_lossy().into_owned()),
    )
}

fn answer(id: u32, paths: &[String]) -> String {
    let list: Vec<_> = paths
        .iter()
        .map(|p| {
            let units: Vec<_> = p.encode_utf16().collect();
            format!("String.fromCharCode(...{units:?})")
        })
        .collect();
    format!("window.labDialogClosed?.({id},[{}])", list.join(","))
}

pub fn show(win: &Window, view: Webview, url: &Url) -> tauri::Result<()> {
    let Some(request) = parse(url) else {
        eprintln!("Lab: nieprawidłowe żądanie okna plików");
        return Ok(());
    };
    let (folder, name) = start(&request.path, request.kind == "save");
    let mut dialog = AsyncFileDialog::new().set_parent(win);
    if !request.title.is_empty() {
        dialog = dialog.set_title(&request.title);
    }
    if let Some(folder) = folder {
        dialog = dialog.set_directory(folder);
    }
    if let Some(name) = name {
        dialog = dialog.set_file_name(name);
    }
    for (label, extensions) in &request.filters {
        let extensions: Vec<_> = extensions.iter().map(String::as_str).collect();
        dialog = dialog.add_filter(label, &extensions);
    }
    let id = request.id;
    let reply = move |files: Vec<FileHandle>| {
        let paths: Vec<_> = files
            .iter()
            .map(|f| f.path().to_string_lossy().into_owned())
            .collect();
        if let Err(err) = view.eval(answer(id, &paths)) {
            eprintln!("Lab: {err}");
        }
    };
    // macOS wants dialogs created on the main thread; nothing may wait there.
    win.run_on_main_thread(move || match request.kind.as_str() {
        "open" => {
            let file = dialog.pick_file();
            thread::spawn(move || reply(block_on(file).into_iter().collect()));
        }
        "openMany" => {
            let files = dialog.pick_files();
            thread::spawn(move || reply(block_on(files).unwrap_or_default()));
        }
        _ => {
            let file = dialog.save_file();
            thread::spawn(move || reply(block_on(file).into_iter().collect()));
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn request() {
        let url = Url::parse_with_params(
            "http://127.0.0.1:1/lab-dialog",
            [
                ("id", "7"),
                ("type", "open"),
                ("path", "C:/Moje pliki/ą"),
                ("filters", r#"[["Moduły",["jmo"]]]"#),
            ],
        )
        .unwrap();
        let request = parse(&url).unwrap();
        assert_eq!((request.id, request.path.as_str()), (7, "C:/Moje pliki/ą"));
        assert_eq!(request.filters, [("Moduły".into(), vec!["jmo".into()])]);
        assert!(parse(&"http://127.0.0.1:1/lab-dialog?type=run".parse().unwrap()).is_none());
    }

    #[test]
    fn starting_place() {
        let dir = std::env::temp_dir();
        let file = dir.join("wyniki.pdf");
        let file = file.to_str().unwrap();
        assert_eq!(
            start(dir.to_str().unwrap(), true),
            (Some(dir.clone()), None)
        );
        assert_eq!(start(file, true).1.as_deref(), Some("wyniki.pdf"));
        assert_eq!(start(file, false).1, None);
        assert_eq!(start("{{Documents}}", false).0, None);
        let slashes = file.replace('\\', "/");
        let (folder, _) = start(&slashes, true);
        assert_eq!(
            folder.unwrap().to_str(),
            Path::new(file).parent().unwrap().to_str()
        );
    }

    #[test]
    fn reply_is_not_code() {
        assert_eq!(answer(3, &[]), "window.labDialogClosed?.(3,[])");
        assert!(!answer(3, &["');alert(1)//".into()]).contains("alert"));
    }
}
