//! The server asks its host to print the HTML of the results as a PDF.
use crate::native::PdfJobs;
use std::path::{Path, PathBuf};
use tauri::AppHandle;

/// Answers requests until the server stops.
pub fn serve(app: &AppHandle, jobs: PdfJobs) {
    let mut previous: Option<PathBuf> = None;
    for (id, html) in jobs.requests.iter() {
        // The server has read the previous file before asking again.
        if let Some(file) = previous.take() {
            let _ = std::fs::remove_file(file);
        }
        let pdf = html.with_extension("pdf");
        let result = print(app, id, &html, &pdf);
        if let Err(err) = &result {
            eprintln!("Lab: PDF: {err}");
        }
        jobs.reply(id, result.as_ref().map(|_| pdf.as_path()));
        previous = Some(pdf);
    }
    if let Some(file) = previous {
        let _ = std::fs::remove_file(file);
    }
}

#[cfg(not(windows))]
fn print(_: &AppHandle, _: u32, _: &Path, _: &Path) -> Result<(), String> {
    Err("Eksport wyników do PDF działa na razie tylko w Lab na Windows.".into())
}

#[cfg(windows)]
fn print(app: &AppHandle, id: u32, html: &Path, pdf: &Path) -> Result<(), String> {
    use std::{sync::mpsc::channel, time::Duration};
    use tauri::{webview::PageLoadEvent, Url, WebviewUrl, WebviewWindowBuilder};

    let url = Url::from_file_path(html).map_err(|_| "Nieprawidłowa ścieżka".to_string())?;
    let (loaded, ready) = channel();
    let window = WebviewWindowBuilder::new(app, format!("pdf{id}"), WebviewUrl::External(url))
        .inner_size(1280., 800.)
        .visible(false)
        .focused(false)
        .skip_taskbar(true)
        .on_page_load(move |_, page| {
            if page.event() == PageLoadEvent::Finished {
                let _ = loaded.send(());
            }
        })
        .build()
        .map_err(|e| e.to_string())?;
    let result = (|| {
        ready
            .recv_timeout(Duration::from_secs(60))
            .map_err(|_| "Nie udało się wczytać wyników".to_string())?;
        let (done, finished) = channel();
        let target = pdf.to_path_buf();
        window
            .with_webview(move |view| {
                let failed = done.clone();
                if let Err(err) = start(&view, &target, move |r| {
                    let _ = done.send(r);
                }) {
                    let _ = failed.send(Err(err.to_string()));
                }
            })
            .map_err(|e| e.to_string())?;
        finished
            .recv_timeout(Duration::from_secs(120))
            .map_err(|_| "Przekroczono czas tworzenia pliku".to_string())?
    })();
    let _ = window.destroy();
    result
}

#[cfg(windows)]
fn start(
    view: &tauri::webview::PlatformWebview,
    pdf: &Path,
    done: impl FnOnce(Result<(), String>) + 'static,
) -> windows_core::Result<()> {
    use webview2_com::{
        Microsoft::Web::WebView2::Win32::{ICoreWebView2Environment6, ICoreWebView2_7},
        PrintToPdfCompletedHandler,
    };
    use windows_core::{Interface, HSTRING};

    let handler = PrintToPdfCompletedHandler::create(Box::new(move |status, written| {
        done(match status {
            Ok(()) if written => Ok(()),
            Ok(()) => Err("Nie udało się zapisać pliku PDF".into()),
            Err(err) => Err(err.to_string()),
        });
        Ok(())
    }));
    // SAFETY: with_webview runs on the thread that owns these COM objects.
    unsafe {
        let core: ICoreWebView2_7 = view.controller().CoreWebView2()?.cast()?;
        let environment: ICoreWebView2Environment6 = view.environment().cast()?;
        let settings = environment.CreatePrintSettings()?;
        // A4, in inches. The default is US Letter.
        settings.SetPageWidth(8.27)?;
        settings.SetPageHeight(11.69)?;
        core.PrintToPdf(&HSTRING::from(pdf), &settings, &handler)
    }
}
