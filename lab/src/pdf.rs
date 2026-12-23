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

#[cfg(not(any(windows, target_os = "macos")))]
fn print(_: &AppHandle, _: u32, _: &Path, _: &Path) -> Result<(), String> {
    Err("Eksport wyników do PDF nie działa w tym systemie.".into())
}

#[cfg(any(windows, target_os = "macos"))]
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

#[cfg(target_os = "macos")]
mod mac {
    use objc2::{
        define_class, msg_send, rc::Retained, runtime::AnyObject, sel, AnyThread, DefinedClass,
    };
    use objc2_app_kit::{
        NSPrintInfo, NSPrintJobSavingURL, NSPrintOperation, NSPrintSaveJob,
        NSPrintingPaginationMode,
    };
    use objc2_foundation::{NSObject, NSSize, NSString, NSURL};
    use objc2_web_kit::WKWebView;
    use std::{ffi::c_void, path::Path, sync::Mutex};

    type Done = Box<dyn FnOnce(Result<(), String>) + Send>;

    define_class!(
        #[unsafe(super(NSObject))]
        #[ivars = Mutex<Option<Done>>]
        struct Finished;

        impl Finished {
            #[unsafe(method(printOperationDidRun:success:contextInfo:))]
            fn did_run(&self, _: &NSPrintOperation, success: bool, _: *mut c_void) {
                if let Some(done) = self.ivars().lock().unwrap().take() {
                    done(if success {
                        Ok(())
                    } else {
                        Err("Nie udało się zapisać pliku PDF".into())
                    });
                    // SAFETY: balances into_raw in start(); AppKit is done with us.
                    unsafe {
                        let _: *mut AnyObject = msg_send![self, autorelease];
                    }
                }
            }
        }
    );

    pub fn start(
        view: &tauri::webview::PlatformWebview,
        pdf: &Path,
        done: impl FnOnce(Result<(), String>) + Send + 'static,
    ) -> Result<(), String> {
        // SAFETY: with_webview passes the live WKWebView of this window.
        let view: &WKWebView = unsafe { &*view.inner().cast() };
        let window = view.window().ok_or("Brak okna do wydruku")?;
        // Own settings: the shared ones belong to the print dialog of the user.
        let info = NSPrintInfo::init(NSPrintInfo::alloc());
        info.setPaperSize(NSSize::new(595.28, 841.89)); // A4, in points
        info.setTopMargin(28.8);
        info.setBottomMargin(28.8);
        info.setLeftMargin(28.8);
        info.setRightMargin(28.8);
        info.setVerticallyCentered(false);
        info.setHorizontalPagination(NSPrintingPaginationMode::Fit);
        info.setVerticalPagination(NSPrintingPaginationMode::Automatic);
        let url = NSURL::fileURLWithPath(&NSString::from_str(
            pdf.to_str().ok_or("Nieprawidłowa ścieżka")?,
        ));
        // SAFETY: the key takes an NSURL, the selector is defined above, and the
        // delegate lives until AppKit calls it.
        unsafe {
            info.setJobDisposition(NSPrintSaveJob);
            let _: () = msg_send![&*info.dictionary(), setObject: &*url,
                forKey: NSPrintJobSavingURL];
            let operation = view.printOperationWithPrintInfo(&info);
            operation.setShowsPrintPanel(false);
            operation.setShowsProgressPanel(false);
            // On the main thread WebKit cannot count the pages: the answer of the
            // web process would have to arrive on the same, blocked thread.
            operation.setCanSpawnSeparateThread(true);
            // WebKit leaves this view empty, and AppKit then prints no pages.
            if let Some(page) = operation.view() {
                page.setFrame(view.bounds());
            }
            let delegate = Finished::alloc().set_ivars(Mutex::new(Some(Box::new(done) as Done)));
            let delegate: Retained<Finished> = msg_send![super(delegate), init];
            let delegate = Retained::into_raw(delegate);
            // WebKit prints asynchronously, so runOperation would never finish.
            operation.runOperationModalForWindow_delegate_didRunSelector_contextInfo(
                &window,
                Some(&*delegate.cast::<AnyObject>()),
                Some(sel!(printOperationDidRun:success:contextInfo:)),
                std::ptr::null_mut(),
            );
        }
        Ok(())
    }
}
#[cfg(target_os = "macos")]
use mac::start;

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
