//! Documents as tabs: every tab is a live webview, moved between windows.
mod close;
mod dialogs;
use close::{Plan, Scope};
use std::{
    path::{Path, PathBuf},
    sync::{
        mpsc::{channel, Sender},
        Arc, Mutex,
    },
    thread,
};
use tauri::{
    webview::{NewWindowResponse, WebviewBuilder},
    window::WindowBuilder,
    AppHandle, LogicalPosition as Point, LogicalSize, Url, Webview, WebviewUrl, Window,
    WindowEvent,
};
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
const HEIGHT: f64 = if cfg!(target_os = "macos") { 28. } else { 32. };
const MIN_WIDTH: f64 = 560.;
const MIN_HEIGHT: f64 = 380.;
#[cfg(target_os = "windows")]
const STYLE: &str = include_str!("styles/webview2.css");
#[cfg(not(target_os = "windows"))]
const STYLE: &str = include_str!("styles/webkit.css");
enum Event {
    Close(Scope),
    Tick(usize),
    Bar(usize, String),
    Resize(usize),
    Title(usize, String),
    Open(usize, Url),
    Dialog(usize, Url),
    /// Lab was started again, with these arguments in this directory.
    Launch(Vec<String>, PathBuf),
}
/// Turns the arguments of the program into addresses of documents.
pub type Documents = fn(&Url, &[String], &Path) -> std::io::Result<Vec<Url>>;
pub struct Start {
    pub home: Url,
    pub documents: Vec<Url>,
    /// The server, when it is ours. It stops after the last window has closed.
    pub server: Option<crate::native::Server>,
}
struct Tab {
    id: usize,
    view: Webview,
    title: String,
    tone: String,
    dirty: bool,
}
struct Group {
    id: usize,
    win: Window,
    bar: Webview,
    tabs: Vec<Tab>,
    active: usize,
}
struct Lab {
    /// The server runs here, so it can use the paths of our file dialogs.
    local: bool,
    documents: Documents,
    app: AppHandle,
    home: Url,
    tx: Sender<Event>,
    groups: Vec<Group>,
    serial: usize,
    plan: Option<Plan>,
}

fn metadata(title: &str) -> Option<(&str, bool, &str)> {
    let mut pieces = title.strip_prefix("lab/")?.splitn(3, '/');
    let tone = pieces.next()?;
    if !matches!(tone, "classic" | "paper" | "dim" | "steinhaus" | "academia") {
        return None;
    }
    Some((tone, pieces.next()? == "1", pieces.next()?))
}
fn reorder(from: usize, slot: usize) -> usize {
    slot - usize::from(slot > from)
}

#[cfg(target_os = "windows")]
fn can_layout(size: LogicalSize<f64>, minimized: bool) -> bool {
    // Windows can report an iconic size during minimize/restore, even between
    // state changes. Passing it to the sheet permanently moves its splitter.
    !minimized && size.width.round() >= MIN_WIDTH && size.height.round() >= MIN_HEIGHT
}

impl Group {
    fn size(&self) -> Result<LogicalSize<f64>> {
        Ok(self.win.inner_size()?.to_logical(self.win.scale_factor()?))
    }
    fn origin(&self) -> Result<Point<f64>> {
        Ok(self
            .win
            .outer_position()?
            .to_logical(self.win.scale_factor()?))
    }
    // The event worker asks the destination bar, including its current scroll offset.
    fn insertion(&self, x: f64) -> Result<usize> {
        let (tx, rx) = channel();
        self.bar
            .eval_with_callback(format!("insertion({x})"), move |value| {
                let _ = tx.send(value);
            })?;
        let raw = rx.recv_timeout(std::time::Duration::from_secs(2))?;
        Ok(raw.parse::<usize>()?.min(self.tabs.len()))
    }
    fn layout(&self) -> Result<()> {
        let size = self.size()?;
        #[cfg(target_os = "windows")]
        if !can_layout(size, self.win.is_minimized()?) {
            return Ok(());
        }
        self.bar.set_size(LogicalSize::new(size.width, HEIGHT))?;
        self.bar.set_position(Point::new(0., 0.))?;
        if let Some(t) = self.tabs.iter().find(|t| t.id == self.active) {
            t.view
                .set_size(LogicalSize::new(size.width, (size.height - HEIGHT).max(1.)))?;
            t.view.set_position(Point::new(0., HEIGHT))?;
        }
        Ok(())
    }
    fn report_layout(&self) -> Result<()> {
        let id = self.id;
        self.bar
            .eval_with_callback("window.layoutReport?.() ?? ''", move |data| {
                if data.starts_with("\"layout ")
                    && data
                        .chars()
                        .all(|c| c.is_ascii_alphanumeric() || matches!(c, ' ' | '=' | '"'))
                {
                    eprintln!("Lab UI {id} {data}");
                }
            })?;
        Ok(())
    }
    fn draw(&self) -> Result<()> {
        let items = self
            .tabs
            .iter()
            .map(|t| {
                let units: Vec<_> = t.title.encode_utf16().take(180).collect();
                format!("[{},String.fromCharCode(...{:?}),{}]", t.id, units, t.dirty)
            })
            .collect::<Vec<_>>()
            .join(",");
        if let Some(t) = self.tabs.iter().find(|t| t.id == self.active) {
            // The taskbar and window switcher show the active document.
            self.win.set_title(&format!("LOS-stat Lab - {}", t.title))?;
        }
        let tone = self
            .tabs
            .iter()
            .find(|t| t.id == self.active)
            .map(|t| t.tone.as_str())
            .unwrap_or("paper");
        self.bar.eval(format!(
            "window.render?.({},[{}],{:?},{:?})",
            self.active,
            items,
            tone,
            std::env::consts::OS
        ))?;
        self.report_layout()
    }
    fn select(&mut self, id: usize) -> Result<()> {
        let Some(tab) = self.tabs.iter().find(|t| t.id == id) else {
            return Ok(());
        };
        self.active = id;
        self.layout()?;
        tab.view.show()?;
        for other in &self.tabs {
            if other.id != id {
                other.view.hide()?;
            }
        }
        self.draw()?;
        self.win.set_focus()?;
        tab.view.set_focus()?;
        Ok(())
    }
}
impl Lab {
    fn group(&mut self, pos: Point<f64>) -> Result<usize> {
        self.serial += 1;
        let id = self.serial;
        let win = WindowBuilder::new(&self.app, format!("lab{id}"))
            .title("LOS-stat Lab")
            .inner_size(1080., 710. + HEIGHT)
            .min_inner_size(MIN_WIDTH, MIN_HEIGHT)
            .position(pos.x, pos.y);
        #[cfg(target_os = "macos")]
        let win = win
            .title_bar_style(tauri::TitleBarStyle::Overlay)
            .hidden_title(true);
        #[cfg(target_os = "windows")]
        let win = win.decorations(false);
        let win = win.build()?;
        let tx = self.tx.clone();
        let bar = win.add_child(
            WebviewBuilder::new(
                format!("bar{id}"),
                WebviewUrl::CustomProtocol("labtabs://localhost/".parse()?),
            )
            .disable_drag_drop_handler()
            .on_document_title_changed(move |_, s| {
                let _ = tx.send(Event::Bar(id, s));
            }),
            Point::new(0., 0.),
            LogicalSize::new(1080., HEIGHT),
        )?;
        let tx = self.tx.clone();

        win.on_window_event(move |event| match event {
            WindowEvent::Resized(_) | WindowEvent::ScaleFactorChanged { .. } => {
                let _ = tx.send(Event::Resize(id));
            }
            WindowEvent::CloseRequested { api, .. } => {
                api.prevent_close();
                let _ = tx.send(Event::Close(Scope::Window(id)));
            }
            _ => {}
        });
        self.groups.push(Group {
            id,
            win,
            bar,
            tabs: vec![],
            active: 0,
        });
        Ok(self.groups.len() - 1)
    }
    fn add(&mut self, g: usize, url: Url) -> Result<()> {
        self.serial += 1;
        let id = self.serial;
        let tx = self.tx.clone();
        let titles = tx.clone();
        let origin = self.home.origin();
        let address = origin.ascii_serialization();
        let script = include_str!("startup.js")
            .replace("__LAB_ORIGIN__", &address)
            .replace("__ENGINE_CSS__", &format!("{STYLE:?}"));
        let dialogs = if self.local {
            include_str!("tabs/dialogs.js").replace("__LAB_ORIGIN__", &address)
        } else {
            String::new()
        };
        let group = &mut self.groups[g];
        let size = group.size()?;
        let view = group.win.add_child(
            WebviewBuilder::new(format!("sheet{id}"), WebviewUrl::External(url))
                .disable_drag_drop_handler()
                .initialization_script(script)
                .initialization_script(
                    include_str!("tabs/sheet-state.js").replace("__LAB_ORIGIN__", &address),
                )
                .initialization_script(
                    include_str!("tabs/close-sheet.js").replace("__LAB_ORIGIN__", &address),
                )
                .initialization_script(dialogs)
                .on_document_title_changed(move |_, title| {
                    let _ = titles.send(Event::Title(id, title));
                })
                .on_new_window(move |url, _| {
                    if url.origin() == origin {
                        let _ = tx.send(if url.path() == dialogs::PATH {
                            Event::Dialog(id, url)
                        } else {
                            Event::Open(id, url)
                        });
                        NewWindowResponse::Deny
                    } else {
                        NewWindowResponse::Allow
                    }
                }),
            Point::new(0., HEIGHT),
            LogicalSize::new(size.width, size.height - HEIGHT),
        )?;
        group.tabs.push(Tab {
            id,
            view,
            title: "Bez nazwy".into(),
            tone: "paper".into(),
            dirty: false,
        });
        group.select(id)
    }
    fn cleanup(&mut self, g: usize, index: usize) -> Result<()> {
        let group = &mut self.groups[g];
        if group.tabs.is_empty() {
            self.groups.remove(g).win.destroy()?;
        } else {
            let id = if group.tabs.iter().any(|t| t.id == group.active) {
                group.active
            } else {
                group.tabs[index.min(group.tabs.len() - 1)].id
            };
            group.select(id)?;
        }
        Ok(())
    }
    fn drop_tab(&mut self, g: usize, index: usize, x: f64, y: f64) -> Result<()> {
        let origin = self.groups[g].origin()?;
        let point = Point::new(origin.x + x, origin.y + y);
        let id = self.groups[g].tabs[index].id;
        let mut target = None;
        for i in std::iter::once(g).chain((0..self.groups.len()).rev().filter(|i| *i != g)) {
            let dest = &self.groups[i];
            if dest.win.is_minimized()? {
                continue;
            }
            let p = dest.origin()?;
            let width = dest.size()?.width;
            if (0.0..width).contains(&(point.x - p.x)) && (0.0..HEIGHT).contains(&(point.y - p.y)) {
                target = Some((i, dest.insertion(point.x - p.x)?));
                break;
            }
        }
        let (to, slot) = match target {
            Some(pair) => pair,
            None if self.groups[g].tabs.len() == 1 => return Ok(()),
            None => (
                self.group(Point::new(point.x - 100., (point.y - 48.).max(24.)))?,
                0,
            ),
        };
        if to == g {
            let group = &mut self.groups[g];
            let tab = group.tabs.remove(index);
            group.tabs.insert(reorder(index, slot), tab);
            return group.select(id);
        }
        let view = &self.groups[g].tabs[index].view;
        if let Err(err) = view.reparent(&self.groups[to].win) {
            let _ = view.reparent(&self.groups[g].win);
            if self.groups[to].tabs.is_empty() {
                self.groups.remove(to).win.destroy()?;
            }
            return Err(err.into());
        }
        let tab = self.groups[g].tabs.remove(index);
        self.groups[to].tabs.insert(slot, tab);
        let dest = self.groups[to].id;
        eprintln!("Lab: karta {id}, okno {} -> {dest}", self.groups[g].id);
        self.cleanup(g, index)?;
        self.groups
            .iter_mut()
            .find(|w| w.id == dest)
            .unwrap()
            .select(id)
    }
    fn event(&mut self, e: Event) -> Result<()> {
        match e {
            Event::Close(scope) => return self.start_close(scope),
            Event::Tick(token) => return self.advance(token),
            Event::Title(id, title) => {
                if title.starts_with("[Lab]") {
                    eprintln!("{}", title.escape_default());
                    return Ok(());
                }
                for w in &mut self.groups {
                    if let Some(tab) = w.tabs.iter_mut().find(|t| t.id == id) {
                        if let Some((tone, dirty, name)) = metadata(&title) {
                            tab.tone = tone.into();
                            tab.dirty = dirty;
                            tab.title = if name.trim().is_empty() {
                                "Bez nazwy"
                            } else {
                                name
                            }
                            .into();
                            w.draw()?;
                        } else if let Some(name) = title.strip_prefix("LOS-stat - ") {
                            tab.title = name.into();
                            w.draw()?;
                        }
                        break;
                    }
                }
            }
            Event::Open(id, url) => {
                self.cancel_close();
                if let Some(g) = self
                    .groups
                    .iter()
                    .position(|w| w.tabs.iter().any(|t| t.id == id))
                {
                    // A denied browser popup is expected once the native tab exists.
                    let source = self.groups[g]
                        .tabs
                        .iter()
                        .find(|t| t.id == id)
                        .unwrap()
                        .view
                        .clone();
                    let address: Vec<_> = url.as_str().encode_utf16().collect();
                    self.add(g, url)?;
                    source.eval(format!(
                        "window.labTabOpened?.(String.fromCharCode(...{address:?}))"
                    ))?;
                }
            }
            Event::Dialog(id, url) => {
                for group in &self.groups {
                    if let Some(tab) = group.tabs.iter().find(|t| t.id == id) {
                        dialogs::show(&group.win, tab.view.clone(), &url)?;
                    }
                }
            }
            Event::Launch(args, dir) => {
                self.cancel_close();
                let mut focused = self.groups.len().saturating_sub(1);
                for (i, group) in self.groups.iter().enumerate() {
                    if group.win.is_focused()? {
                        focused = i;
                    }
                }
                let Some(group) = self.groups.get(focused) else {
                    return Ok(());
                };
                group.win.unminimize()?;
                group.win.set_focus()?;
                match (self.documents)(&self.home, &args, &dir) {
                    Ok(urls) => {
                        for url in urls {
                            self.add(focused, url)?;
                        }
                    }
                    Err(err) => crate::message(&err.to_string()),
                }
            }
            Event::Resize(w) => {
                if let Some(group) = self.groups.iter().find(|a| a.id == w) {
                    group.layout()?;
                    group.report_layout()?;
                }
            }
            Event::Bar(w, msg) => {
                let Some(g) = self.groups.iter().position(|a| a.id == w) else {
                    return Ok(());
                };
                let mut parts = msg.split('/').skip(1);
                let op = parts.next().unwrap_or("");
                let win = &self.groups[g].win;
                match op {
                    "move" => {
                        win.start_dragging()?;
                        return Ok(());
                    }
                    "min" => {
                        win.minimize()?;
                        return Ok(());
                    }
                    "max" => {
                        if win.is_maximized()? {
                            win.unmaximize()?
                        } else {
                            win.maximize()?
                        }
                        return Ok(());
                    }
                    _ => {}
                }
                if op == "ready" {
                    eprintln!("Lab: pasek okna {w} gotowy");
                    return self.groups[g].draw();
                }
                if self.plan.is_some() {
                    return Ok(());
                }
                if op == "window" {
                    return self.start_close(Scope::Window(w));
                }
                if op == "new" {
                    return self.add(g, self.home.clone());
                }
                let Some(id) = parts.next().and_then(|s| s.parse::<usize>().ok()) else {
                    return Ok(());
                };
                let Some(index) = self.groups[g].tabs.iter().position(|t| t.id == id) else {
                    return Ok(());
                };
                match op {
                    "select" => self.groups[g].select(id)?,
                    "drop" => self.drop_tab(
                        g,
                        index,
                        parts.next().ok_or("x")?.parse()?,
                        parts.next().ok_or("y")?.parse()?,
                    )?,
                    "close" => return self.start_close(Scope::Tab(id)),
                    _ => {}
                }
            }
        }
        Ok(())
    }
}
/// Runs Lab. `start` is not called when another copy is already running.
pub fn run(start: impl FnOnce() -> Result<Start> + Send + 'static, documents: Documents) {
    let (tx, rx) = channel();
    let quit = tx.clone();
    let launches = tx.clone();
    #[cfg(target_os = "macos")]
    let finder = tx.clone();
    let server = Arc::new(Mutex::new(None));
    let running = server.clone();
    // The plugin ends a second copy of Lab before setup starts its server.
    let builder = tauri::Builder::default().plugin(tauri_plugin_single_instance::init(
        move |_, args, dir| {
            let args = args.into_iter().skip(1).collect();
            let _ = launches.send(Event::Launch(args, dir.into()));
        },
    ));
    // The standard macOS Quit item sends terminate: directly to NSApplication.
    // Replace only that item; preserve the native Edit and Window menus.
    #[cfg(target_os = "macos")]
    let builder = {
        let requests = tx.clone();
        builder
            .menu(|app| {
                use tauri::menu::{Menu, MenuItem, MenuItemKind};
                let menu = Menu::default(app)?;
                if let Some(MenuItemKind::Submenu(application)) = menu.items()?.first() {
                    let count = application.items()?.len();
                    application.remove_at(count - 1)?;
                    application.append(&MenuItem::with_id(
                        app,
                        "lab-quit",
                        "Zakończ LOS-stat Lab",
                        true,
                        Some("Cmd+Q"),
                    )?)?;
                }
                Ok(menu)
            })
            .on_menu_event(move |_, event| {
                if event.id().as_ref() == "lab-quit" {
                    let _ = requests.send(Event::Close(Scope::Quit));
                }
            })
    };
    builder
        .register_uri_scheme_protocol("labtabs", |_, _| {
            tauri::http::Response::builder()
                .header("Content-Type", "text/html; charset=utf-8")
                .body(include_bytes!("tabs/bar.html").as_slice())
                .unwrap()
        })
        .setup(move |app| {
            #[cfg_attr(not(target_os = "macos"), allow(unused_mut))]
            let Start {
                home,
                documents: mut opened,
                server: mut child,
            } = start().unwrap_or_else(|err| crate::fail(&err.to_string()));
            // Finder sends the files that started the program before setup.
            #[cfg(target_os = "macos")]
            {
                let mut files = vec![];
                while let Ok(event) = rx.try_recv() {
                    if let Event::Launch(args, dir) = event {
                        match documents(&home, &args, &dir) {
                            Ok(urls) => files.extend(urls),
                            Err(err) => crate::message(&err.to_string()),
                        }
                    }
                }
                if !files.is_empty() {
                    opened = files;
                }
            }
            let jobs = child.as_mut().and_then(|s| s.pdf_jobs());
            let mut lab = Lab {
                local: child.is_some(),
                documents,
                app: app.handle().clone(),
                home,
                tx,
                groups: vec![],
                serial: 0,
                plan: None,
            };
            let g = lab.group(Point::new(65., 70.))?;
            *running.lock().unwrap() = child;
            for url in opened {
                lab.add(g, url)?;
            }
            if let Some(jobs) = jobs {
                let app = app.handle().clone();
                thread::spawn(move || crate::pdf::serve(&app, jobs));
            }
            thread::spawn(move || {
                for e in rx {
                    if let Err(err) = lab.event(e) {
                        eprintln!("Lab: {err}");
                    }
                }
            });
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("LOS-stat Lab")
        .run(move |_, event| match event {
            tauri::RunEvent::ExitRequested {
                code: None, api, ..
            } => {
                api.prevent_exit();
                let _ = quit.send(Event::Close(Scope::Quit));
            }
            #[cfg(target_os = "macos")]
            tauri::RunEvent::Opened { urls } => {
                let files: Vec<_> = urls
                    .iter()
                    .filter_map(|url| url.to_file_path().ok())
                    .map(|path| path.to_string_lossy().into_owned())
                    .collect();
                if !files.is_empty() {
                    let _ = finder.send(Event::Launch(files, "/".into()));
                }
            }
            tauri::RunEvent::Exit => drop(server.lock().unwrap().take()),
            _ => {}
        });
}
#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(target_os = "windows")]
    #[test]
    fn minimize_restore_keeps_last_sheet_size() {
        let normal = LogicalSize::new(1080., 742.);
        assert!(can_layout(normal, false));
        assert!(!can_layout(normal, true));
        assert!(!can_layout(LogicalSize::new(144., 32.), false));
        assert!(!can_layout(LogicalSize::new(1080., 0.), false));
        assert!(can_layout(LogicalSize::new(560., 380.), false));
        assert!(can_layout(normal, false));
    }
    #[test]
    fn theme_and_document() {
        for tone in ["classic", "paper", "dim", "steinhaus", "academia"] {
            let value = format!("lab/{tone}/1/a/b.omv");
            assert_eq!(metadata(&value), Some((tone, true, "a/b.omv")));
        }
        assert_eq!(metadata("lab/paper/0/"), Some(("paper", false, "")));
        assert!(metadata("lab/unknown/1/a").is_none());
    }
    #[test]
    fn moving() {
        assert_eq!(reorder(0, 3), 2);
        assert_eq!(reorder(2, 0), 0);
        assert_eq!(reorder(1, 2), 1);
    }
}
