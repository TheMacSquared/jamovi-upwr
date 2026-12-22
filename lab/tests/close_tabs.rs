#![allow(dead_code)]
use std::{
    cell::RefCell,
    rc::Rc,
    sync::mpsc::{channel, Sender},
    thread,
};
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
#[path = "../examples/tabs/close.rs"]
mod close;
use close::{Plan, Scope};
enum Event {
    Tick(usize),
}
#[derive(Default)]
struct State {
    dirty: bool,
    reply: String,
    js: Vec<String>,
    closed: bool,
}
#[derive(Default, Clone)]
struct Webview(Rc<RefCell<State>>);
impl Webview {
    fn eval(&self, s: impl AsRef<str>) -> Result<()> {
        self.0.borrow_mut().js.push(s.as_ref().into());
        Ok(())
    }
    fn eval_with_callback(&self, s: String, f: impl Fn(String)) -> Result<()> {
        let d = self.0.borrow();
        f(if s.contains("dirty") {
            (d.dirty as u8).to_string()
        } else {
            format!("{:?}", d.reply)
        });
        Ok(())
    }
    fn unminimize(&self) -> Result<()> {
        Ok(())
    }
    fn close(&self) -> Result<()> {
        self.0.borrow_mut().closed = true;
        Ok(())
    }
    fn destroy(&self) -> Result<()> {
        self.close()
    }
    fn exit(&self, _: i32) {
        self.close().unwrap()
    }
}
struct Tab {
    id: usize,
    view: Webview,
}
struct Group {
    id: usize,
    tabs: Vec<Tab>,
    active: usize,
    bar: Webview,
    win: Webview,
}
impl Group {
    fn select(&mut self, id: usize) -> Result<()> {
        self.active = id;
        Ok(())
    }
}
struct Lab {
    groups: Vec<Group>,
    app: Webview,
    plan: Option<Plan>,
    tx: Sender<Event>,
    serial: usize,
}
impl Lab {
    fn cleanup(&mut self, _: usize, _: usize) -> Result<()> {
        Ok(())
    }
}
fn setup() -> (Lab, Vec<Webview>) {
    let v: Vec<Webview> = (0..4).map(|_| Webview::default()).collect();
    for w in &v {
        w.0.borrow_mut().dirty = true
    }
    let groups = (0..2)
        .map(|n| Group {
            id: n,
            active: n * 2,
            tabs: (n * 2..n * 2 + 2)
                .map(|id| Tab {
                    id,
                    view: v[id].clone(),
                })
                .collect(),
            win: Webview::default(),
            bar: Webview::default(),
        })
        .collect();
    (
        Lab {
            groups,
            app: Webview::default(),
            plan: None,
            tx: channel().0,
            serial: 0,
        },
        v,
    )
}
#[test]
fn discard_then_cancel() {
    let (mut l, v) = setup();
    l.start_close(Scope::Window(0)).unwrap();
    l.advance(1).unwrap();
    v[0].0.borrow_mut().reply = "discard".into();
    l.advance(1).unwrap();
    v[1].0.borrow_mut().reply = "cancel".into();
    l.advance(1).unwrap();
    assert_eq!(l.groups.len(), 2);
    assert!(l.plan.is_none());
    assert!(v[0].0.borrow().dirty);
    assert!(v[0].0.borrow().js.last().unwrap().contains("release"));
}
#[test]
fn save_all_window() {
    let (mut l, v) = setup();
    l.start_close(Scope::Window(0)).unwrap();
    l.advance(1).unwrap();
    for i in 0..2 {
        let mut d = v[i].0.borrow_mut();
        assert!(d
            .js
            .last()
            .unwrap()
            .contains(if i == 0 { "false" } else { "true" }));
        d.dirty = false;
        d.reply = "all".into();
        drop(d);
        l.advance(1).unwrap();
    }
    assert_eq!(l.groups.len(), 1);
    assert_eq!(l.groups[0].id, 1);
    assert!(v[2].0.borrow().js.is_empty());
}
#[test]
fn unchanged() {
    let (mut l, v) = setup();
    v[0].0.borrow_mut().dirty = false;
    l.start_close(Scope::Tab(0)).unwrap();
    l.advance(1).unwrap();
    assert!(v[0].0.borrow().closed);
    assert_eq!(l.groups[0].tabs.len(), 1);
}
#[test]
fn failed_save() {
    let (mut l, v) = setup();
    l.start_close(Scope::Quit).unwrap();
    l.advance(1).unwrap();
    v[0].0.borrow_mut().reply = "saved".into();
    l.advance(1).unwrap();
    assert!(l.plan.is_none());
    assert!(!l.app.0.borrow().closed);
}
#[test]
fn quit_all() {
    let (mut l, v) = setup();
    l.start_close(Scope::Quit).unwrap();
    l.advance(1).unwrap();
    for w in v {
        assert!(!l.app.0.borrow().closed);
        w.0.borrow_mut().reply = "discard".into();
        l.advance(1).unwrap();
    }
    assert!(l.app.0.borrow().closed);
}
