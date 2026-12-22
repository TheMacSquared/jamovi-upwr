use super::*;
use std::time::Duration;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Scope {
    Tab(usize),
    Window(usize),
    Quit,
}

impl Scope {
    fn includes(self, group: usize, tab: usize) -> bool {
        match self {
            Self::Tab(id) => id == tab,
            Self::Window(id) => id == group,
            Self::Quit => true,
        }
    }
    fn name(self) -> &'static str {
        match self {
            Self::Tab(_) => "tab",
            Self::Window(_) => "window",
            Self::Quit => "quit",
        }
    }
}

pub(super) struct Plan {
    scope: Scope,
    token: usize,
    targets: Vec<usize>,
    discarded: Vec<usize>,
    current: Option<usize>,
    all: bool,
}

fn query(view: &Webview, expr: &str) -> Result<String> {
    let (tx, rx) = channel();
    view.eval_with_callback(expr.to_owned(), move |v| {
        let _ = tx.send(v);
    })?;
    Ok(rx.recv_timeout(Duration::from_secs(3))?)
}

impl Lab {
    fn locate(&self, id: usize) -> Result<(usize, usize)> {
        for (g, w) in self.groups.iter().enumerate() {
            if let Some(i) = w.tabs.iter().position(|t| t.id == id) {
                return Ok((g, i));
            }
        }
        Err("Missing document during close".into())
    }
    fn sheet(&self, id: usize) -> Result<&Webview> {
        let (g, i) = self.locate(id)?;
        Ok(&self.groups[g].tabs[i].view)
    }
    fn tick(&self, token: usize, ms: u64) {
        let tx = self.tx.clone();
        thread::spawn(move || {
            thread::sleep(Duration::from_millis(ms));
            let _ = tx.send(Event::Tick(token));
        });
    }
    pub(super) fn start_close(&mut self, scope: Scope) -> Result<()> {
        if self.plan.is_some() {
            return Ok(());
        }
        let mut targets = vec![];
        for w in &self.groups {
            for t in w
                .tabs
                .iter()
                .filter(|t| t.id == w.active)
                .chain(w.tabs.iter().filter(|t| t.id != w.active))
            {
                if scope.includes(w.id, t.id) {
                    targets.push(t.id);
                }
            }
        }
        if targets.is_empty() {
            if self.groups.is_empty() {
                self.app.exit(0)
            }
            return Ok(());
        }
        self.serial += 1;
        self.plan = Some(Plan {
            scope,
            token: self.serial,
            targets,
            discarded: vec![],
            current: None,
            all: false,
        });
        for &id in &self.plan.as_ref().unwrap().targets {
            if let Err(e) = self.sheet(id)?.eval("window.labClose?.prepare()") {
                self.cancel_close();
                return Err(e.into());
            }
        }
        self.tick(self.serial, 250);
        Ok(())
    }
    pub(super) fn cancel_close(&mut self) {
        if let Some(plan) = self.plan.take() {
            for id in plan.targets {
                if let Ok(view) = self.sheet(id) {
                    let _ = view.eval("window.labClose?.release()");
                }
            }
        }
    }
    pub(super) fn advance(&mut self, token: usize) -> Result<()> {
        if self.plan.as_ref().map(|p| p.token) != Some(token) {
            return Ok(());
        }
        let result = self.step();
        if result.is_err() {
            self.cancel_close();
        }
        result
    }
    fn step(&mut self) -> Result<()> {
        let plan = self.plan.as_ref().unwrap();
        let token = plan.token;
        if let Some(id) = plan.current {
            let reply = query(
                self.sheet(id)?,
                &format!("window.labClose?.poll({token}) ?? 'cancel'"),
            )?;
            match reply.as_str() {
                "\"pending\"" => {
                    self.tick(token, 160);
                    return Ok(());
                }
                "\"discard\"" => self.plan.as_mut().unwrap().discarded.push(id),
                "\"saved\"" | "\"all\"" => {
                    if query(self.sheet(id)?, "window.labClose?.dirty() ?? -1")? != "0" {
                        self.cancel_close();
                        return Ok(());
                    }
                    if reply == "\"all\"" {
                        self.plan.as_mut().unwrap().all = true;
                    }
                }
                _ => {
                    self.cancel_close();
                    return Ok(());
                }
            }
            self.sheet(id)?.eval("window.labClose.freeze()")?;
            self.plan.as_mut().unwrap().current = None;
        }
        // Re-read every live model, including tabs that were initially clean.
        let plan = self.plan.as_ref().unwrap();
        let mut dirty = vec![];
        for &id in &plan.targets {
            if plan.discarded.contains(&id) {
                continue;
            }
            match query(self.sheet(id)?, "window.labClose?.dirty() ?? -1")?.as_str() {
                "0" => {}
                "1" => dirty.push(id),
                _ => {
                    let (g, _) = self.locate(id)?;
                    self.groups[g].select(id)?;
                    self.groups[g].bar.eval("window.closeUnavailable()")?;
                    return Err("Cannot verify document state".into());
                }
            }
        }
        if let Some(&id) = dirty.first() {
            let (g, index) = self.locate(id)?;
            let js = format!(
                "window.labClose.begin({token},{},{},'{}',{})",
                dirty.len(),
                plan.all,
                plan.scope.name(),
                index + 1
            );
            self.groups[g].win.unminimize()?;
            self.groups[g].select(id)?;
            self.sheet(id)?.eval(js)?;
            self.plan.as_mut().unwrap().current = Some(id);
            self.tick(token, 160);
            return Ok(());
        }
        let scope = plan.scope;
        match scope {
            Scope::Tab(id) => {
                let (g, index) = self.locate(id)?;
                self.groups[g].tabs[index].view.close()?;
                self.groups[g].tabs.remove(index);
                self.cleanup(g, index)?;
            }
            Scope::Window(id) => {
                if let Some(i) = self.groups.iter().position(|w| w.id == id) {
                    self.groups[i].win.destroy()?;
                    self.groups.remove(i);
                }
            }
            Scope::Quit => self.app.exit(0),
        }
        self.plan = None;
        Ok(())
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn scopes() {
        assert!(!Scope::Tab(1).includes(1, 2));
        assert!(Scope::Tab(1).includes(2, 1));
        assert!(Scope::Window(1).includes(1, 2));
        assert!(!Scope::Window(1).includes(2, 1));
        assert!(Scope::Quit.includes(2, 1));
    }
}
