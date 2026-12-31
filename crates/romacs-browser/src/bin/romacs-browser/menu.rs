//! The page has declined the click. Report Chromium's targets without
//! holding a callback or ever running Chromium's native menu.

use cef::*;
use romacs_browser_proto::{ContextMenu, Push};
use serde_json::Value;

use crate::{client, requests, state};

wrap_context_menu_handler! {
    pub struct Menu { page: u64 }
    impl ContextMenuHandler {
        fn on_before_context_menu(&self, browser: Option<&mut Browser>, frame: Option<&mut Frame>,
                                  params: Option<&mut ContextMenuParams>, model: Option<&mut MenuModel>) {
            if let Some(model) = model { model.clear(); }
            let Some(params) = params else { return };
            let id = clicked_frame(browser.as_deref(), frame.as_deref(), params);
            let mut menu = targets(params);
            state::with(|helper| {
                menu.serial = helper.next_interaction();
                let Some(entry) = helper.pages.get_mut(&self.page) else { return };
                entry.pointer.menu = id.map(|id| (menu.serial, id));
                if entry.pointer.menu.is_none() {
                    menu.selection.clear();
                    menu.editable = false;
                    menu.edit_flags = 0;
                    menu.suggestions.clear();
                }
                helper.flush_page(self.page);
                helper.push(&Push::ContextMenu { page: self.page, menu });
            });
        }
    }
}

fn clicked_frame(browser: Option<&Browser>, frame: Option<&Frame>, params: &ContextMenuParams) -> Option<String> {
    let frame = frame?;
    let frame_url = CefString::from(&params.frame_url()).to_string();
    let page_url = CefString::from(&params.page_url()).to_string();
    if frame.is_main() == 0 || frame_url.is_empty() || frame_url == page_url {
        return Some(client::identifier(frame)).filter(|s| !s.is_empty());
    }
    // After a focused subframe navigates, CEF can pass the main frame while
    // params.frame_url still names the subframe. Bind to it only if unique.
    let browser = browser?;
    let mut ids = CefStringList::new();
    browser.frame_identifiers(Some(&mut ids));
    let mut found = None;
    for id in ids {
        let Some(candidate) = browser.frame_by_identifier(Some(&CefString::from(id.as_str()))) else { continue };
        if candidate.is_valid() == 0 || candidate.is_main() != 0 { continue }
        if CefString::from(&candidate.url()).to_string() == frame_url {
            if found.is_some() { return None }
            found = Some(id);
        }
    }
    found.filter(|s| !s.is_empty())
}

fn targets(params: &ContextMenuParams) -> ContextMenu {
    let mut omitted = Vec::new();
    let image = if params.media_type() == ContextMenuMediaType::IMAGE {
        let text = CefString::from(&params.source_url()).to_string();
        if text.is_empty() || text.len() > 1 << 20 {
            omitted.push("image".to_owned());
            String::new()
        } else { text }
    } else { String::new() };
    let mut whole = |name: &str, value: CefStringUserfree| {
        let text = CefString::from(&value).to_string();
        if text.len() <= 1 << 20 { return text }
        omitted.push(name.to_owned());
        String::new()
    };
    let mut list = CefStringList::new();
    params.dictionary_suggestions(Some(&mut list));
    let misspelling = whole("misspelling", params.misspelled_word());
    ContextMenu {
        x: params.xcoord(), y: params.ycoord(),
        link: whole("link", params.link_url()), raw_link: whole("raw-link", params.unfiltered_link_url()),
        image, selection: whole("selection", params.selection_text()),
        editable: params.is_editable() != 0, edit_flags: params.edit_state_flags().as_ref().0,
        misspelling, suggestions: list.into_iter().filter(|s| s.len() <= 256).take(5).collect(),
        omitted, ..ContextMenu::default()
    }
}

pub fn reply(page: u64, request: u64, params: &str) {
    let action = serde_json::from_str(params).map_err(|_| "invalid menu parameters")
        .and_then(|params| act(page, &params));
    let ok = action.is_ok();
    let result = action.err().unwrap_or("{}").to_owned();
    state::with(|helper| helper.push(&Push::Reply { request, ok, result }));
}

fn act(page: u64, params: &Value) -> Result<(), &'static str> {
    let browser = requests::browser(page).filter(|b| b.is_valid() != 0).ok_or("page closed")?;
    let host = browser.host().ok_or("page closed")?;
    if let Some(url) = params["save"].as_str() {
        if !["http://", "https://", "data:", "blob:"].iter().any(|prefix| url.starts_with(prefix)) {
            return Err("unsupported image address");
        }
        host.start_download(Some(&CefString::from(url)));
        return Ok(());
    }

    let serial = params["serial"].as_u64().ok_or("missing click")?;
    let (held, renderer_focus) = state::with(|h| {
        let pointer = &h.pages.get(&page)?.pointer;
        let held = pointer.menu.as_ref().filter(|(s, _)| *s == serial).map(|(_, id)| id.clone())?;
        Some((held, pointer.focused.clone()))
    }).flatten().ok_or("the page moved on")?;
    let frame = browser.frame_by_identifier(Some(&CefString::from(held.as_str())))
        .filter(|f| f.is_valid() != 0).ok_or("the page moved on")?;
    let focused = browser.focused_frame().filter(|f| f.is_valid() != 0).ok_or("the page moved on")?;
    // After a focused subframe navigates, CEF can report the main frame as
    // focused. Trust the live subframe only if neither CEF nor the renderer
    // reports focus in another frame.
    if (client::identifier(&focused) != held && (frame.is_main() != 0 || focused.is_main() == 0))
        || renderer_focus.as_deref().is_some_and(|id| id != held) {
        return Err("the page moved on");
    }
    if let Some(word) = params["replace"].as_str() {
        host.replace_misspelling(Some(&CefString::from(word)));
    } else if let Some(text) = params["paste"].as_str() {
        crate::keys::commit(page, &host, text);
    } else if params["delete"] == true {
        frame.del();
    } else {
        return Err("unknown page menu action");
    }
    Ok(())
}
