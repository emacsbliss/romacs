//! The page has declined the click. Report Chromium's targets without
//! holding a callback or ever running Chromium's native menu.

use cef::*;
use romacs_browser_proto::{ContextMenu, Push};
use serde_json::Value;

use crate::{client, requests, state};

wrap_context_menu_handler! {
    pub struct Menu { page: u64 }
    impl ContextMenuHandler {
        fn on_before_context_menu(&self, _browser: Option<&mut Browser>, frame: Option<&mut Frame>,
                                  params: Option<&mut ContextMenuParams>, model: Option<&mut MenuModel>) {
            if let Some(model) = model { model.clear(); }
            let Some(params) = params else { return };
            let id = frame.as_deref().map(client::identifier).filter(|s| !s.is_empty());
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

fn targets(params: &ContextMenuParams) -> ContextMenu {
    let mut omitted = Vec::new();
    let mut whole = |name: &str, value: CefStringUserfree| {
        let text = CefString::from(&value).to_string();
        if text.len() <= 1 << 20 { return text }
        omitted.push(name.to_owned());
        String::new()
    };
    let mut list = CefStringList::new();
    params.dictionary_suggestions(Some(&mut list));
    let image = if params.media_type() == ContextMenuMediaType::IMAGE {
        whole("image", params.source_url())
    } else { String::new() };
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

pub fn loading(page: u64, frame: &Frame) {
    let id = client::identifier(frame);
    state::with(|helper| {
        if let Some(entry) = helper.pages.get_mut(&page)
            && entry.pointer.menu.as_ref().is_some_and(|(_, held)| held == &id) {
            entry.pointer.menu = None;
        }
    });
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

    // A renderer swap can give the new load a different frame identifier.
    // Checking focus also rejects that case, where loading() saw no match.
    let serial = params["serial"].as_u64().ok_or("missing click")?;
    let frame = browser.focused_frame().filter(|f| f.is_valid() != 0).ok_or("the page moved on")?;
    let clicked = (serial, client::identifier(&frame));
    if state::with(|h| h.pages.get(&page).and_then(|p| p.pointer.menu.as_ref()) == Some(&clicked)) != Some(true) {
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
