use std::sync::Mutex;

use tauri::{Emitter, Manager};
use tauri_plugin_deep_link::DeepLinkExt;

#[derive(Default)]
pub struct Pending(Mutex<Option<String>>);

pub fn listen(app: &tauri::App) {
    app.manage(Pending::default());
    let handle = app.handle().clone();
    app.deep_link().on_open_url(move |event| {
        if let Some(url) = event.urls().last() {
            let url = url.to_string();
            if let Ok(mut pending) = handle.state::<Pending>().0.lock() {
                *pending = Some(url.clone());
            }
            let _ = handle.emit("deep-link", url);
        }
    });
}

#[tauri::command]
pub fn take_deep_link(pending: tauri::State<Pending>) -> Option<String> {
    pending.0.lock().ok().and_then(|mut url| url.take())
}
