mod local_db;
mod local_store;
mod migrate;
mod typst_highlight;
mod typst_renderer;
mod zoom;

use local_db::{db_get_ops, db_set_sync_cursor, db_sync_cursor, db_get_pending_ops, db_insert_ops, db_mark_synced};
use local_store::{store_delete, store_get, store_set};
use typst_highlight::highlight_typst;
use typst_renderer::render_typst;
use zoom::set_zoom;

#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    tauri::Builder::default()
        .setup(|app| {
            if let Err(err) = migrate::from_ripple(app) {
                eprintln!("copying Ripple's data failed: {err}");
            }
            Ok(())
        })
        .plugin(tauri_plugin_opener::init())
        .plugin(tauri_plugin_store::Builder::new().build())
        .invoke_handler(tauri::generate_handler![
            render_typst,
            store_set,
            store_get,
            store_delete,
            db_insert_ops,
            db_mark_synced,
            db_get_ops,
            db_get_pending_ops,
            db_sync_cursor,
            db_set_sync_cursor,
            highlight_typst,
            set_zoom
        ])
        .run(tauri::generate_context!())
        .expect("error while running tauri application");
}
