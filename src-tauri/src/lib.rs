mod ai;
mod deep_link;
mod local_db;
mod local_store;
mod menu;
mod packages;
mod typst_highlight;
mod typst_renderer;
mod zoom;

use deep_link::take_deep_link;
use local_db::{
    db_get_ops, db_get_pending_ops, db_insert_ops, db_mark_synced, db_set_sync_cursor,
    db_sync_cursor,
};
use local_store::{store_delete, store_get, store_set};
use typst_highlight::highlight_typst;
use typst_renderer::render_typst;
use zoom::set_zoom;

#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    tauri::Builder::default()
        .menu(menu::build)
        .on_menu_event(menu::handle)
        .plugin(tauri_plugin_deep_link::init())
        .plugin(tauri_plugin_opener::init())
        .setup(|app| {
            deep_link::listen(app);
            ai::setup(app.handle());
            Ok(())
        })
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
            set_zoom,
            take_deep_link,
            ai::ai_status,
            ai::ai_download,
            ai::ai_select,
            ai::ai_cancel,
            ai::ai_draft,
            ai::ai_split,
            ai::ai_pdf,
            ai::read_dropped_image
        ])
        .build(tauri::generate_context!())
        .expect("error while running tauri application")
        .run(|_, event| {
            if let tauri::RunEvent::Exit = event {
                ai::unload();
            }
        });
}
