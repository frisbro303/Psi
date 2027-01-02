use tauri_plugin_store::StoreExt;

#[tauri::command(async)]
pub fn store_set(
    app: tauri::AppHandle,
    key: String,
    value: serde_json::Value,
) -> Result<(), String> {
    let store = app.store("app.json").map_err(|e| e.to_string())?;
    store.set(key, value);
    store.save().map_err(|e| e.to_string())?;
    Ok(())
}

#[tauri::command(async)]
pub fn store_get(app: tauri::AppHandle, key: String) -> Result<Option<serde_json::Value>, String> {
    let store = app.store("app.json").map_err(|e| e.to_string())?;
    Ok(store.get(key))
}

#[tauri::command(async)]
pub fn store_delete(app: tauri::AppHandle, key: String) -> Result<(), String> {
    let store = app.store("app.json").map_err(|e| e.to_string())?;
    store.delete(key);
    store.save().map_err(|e| e.to_string())?;
    Ok(())
}
