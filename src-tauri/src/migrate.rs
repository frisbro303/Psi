use std::fs;
use std::path::Path;

use tauri::Manager;

const OLD_IDENTIFIER: &str = "com.frisbro.ripple";

pub fn from_ripple(app: &tauri::App) -> Result<(), String> {
    let new_dir = app.path().app_data_dir().map_err(|e| e.to_string())?;
    let Some(old_dir) = new_dir.parent().map(|parent| parent.join(OLD_IDENTIFIER)) else {
        return Ok(());
    };
    if !old_dir.is_dir() || new_dir.join("app.db").exists() || new_dir.join("app.json").exists() {
        return Ok(());
    }
    copy_dir(&old_dir, &new_dir)
}

fn copy_dir(from: &Path, to: &Path) -> Result<(), String> {
    fs::create_dir_all(to).map_err(|e| e.to_string())?;
    for entry in fs::read_dir(from).map_err(|e| e.to_string())? {
        let entry = entry.map_err(|e| e.to_string())?;
        let target = to.join(entry.file_name());
        if entry.file_type().map_err(|e| e.to_string())?.is_dir() {
            copy_dir(&entry.path(), &target)?;
        } else {
            fs::copy(entry.path(), &target).map_err(|e| e.to_string())?;
        }
    }
    Ok(())
}
