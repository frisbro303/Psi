use std::collections::HashMap;
use std::io::Read;
use std::path::PathBuf;

use chrono::{TimeZone, Utc};
use rusqlite::{params, Connection};
use serde::Deserialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use uuid::Uuid;

const USAGE: &str = "usage:
  psi add                      cards as a JSON list on stdin: [{\"front\", \"back\", \"source\": {\"path\", \"page\", \"quote\"}}]
  psi list [--source PATH] [WORDS...]
  psi edit                     edits as a JSON list on stdin: [{\"id\", \"front\", \"back\", \"source\": {\"path\", \"page\", \"quote\"}}], source optional
  psi delete ID...
  psi place                    new cards' places in the order they're introduced, as a JSON list on stdin: [{\"id\", \"at\"}], at an ISO time: they come as if made then
  psi introduced [--since DAY] [--until DAY]   when each card was first reviewed, with its source: [{\"id\", \"first\", \"source\"}]; DAY as YYYY-MM-DD, until exclusive
  psi import-tau FILE          tau's cards.jsonl, with its reviews";

#[derive(Deserialize)]
struct NewCard {
    front: String,
    back: String,
    source: Option<NewSource>,
}

#[derive(Deserialize)]
struct Edit {
    id: String,
    front: String,
    back: String,
    source: Option<NewSource>,
}

#[derive(Deserialize)]
struct Place {
    id: String,
    at: String,
}

#[derive(Deserialize)]
struct NewSource {
    path: String,
    page: i64,
    #[serde(default)]
    quote: String,
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let result = match args.first().map(String::as_str) {
        Some("add") => add(),
        Some("list") => list(&args[1..]),
        Some("edit") => edit(),
        Some("delete") => delete(&args[1..]),
        Some("place") => place(),
        Some("introduced") => introduced(&args[1..]),
        Some("import-tau") => match args.get(1) {
            Some(file) => import_tau(file),
            None => Err(USAGE.into()),
        },
        _ => Err(USAGE.into()),
    };
    match result {
        Ok(out) => println!("{out}"),
        Err(err) => {
            eprintln!("{err}");
            std::process::exit(1);
        }
    }
}

fn db_path() -> Result<PathBuf, String> {
    let home = std::env::var("HOME").map_err(|e| e.to_string())?;
    Ok(PathBuf::from(home).join("Library/Application Support/com.frisbro.psi/app.db"))
}

fn open() -> Result<Connection, String> {
    let path = db_path()?;
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir).map_err(|e| e.to_string())?;
    }
    let conn = Connection::open(path).map_err(|e| e.to_string())?;
    conn.busy_timeout(std::time::Duration::from_secs(5))
        .map_err(|e| e.to_string())?;
    conn.pragma_update(None, "journal_mode", "WAL")
        .map_err(|e| e.to_string())?;
    conn.execute(
        "CREATE TABLE IF NOT EXISTS ops_log (id TEXT PRIMARY KEY, created_at TEXT NOT NULL, entry TEXT NOT NULL, synced INTEGER NOT NULL DEFAULT 0)",
        [],
    )
    .map_err(|e| e.to_string())?;
    Ok(conn)
}

fn iso(millis: i64) -> String {
    Utc.timestamp_millis_opt(millis)
        .single()
        .unwrap_or_default()
        .format("%Y-%m-%dT%H:%M:%S%.3fZ")
        .to_string()
}

fn now() -> i64 {
    Utc::now().timestamp_millis()
}

fn insert(conn: &mut Connection, ops: &[(String, i64, Value)]) -> Result<usize, String> {
    let tx = conn.transaction().map_err(|e| e.to_string())?;
    let mut inserted = 0;
    {
        let mut stmt = tx
            .prepare("INSERT OR IGNORE INTO ops_log (id, created_at, entry, synced) VALUES (?1, ?2, ?3, 0)")
            .map_err(|e| e.to_string())?;
        for (id, millis, entry) in ops {
            inserted += stmt
                .execute(params![id, iso(*millis), entry.to_string()])
                .map_err(|e| e.to_string())?;
        }
    }
    tx.commit().map_err(|e| e.to_string())?;
    Ok(inserted)
}

fn hash_of(path: &str) -> String {
    std::fs::read(path)
        .map(|bytes| format!("{:x}", Sha256::digest(bytes)))
        .unwrap_or_default()
}

fn source_json(source: &NewSource, hashes: &mut HashMap<String, String>) -> Value {
    let hash = hashes
        .entry(source.path.clone())
        .or_insert_with(|| hash_of(&source.path))
        .clone();
    json!({ "path": source.path, "hash": hash, "page": source.page, "quote": source.quote })
}

fn create(id: &str, front: &str, back: &str, source: Option<Value>) -> Value {
    let mut entry = json!({ "kind": "CreateCard", "id": id, "front": front, "back": back });
    if let Some(source) = source {
        entry["source"] = source;
    }
    entry
}

fn add() -> Result<String, String> {
    let mut input = String::new();
    std::io::stdin()
        .read_to_string(&mut input)
        .map_err(|e| e.to_string())?;
    let cards: Vec<NewCard> = serde_json::from_str(&input).map_err(|e| e.to_string())?;
    let mut hashes = HashMap::new();
    let at = now();
    let mut ids = Vec::new();
    let ops: Vec<(String, i64, Value)> = cards
        .iter()
        .map(|card| {
            let id = Uuid::new_v4().to_string();
            let source = card
                .source
                .as_ref()
                .map(|source| source_json(source, &mut hashes));
            ids.push(id.clone());
            (
                Uuid::new_v4().to_string(),
                at,
                create(&id, &card.front, &card.back, source),
            )
        })
        .collect();
    insert(&mut open()?, &ops)?;
    Ok(json!(ids).to_string())
}

fn edit() -> Result<String, String> {
    let mut input = String::new();
    std::io::stdin()
        .read_to_string(&mut input)
        .map_err(|e| e.to_string())?;
    let edits: Vec<Edit> = serde_json::from_str(&input).map_err(|e| e.to_string())?;
    let at = now();
    let mut hashes = HashMap::new();
    let ops: Vec<(String, i64, Value)> = edits
        .iter()
        .map(|edit| {
            let mut entry = json!({ "kind": "EditCard", "id": edit.id, "front": edit.front, "back": edit.back });
            if let Some(source) = &edit.source {
                entry["source"] = source_json(source, &mut hashes);
            }
            (Uuid::new_v4().to_string(), at, entry)
        })
        .collect();
    let inserted = insert(&mut open()?, &ops)?;
    Ok(json!({ "edited": inserted }).to_string())
}

fn delete(ids: &[String]) -> Result<String, String> {
    if ids.is_empty() {
        return Err(USAGE.into());
    }
    let at = now();
    let ops: Vec<(String, i64, Value)> = ids
        .iter()
        .map(|id| {
            (
                Uuid::new_v4().to_string(),
                at,
                json!({ "kind": "DeleteCard", "id": id }),
            )
        })
        .collect();
    let inserted = insert(&mut open()?, &ops)?;
    Ok(json!({ "deleted": inserted }).to_string())
}

fn place() -> Result<String, String> {
    let mut input = String::new();
    std::io::stdin()
        .read_to_string(&mut input)
        .map_err(|e| e.to_string())?;
    let places: Vec<Place> = serde_json::from_str(&input).map_err(|e| e.to_string())?;
    for place in &places {
        chrono::DateTime::parse_from_rfc3339(&place.at).map_err(|e| format!("{}: {e}", place.at))?;
    }
    let at = now();
    let ops: Vec<(String, i64, Value)> = places
        .iter()
        .map(|place| {
            (
                Uuid::new_v4().to_string(),
                at,
                json!({ "kind": "PlaceCard", "id": place.id, "at": place.at }),
            )
        })
        .collect();
    let inserted = insert(&mut open()?, &ops)?;
    Ok(json!({ "placed": inserted }).to_string())
}

fn introduced(args: &[String]) -> Result<String, String> {
    let mut since = String::new();
    let mut until = String::from("9999");
    let mut rest = args.iter();
    while let Some(arg) = rest.next() {
        match arg.as_str() {
            "--since" => since = rest.next().cloned().ok_or(USAGE)?,
            "--until" => until = rest.next().cloned().ok_or(USAGE)?,
            _ => return Err(USAGE.into()),
        }
    }
    let conn = open()?;
    let mut stmt = conn
        .prepare("SELECT created_at, entry FROM ops_log ORDER BY created_at, id")
        .map_err(|e| e.to_string())?;
    let rows = stmt
        .query_map([], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
        })
        .map_err(|e| e.to_string())?
        .filter_map(Result::ok);
    let mut sources: HashMap<String, Value> = HashMap::new();
    let mut first: Vec<(String, String)> = Vec::new();
    let mut seen: HashMap<String, ()> = HashMap::new();
    for (at, entry) in rows {
        let Ok(entry) = serde_json::from_str::<Value>(&entry) else {
            continue;
        };
        let id = entry["id"].as_str().unwrap_or_default().to_string();
        match entry["kind"].as_str() {
            Some("CreateCard") => {
                sources.insert(id, entry["source"].clone());
            }
            Some("EditCard") if entry["source"].is_object() => {
                if sources.contains_key(&id) {
                    sources.insert(id, entry["source"].clone());
                }
            }
            Some("DeleteCard") => {
                sources.remove(&id);
            }
            Some("ReviewCard") if seen.insert(id.clone(), ()).is_none() => first.push((id, at)),
            _ => {}
        }
    }
    let shown: Vec<Value> = first
        .into_iter()
        .filter(|(_, at)| at.as_str() >= since.as_str() && at.as_str() < until.as_str())
        .filter_map(|(id, at)| {
            let source = sources.get(&id)?;
            Some(json!({ "id": id, "first": at, "source": { "path": source["path"], "page": source["page"] } }))
        })
        .collect();
    serde_json::to_string(&shown).map_err(|e| e.to_string())
}

fn list(args: &[String]) -> Result<String, String> {
    let mut source_filter = None;
    let mut words = Vec::new();
    let mut rest = args.iter();
    while let Some(arg) = rest.next() {
        if arg == "--source" {
            source_filter = rest.next().cloned();
        } else {
            words.extend(arg.split_whitespace().map(str::to_lowercase));
        }
    }
    let conn = open()?;
    let mut stmt = conn
        .prepare("SELECT entry FROM ops_log ORDER BY created_at, id")
        .map_err(|e| e.to_string())?;
    let entries = stmt
        .query_map([], |row| row.get::<_, String>(0))
        .map_err(|e| e.to_string())?
        .filter_map(Result::ok)
        .filter_map(|entry| serde_json::from_str::<Value>(&entry).ok());
    let mut order: Vec<String> = Vec::new();
    let mut cards: HashMap<String, Value> = HashMap::new();
    for entry in entries {
        let id = entry["id"].as_str().unwrap_or_default().to_string();
        match entry["kind"].as_str() {
            Some("CreateCard") => {
                if !cards.contains_key(&id) {
                    order.push(id.clone());
                }
                cards.insert(id.clone(), json!({ "id": id, "front": entry["front"], "back": entry["back"], "source": entry["source"] }));
            }
            Some("EditCard") => {
                if let Some(card) = cards.get_mut(&id) {
                    card["front"] = entry["front"].clone();
                    card["back"] = entry["back"].clone();
                    if entry["source"].is_object() {
                        card["source"] = entry["source"].clone();
                    }
                }
            }
            Some("DeleteCard") => {
                cards.remove(&id);
            }
            _ => {}
        }
    }
    let shown: Vec<&Value> = order
        .iter()
        .filter_map(|id| cards.get(id))
        .filter(|card| {
            source_filter
                .as_ref()
                .map_or(true, |path| card["source"]["path"].as_str() == Some(path))
        })
        .filter(|card| {
            let text = format!(
                "{} {}",
                card["front"].as_str().unwrap_or_default(),
                card["back"].as_str().unwrap_or_default()
            )
            .to_lowercase();
            words.iter().all(|word| text.contains(word.as_str()))
        })
        .collect();
    Ok(json!(shown).to_string())
}

fn import_tau(file: &str) -> Result<String, String> {
    let text = std::fs::read_to_string(file).map_err(|e| e.to_string())?;
    let lines: Vec<Value> = text
        .lines()
        .filter_map(|line| serde_json::from_str(line).ok())
        .collect();
    let earliest = lines
        .iter()
        .filter_map(|line| line["add"]["t"].as_i64())
        .min()
        .unwrap_or_else(now);
    let card_id = |tau_id: &str| {
        Uuid::new_v5(
            &Uuid::NAMESPACE_URL,
            format!("tau-card:{tau_id}").as_bytes(),
        )
        .to_string()
    };
    let op_id = |key: String| {
        Uuid::new_v5(&Uuid::NAMESPACE_URL, format!("tau-op:{key}").as_bytes()).to_string()
    };

    let mut live: HashMap<String, (i64, Value, Vec<(i64, i64)>)> = HashMap::new();
    let mut order: Vec<String> = Vec::new();
    for line in &lines {
        if let Some(add) = line.get("add") {
            let id = add["id"].as_str().unwrap_or_default().to_string();
            let t = add["t"].as_i64().unwrap_or(earliest);
            order.retain(|seen| *seen != id);
            order.push(id.clone());
            live.insert(id, (t, add.clone(), Vec::new()));
        } else if let Some(delete) = line.get("delete") {
            let id = delete["id"].as_str().unwrap_or_default();
            live.remove(id);
            order.retain(|seen| seen != id);
        } else if let Some(review) = line.get("review") {
            let id = review["id"].as_str().unwrap_or_default();
            if let (Some(card), Some(t), Some(rating)) = (
                live.get_mut(id),
                review["t"].as_i64(),
                review["rating"].as_i64(),
            ) {
                card.2.push((t, rating));
            }
        }
    }

    let first_review = live
        .values()
        .flat_map(|card| card.2.iter().map(|(t, _)| *t))
        .min()
        .unwrap_or_else(now);
    let mut hashes = HashMap::new();
    let mut ops = Vec::new();
    let mut reviews = 0;
    for (k, tau_id) in order.iter().enumerate() {
        let (tau_t, add, card_reviews) = &live[tau_id];
        let t = &if *tau_t > 0 {
            *tau_t
        } else {
            first_review - (order.len() - k) as i64 * 1000
        };
        let id = card_id(tau_id);
        let source = add
            .get("source")
            .filter(|source| source.is_object())
            .map(|source| {
                source_json(
                    &NewSource {
                        path: source["path"].as_str().unwrap_or_default().into(),
                        page: source["page"].as_i64().unwrap_or_default(),
                        quote: source["quote"].as_str().unwrap_or_default().into(),
                    },
                    &mut hashes,
                )
            });
        ops.push((
            op_id(format!("{tau_id}:add:{tau_t}")),
            *t,
            create(
                &id,
                add["front"].as_str().unwrap_or_default(),
                add["back"].as_str().unwrap_or_default(),
                source,
            ),
        ));
        for (review_t, rating) in card_reviews {
            let rating = match rating {
                1 => "Again",
                2 => "Hard",
                4 => "Easy",
                _ => "Good",
            };
            ops.push((
                op_id(format!("{tau_id}:review:{review_t}")),
                *review_t,
                json!({ "kind": "ReviewCard", "id": id, "rating": rating }),
            ));
            reviews += 1;
        }
    }
    let inserted = insert(&mut open()?, &ops)?;
    Ok(json!({ "cards": order.len(), "reviews": reviews, "inserted": inserted }).to_string())
}
