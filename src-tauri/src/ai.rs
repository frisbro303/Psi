use std::fs::{self, File, OpenOptions};
use std::io::{Read, Write};
use std::num::NonZeroU32;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Mutex, OnceLock};

use llama_cpp_2::context::params::LlamaContextParams;
use llama_cpp_2::llama_backend::LlamaBackend;
use llama_cpp_2::llama_batch::LlamaBatch;
use llama_cpp_2::model::params::LlamaModelParams;
use llama_cpp_2::model::{LlamaChatMessage, LlamaModel};
use llama_cpp_2::sampling::LlamaSampler;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use tauri::{AppHandle, Emitter, Manager};

struct Spec {
    id: &'static str,
    url: &'static str,
    file: &'static str,
    sha256: &'static str,
    thinks: bool,
}

const MODELS: [Spec; 3] = [
    Spec {
        id: "qwen3-4b-instruct",
        url: "https://huggingface.co/unsloth/Qwen3-4B-Instruct-2507-GGUF/resolve/a06e946bb6b655725eafa393f4a9745d460374c9/Qwen3-4B-Instruct-2507-Q4_K_M.gguf",
        file: "Qwen3-4B-Instruct-2507-Q4_K_M.gguf",
        sha256: "3605803b982cb64aead44f6c1b2ae36e3acdb41d8e46c8a94c6533bc4c67e597",
        thinks: false,
    },
    Spec {
        id: "qwen3-4b-thinking",
        url: "https://huggingface.co/unsloth/Qwen3-4B-Thinking-2507-GGUF/resolve/f40adb104d4d44aee52f398b60597c5866a973a3/Qwen3-4B-Thinking-2507-Q4_K_M.gguf",
        file: "Qwen3-4B-Thinking-2507-Q4_K_M.gguf",
        sha256: "ddd52e18200baab281c5c46f70d544ce4d4fe4846eab1608f2fff48a64554212",
        thinks: true,
    },
    Spec {
        id: "qwen3-8b",
        url: "https://huggingface.co/unsloth/Qwen3-8B-GGUF/resolve/a6adef130ffb23ddaf1a62fec9dced968c9bc482/Qwen3-8B-Q4_K_M.gguf",
        file: "Qwen3-8B-Q4_K_M.gguf",
        sha256: "120307ba529eb2439d6c430d94104dabd578497bc7bfe7e322b5d9933b449bd4",
        thinks: true,
    },
];
const SPARE_BYTES: u64 = 2 << 30;

const SYSTEM: &str = include_str!("../prompts/system.md");
const DRAFT: &str = include_str!("../prompts/draft.md");
const SPLIT: &str = include_str!("../prompts/split.md");
const PAGE: &str = include_str!("../prompts/page.md");
const FIX: &str = include_str!("../prompts/fix.md");
const FIX_ROUNDS: usize = 3;

const CONTEXT: u32 = 8192;
const THINKING_CONTEXT: u32 = 16384;
const THINKING_BUDGET: usize = 6144;
const BATCH: usize = 512;
const MOST_INPUT_CHARS: usize = 12000;

const STRING: &str = r#"string ::= "\"" ( [^"\\\x7F\x00-\x1F] | "\\" ( ["\\/bfnrt] | "u" [0-9a-fA-F]{4} ) )* "\""
ws ::= [ \t\n]{0,8}"#;

#[derive(Clone, Serialize)]
#[serde(tag = "state", rename_all = "camelCase")]
pub enum ModelStatus {
    Missing,
    Downloading { received: u64, total: u64 },
    Ready,
    Failed { error: String },
}

#[derive(Clone, Serialize, Deserialize)]
pub struct Draft {
    front: String,
    back: String,
    #[serde(default)]
    quote: String,
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
struct PageDrafted {
    path: String,
    hash: String,
    page: usize,
    pages: usize,
    cards: Vec<Draft>,
    error: Option<String>,
    done: bool,
}

struct Engine {
    id: &'static str,
    model: LlamaModel,
}

static SELECTED: Mutex<usize> = Mutex::new(0);
static STATUSES: Mutex<[Option<ModelStatus>; 3]> = Mutex::new([None, None, None]);
static MODEL_DIR: OnceLock<PathBuf> = OnceLock::new();
static ENGINE: Mutex<Option<Engine>> = Mutex::new(None);
static BACKEND: OnceLock<Result<LlamaBackend, String>> = OnceLock::new();
static CANCEL: AtomicBool = AtomicBool::new(false);

fn text<E: std::fmt::Display>(error: E) -> String {
    error.to_string()
}

fn model_dir(app: &AppHandle) -> Result<PathBuf, String> {
    Ok(app.path().app_data_dir().map_err(text)?.join("models"))
}

fn selected() -> usize {
    *SELECTED.lock().unwrap_or_else(|e| e.into_inner())
}

fn status_of(index: usize) -> ModelStatus {
    let known = STATUSES.lock().unwrap_or_else(|e| e.into_inner())[index].clone();
    known.unwrap_or_else(|| {
        let present = MODEL_DIR
            .get()
            .is_some_and(|dir| dir.join(MODELS[index].file).is_file());
        if present {
            ModelStatus::Ready
        } else {
            ModelStatus::Missing
        }
    })
}

fn set_status(app: &AppHandle, index: usize, status: ModelStatus) {
    STATUSES.lock().unwrap_or_else(|e| e.into_inner())[index] = Some(status.clone());
    if index == selected() {
        let _ = app.emit("ai-model", status);
    }
}

pub fn setup(app: &AppHandle) {
    if let Ok(dir) = model_dir(app) {
        let _ = MODEL_DIR.set(dir);
    }
}

fn start_download(app: AppHandle, index: usize) {
    {
        let mut statuses = STATUSES.lock().unwrap_or_else(|e| e.into_inner());
        if matches!(statuses[index], Some(ModelStatus::Downloading { .. })) {
            return;
        }
        statuses[index] = Some(ModelStatus::Downloading {
            received: 0,
            total: 0,
        });
    }
    let _ = app.emit("ai-model", status_of(selected()));
    std::thread::spawn(move || {
        let status = match download(&app, index) {
            Ok(()) => ModelStatus::Ready,
            Err(error) => ModelStatus::Failed { error },
        };
        set_status(&app, index, status);
    });
}

fn download(app: &AppHandle, index: usize) -> Result<(), String> {
    let spec = &MODELS[index];
    let dir = model_dir(app)?;
    fs::create_dir_all(&dir).map_err(text)?;
    let part = dir.join(format!("{}.part", spec.file));
    let mut have = fs::metadata(&part).map(|m| m.len()).unwrap_or(0);
    let mut hasher = Sha256::new();
    if have > 0 {
        let mut existing = File::open(&part).map_err(text)?;
        let mut buffer = vec![0u8; 1 << 20];
        loop {
            let n = existing.read(&mut buffer).map_err(text)?;
            if n == 0 {
                break;
            }
            hasher.update(&buffer[..n]);
        }
    }
    let mut request = ureq::get(spec.url);
    if have > 0 {
        request = request.header("Range", format!("bytes={have}-"));
    }
    let response = request.call().map_err(text)?;
    if have > 0 && response.status() != 206 {
        have = 0;
        hasher = Sha256::new();
        File::create(&part).map_err(text)?;
    }
    let length = response
        .headers()
        .get("content-length")
        .and_then(|value| value.to_str().ok())
        .and_then(|value| value.parse::<u64>().ok())
        .unwrap_or(0);
    let total = have + length;
    if let Some(free) = free_bytes(&dir) {
        if free < length + SPARE_BYTES {
            return Err(format!(
                "The AI model needs {:.1} GB of free disk space; there's {:.1} GB.",
                (length + SPARE_BYTES) as f64 / 1e9,
                free as f64 / 1e9
            ));
        }
    }
    let mut file = OpenOptions::new()
        .create(true)
        .append(true)
        .open(&part)
        .map_err(text)?;
    let mut reader = response.into_body().into_reader();
    let mut buffer = vec![0u8; 1 << 20];
    let mut received = have;
    let mut reported = 0;
    loop {
        let n = reader.read(&mut buffer).map_err(text)?;
        if n == 0 {
            break;
        }
        file.write_all(&buffer[..n]).map_err(text)?;
        hasher.update(&buffer[..n]);
        received += n as u64;
        if received - reported >= 16 << 20 {
            reported = received;
            set_status(app, index, ModelStatus::Downloading { received, total });
        }
    }
    file.flush().map_err(text)?;
    let digest = format!("{:x}", hasher.finalize());
    if digest != spec.sha256 {
        let _ = fs::remove_file(&part);
        return Err("The download was damaged; try again.".into());
    }
    fs::rename(&part, dir.join(spec.file)).map_err(text)
}

#[cfg(unix)]
fn free_bytes(dir: &std::path::Path) -> Option<u64> {
    use std::os::unix::ffi::OsStrExt;
    let path = std::ffi::CString::new(dir.as_os_str().as_bytes()).ok()?;
    let mut stats: libc::statvfs = unsafe { std::mem::zeroed() };
    if unsafe { libc::statvfs(path.as_ptr(), &mut stats) } != 0 {
        return None;
    }
    Some(stats.f_bavail as u64 * stats.f_frsize as u64)
}

#[cfg(not(unix))]
fn free_bytes(_dir: &std::path::Path) -> Option<u64> {
    None
}

#[tauri::command]
pub fn ai_status() -> ModelStatus {
    status_of(selected())
}

#[tauri::command]
pub fn ai_download(app: AppHandle) {
    let index = selected();
    if !matches!(status_of(index), ModelStatus::Ready) {
        start_download(app, index);
    }
}

#[tauri::command]
pub fn ai_select(app: AppHandle, model: String) {
    let index = MODELS.iter().position(|spec| spec.id == model).unwrap_or(0);
    *SELECTED.lock().unwrap_or_else(|e| e.into_inner()) = index;
    match status_of(index) {
        ModelStatus::Missing | ModelStatus::Failed { .. } => start_download(app, index),
        status => {
            let _ = app.emit("ai-model", status);
        }
    }
}

pub fn unload() {
    CANCEL.store(true, Ordering::SeqCst);
    ENGINE.lock().unwrap_or_else(|e| e.into_inner()).take();
}

#[tauri::command]
pub fn ai_cancel() {
    CANCEL.store(true, Ordering::SeqCst);
}

fn backend() -> Result<&'static LlamaBackend, String> {
    BACKEND
        .get_or_init(|| {
            let mut backend = LlamaBackend::init().map_err(text)?;
            backend.void_logs();
            Ok(backend)
        })
        .as_ref()
        .map_err(Clone::clone)
}

fn cards_grammar(quoted: bool) -> String {
    let quote = if quoted {
        r#" "," ws "\"quote\"" ws ":" ws string"#
    } else {
        ""
    };
    format!(
        r#"root ::= "[" ws ( card ( "," ws card )* )? ws "]"
card ::= "{{" ws "\"front\"" ws ":" ws string "," ws "\"back\"" ws ":" ws string{quote} ws "}}" ws
{STRING}"#
    )
}

fn clip(input: &str) -> String {
    input.chars().take(MOST_INPUT_CHARS).collect()
}

fn generate(user: &str, grammar: &str, on_card: &mut dyn FnMut(Draft)) -> Result<(), String> {
    let index = selected();
    if !matches!(status_of(index), ModelStatus::Ready) {
        return Err("The AI model hasn't finished downloading yet.".into());
    }
    let spec = &MODELS[index];
    let backend = backend()?;
    let mut engine = ENGINE.lock().unwrap_or_else(|e| e.into_inner());
    if engine.as_ref().map(|loaded| loaded.id) != Some(spec.id) {
        engine.take();
        let path = MODEL_DIR.get().ok_or("No model folder")?.join(spec.file);
        let params = LlamaModelParams::default().with_n_gpu_layers(999);
        let model = LlamaModel::load_from_file(backend, path, &params).map_err(text)?;
        *engine = Some(Engine { id: spec.id, model });
    }
    let model = &engine.as_ref().ok_or("No model")?.model;
    let template = model.chat_template(None).map_err(text)?;
    let messages = [
        LlamaChatMessage::new("system".into(), SYSTEM.into()).map_err(text)?,
        LlamaChatMessage::new("user".into(), user.into()).map_err(text)?,
    ];
    let mut prompt = model
        .apply_chat_template(&template, &messages, true)
        .map_err(text)?;
    if spec.thinks && !prompt.trim_end().ends_with("<think>") {
        prompt.push_str("<think>\n");
    }
    let size = if spec.thinks {
        THINKING_CONTEXT
    } else {
        CONTEXT
    } as usize;
    let vocab = model.vocab();
    let tokens = vocab.tokenize(prompt.as_bytes(), false, true);
    if tokens.len() + 256 >= size {
        return Err("That's too long to draft from at once.".into());
    }
    let params = LlamaContextParams::default()
        .with_n_ctx(NonZeroU32::new(size as u32))
        .with_n_batch(BATCH as u32);
    let mut context = model.new_context(backend, params).map_err(text)?;
    let mut batch = LlamaBatch::new(BATCH, 1);
    let mut at = 0;
    let mut feed = |context: &mut llama_cpp_2::context::LlamaContext,
                    tokens: &[llama_cpp_2::token::LlamaToken],
                    at: &mut usize|
     -> Result<(), String> {
        for chunk in tokens.chunks(BATCH) {
            batch.clear();
            for (offset, token) in chunk.iter().enumerate() {
                batch
                    .add(
                        *token,
                        (*at + offset) as i32,
                        &[0],
                        offset == chunk.len() - 1,
                    )
                    .map_err(text)?;
            }
            context.decode(&mut batch).map_err(text)?;
            *at += chunk.len();
        }
        Ok(())
    };
    feed(&mut context, &tokens, &mut at)?;
    let constrained = || -> Result<LlamaSampler, String> {
        Ok(LlamaSampler::chain_simple([
            LlamaSampler::grammar(model, grammar, "root").map_err(text)?,
            LlamaSampler::top_k(40),
            LlamaSampler::top_p(0.9, 1),
            LlamaSampler::temp(0.4),
            LlamaSampler::dist(rand_seed()),
        ]))
    };
    let mut thinking = spec.thinks;
    let mut thought = 0;
    let mut sampler = if thinking {
        LlamaSampler::chain_simple([
            LlamaSampler::top_k(20),
            LlamaSampler::top_p(0.95, 1),
            LlamaSampler::temp(0.6),
            LlamaSampler::dist(rand_seed()),
        ])
    } else {
        constrained()?
    };
    let mut out = Vec::new();
    let mut objects = Objects::default();
    while at < size {
        if CANCEL.load(Ordering::SeqCst) {
            return Err("Stopped.".into());
        }
        let token = sampler.sample(&context, -1);
        if thinking {
            let piece = vocab.token_to_piece(token, true, None);
            thought += 1;
            feed(&mut context, &[token], &mut at)?;
            let closed = String::from_utf8_lossy(&piece).contains("</think>");
            if closed || thought >= THINKING_BUDGET || vocab.is_eog(token) {
                if !closed {
                    let close = vocab.tokenize(b"\n</think>\n\n", false, true);
                    feed(&mut context, &close, &mut at)?;
                }
                thinking = false;
                sampler = constrained()?;
            }
            continue;
        }
        if vocab.is_eog(token) {
            break;
        }
        out.extend(vocab.token_to_piece(token, false, None));
        for card in objects.scan(&out) {
            on_card(card);
        }
        feed(&mut context, &[token], &mut at)?;
    }
    Ok(())
}

#[derive(Default)]
struct Objects {
    scanned: usize,
    depth: usize,
    start: usize,
    in_string: bool,
    escaped: bool,
}

impl Objects {
    fn scan(&mut self, out: &[u8]) -> Vec<Draft> {
        let mut found = Vec::new();
        for (index, byte) in out.iter().enumerate().skip(self.scanned) {
            if self.in_string {
                if self.escaped {
                    self.escaped = false;
                } else if *byte == b'\\' {
                    self.escaped = true;
                } else if *byte == b'"' {
                    self.in_string = false;
                }
                continue;
            }
            match byte {
                b'"' => self.in_string = true,
                b'{' => {
                    if self.depth == 0 {
                        self.start = index;
                    }
                    self.depth += 1;
                }
                b'}' if self.depth > 0 => {
                    self.depth -= 1;
                    if self.depth == 0 {
                        if let Ok(card) = serde_json::from_slice(&out[self.start..=index]) {
                            found.push(card);
                        }
                    }
                }
                _ => {}
            }
        }
        self.scanned = out.len();
        found
    }
}

fn rand_seed() -> u32 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.subsec_nanos())
        .unwrap_or(0)
}

fn compile_error(source: &str, preamble: &str) -> Option<String> {
    crate::typst_renderer::render_as_svg(
        source,
        crate::typst_renderer::RenderOptions {
            preamble,
            ..Default::default()
        },
    )
    .err()
}

fn card_errors(card: &Draft, preamble: &str) -> Option<String> {
    let errors: Vec<String> = [("Front", &card.front), ("Back", &card.back)]
        .into_iter()
        .filter_map(|(side, source)| {
            compile_error(source, preamble).map(|error| format!("{side}: {error}"))
        })
        .collect();
    (!errors.is_empty()).then(|| errors.join("\n"))
}

fn drafts(
    user: &str,
    quoted: bool,
    preamble: &str,
    emit: &mut dyn FnMut(Draft),
) -> Result<(), String> {
    let grammar = cards_grammar(quoted);
    let mut broken: Vec<(Draft, String)> = Vec::new();
    generate(
        user,
        &grammar,
        &mut |card| match card_errors(&card, preamble) {
            None => emit(card),
            Some(error) => broken.push((card, error)),
        },
    )?;
    for _ in 0..FIX_ROUNDS {
        if broken.is_empty() {
            break;
        }
        let listing = broken
            .iter()
            .enumerate()
            .map(|(n, (card, error))| {
                let quote = if quoted {
                    format!("\nQuote: {}", card.quote)
                } else {
                    String::new()
                };
                format!(
                    "Card {}\nFront: {}\nBack: {}{quote}\nErrors: {error}",
                    n + 1,
                    card.front,
                    card.back
                )
            })
            .collect::<Vec<_>>()
            .join("\n\n");
        let mut still: Vec<(Draft, String)> = Vec::new();
        let mut answered = 0;
        let fixing = generate(&FIX.replace("{cards}", &listing), &grammar, &mut |card| {
            answered += 1;
            match card_errors(&card, preamble) {
                None => emit(card),
                Some(error) => still.push((card, error)),
            }
        });
        if CANCEL.load(Ordering::SeqCst) {
            return fixing;
        }
        still.extend(broken.into_iter().skip(answered));
        broken = still;
        if fixing.is_err() {
            break;
        }
    }
    for (card, _) in broken {
        emit(card);
    }
    Ok(())
}

async fn blocking<T: Send + 'static>(
    job: impl FnOnce() -> Result<T, String> + Send + 'static,
) -> Result<T, String> {
    CANCEL.store(false, Ordering::SeqCst);
    tauri::async_runtime::spawn_blocking(job)
        .await
        .map_err(text)?
}

#[tauri::command]
pub async fn ai_draft(app: AppHandle, text: String, preamble: String) -> Result<(), String> {
    blocking(move || {
        drafts(
            &DRAFT.replace("{text}", &clip(&text)),
            false,
            &preamble,
            &mut |card| {
                let _ = app.emit("ai-card", card);
            },
        )
    })
    .await
}

#[tauri::command]
pub async fn ai_split(
    app: AppHandle,
    front: String,
    back: String,
    preamble: String,
) -> Result<(), String> {
    blocking(move || {
        drafts(
            &SPLIT
                .replace("{front}", &clip(&front))
                .replace("{back}", &clip(&back)),
            false,
            &preamble,
            &mut |card| {
                let _ = app.emit("ai-card", card);
            },
        )
    })
    .await
}

fn file_hash(path: &str) -> String {
    fs::read(path)
        .map(|bytes| format!("{:x}", Sha256::digest(bytes)))
        .unwrap_or_default()
}

#[tauri::command]
pub fn ai_pdf(app: AppHandle, path: String, preamble: String) {
    CANCEL.store(false, Ordering::SeqCst);
    std::thread::spawn(move || {
        let hash = file_hash(&path);
        let report = |page: usize, pages: usize, cards: Vec<Draft>, error: Option<String>, done| {
            let _ = app.emit(
                "ai-pdf",
                PageDrafted {
                    path: path.clone(),
                    hash: hash.clone(),
                    page,
                    pages,
                    cards,
                    error,
                    done,
                },
            );
        };
        let read = std::panic::catch_unwind(|| pdf_extract::extract_text_by_pages(&path));
        let pages = match read {
            Ok(Ok(pages)) => pages,
            Ok(Err(error)) => return report(0, 0, vec![], Some(error.to_string()), true),
            Err(_) => {
                return report(
                    0,
                    0,
                    vec![],
                    Some("This PDF couldn't be read.".into()),
                    true,
                )
            }
        };
        let title = std::path::Path::new(&path)
            .file_stem()
            .map(|stem| stem.to_string_lossy().into_owned())
            .unwrap_or_default();
        let count = pages.len();
        for (index, page) in pages.iter().enumerate() {
            if CANCEL.load(Ordering::SeqCst) {
                return report(index, count, vec![], None, true);
            }
            if page.trim().chars().count() < 200 {
                report(index + 1, count, vec![], None, false);
                continue;
            }
            let user = PAGE
                .replace("{page}", &(index + 1).to_string())
                .replace("{title}", &title)
                .replace("{text}", &clip(page));
            let drafted = drafts(&user, true, &preamble, &mut |card| {
                report(index + 1, count, vec![card], None, false)
            });
            match drafted {
                Ok(()) => report(index + 1, count, vec![], None, false),
                Err(error) if CANCEL.load(Ordering::SeqCst) => {
                    return report(index, count, vec![], Some(error), true)
                }
                Err(error) => report(index + 1, count, vec![], Some(error), false),
            }
        }
        report(count, count, vec![], None, true);
    });
}

#[tauri::command(async)]
pub fn read_dropped_image(path: String) -> Result<String, String> {
    use base64::Engine;
    let lower = path.to_lowercase();
    let image = [
        ".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".tif", ".tiff", ".heic",
    ]
    .iter()
    .any(|extension| lower.ends_with(extension));
    if !image {
        return Err("Not an image".into());
    }
    let bytes = fs::read(&path).map_err(text)?;
    Ok(base64::engine::general_purpose::STANDARD.encode(bytes))
}
