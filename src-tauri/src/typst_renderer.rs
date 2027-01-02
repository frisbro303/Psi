use std::collections::HashMap;
use std::sync::OnceLock;

use typst::diag::{FileError, FileResult};
use typst::foundations::{Bytes, Datetime, Duration};
use typst::layout::{Abs, Frame, FrameItem, Point, Rect, Size, Transform};
use typst::syntax::{FileId, RootedPath, Source, VirtualPath, VirtualRoot};
use typst::text::{Font, FontBook};
use typst::utils::LazyHash;
use typst::{Library, LibraryExt, World};
use typst_kit::fonts::FontStore;

struct FontEnv {
    library: LazyHash<Library>,
    book: LazyHash<FontBook>,
    fonts: FontStore,
}

fn font_env() -> &'static FontEnv {
    static ENV: OnceLock<FontEnv> = OnceLock::new();
    ENV.get_or_init(|| {
        let mut fonts = FontStore::new();
        fonts.extend(typst_kit::fonts::embedded());
        let book = LazyHash::new(fonts.book().clone().into_inner());
        FontEnv {
            library: LazyHash::new(Library::default()),
            book,
            fonts,
        }
    })
}

struct SimpleWorld {
    env: &'static FontEnv,
    source: Source,
    attachments: HashMap<FileId, Bytes>,
}

impl SimpleWorld {
    fn new(text: &str, attachments: &[(String, Vec<u8>)]) -> Self {
        let attachments = attachments
            .iter()
            .filter_map(|(path, bytes)| {
                let vpath = VirtualPath::new(path).ok()?;
                let id = RootedPath::new(VirtualRoot::Project, vpath).intern();
                Some((id, Bytes::new(bytes.clone())))
            })
            .collect();
        Self {
            env: font_env(),
            source: Source::detached(text),
            attachments,
        }
    }
}

impl World for SimpleWorld {
    fn library(&self) -> &LazyHash<Library> {
        &self.env.library
    }

    fn book(&self) -> &LazyHash<FontBook> {
        &self.env.book
    }

    fn main(&self) -> FileId {
        self.source.id()
    }

    fn source(&self, id: FileId) -> FileResult<Source> {
        if id == self.source.id() {
            Ok(self.source.clone())
        } else if let VirtualRoot::Package(spec) = id.root() {
            crate::packages::source(id, spec)
        } else {
            Err(FileError::NotFound(id.vpath().get_without_slash().into()))
        }
    }

    fn file(&self, id: FileId) -> FileResult<Bytes> {
        if let VirtualRoot::Package(spec) = id.root() {
            return crate::packages::file(spec, id.vpath());
        }
        self.attachments
            .get(&id)
            .cloned()
            .ok_or_else(|| FileError::NotFound(id.vpath().get_without_slash().into()))
    }

    fn font(&self, index: usize) -> Option<Font> {
        self.env.fonts.font(index)
    }

    fn today(&self, _offset: Option<Duration>) -> Option<Datetime> {
        None
    }
}

pub const DEFAULT_WIDTH_PT: f64 = 340.157480315;
const MIN_WIDTH_PT: f64 = 100.0;
const MAX_WIDTH_PT: f64 = 900.0;

pub const DEFAULT_TEXT_SIZE_PT: f64 = 14.0;
const MIN_TEXT_SIZE_PT: f64 = 8.0;
const MAX_TEXT_SIZE_PT: f64 = 32.0;

fn sanitize_ink(ink: &str) -> &str {
    let hex = ink.strip_prefix('#').unwrap_or(ink);
    let valid = (hex.len() == 3 || hex.len() == 6) && hex.bytes().all(|b| b.is_ascii_hexdigit());
    if valid {
        ink
    } else {
        "#000000"
    }
}

fn is_light(ink: &str) -> bool {
    let hex = ink.strip_prefix('#').unwrap_or(ink);
    let digits: Vec<u32> = hex.chars().filter_map(|c| c.to_digit(16)).collect();
    let channel = |i: usize| match digits.len() {
        3 => digits[i] * 17,
        6 => digits[2 * i] * 16 + digits[2 * i + 1],
        _ => 0,
    };
    channel(0) * 299 + channel(1) * 587 + channel(2) * 114 > 128_000
}

fn psi_theme(ink: &str) -> String {
    let (muted, accent, danger, warning, success, border, background, surface) = if ink
        .eq_ignore_ascii_case("#6b2145")
    {
        (
            "#a0637f", "#e0457b", "#c62858", "#d9822b", "#2f9e6e", "#f6c6d8", "#fff0f5", "#ffe4ee",
        )
    } else if is_light(ink) {
        (
            "#9aa0a8", "#5b7cfa", "#f87171", "#f59e0b", "#22c55e", "#34363a", "#1e1f22", "#202225",
        )
    } else {
        (
            "#6b7280", "#3b5bfd", "#dc2626", "#d97706", "#16a34a", "#e5e7eb", "#ffffff", "#f7f7f8",
        )
    };
    let c = |hex: &str| format!("rgb(\"{hex}\")");
    format!(
        "#let psi-theme = (foreground: {}, muted: {}, dim: {}, accent: {}, danger: {}, warning: {}, success: {}, link: {}, border: {}, background: {}, surface: {}, user: {}, pending: {}, passed: {}, failed: {})\n",
        c(ink), c(muted), c(muted), c(accent), c(danger), c(warning), c(success), c(accent), c(border), c(background), c(surface), c(accent), c(muted), c(success), c(danger)
    )
}

const TOP_MARGIN_CM: f64 = 0.1;

fn card_preamble(width_pt: f64, text_size_pt: f64, ink: &str) -> String {
    let width_pt = if width_pt.is_finite() {
        width_pt.clamp(MIN_WIDTH_PT, MAX_WIDTH_PT)
    } else {
        DEFAULT_WIDTH_PT
    };
    let text_size_pt = if text_size_pt.is_finite() {
        text_size_pt.clamp(MIN_TEXT_SIZE_PT, MAX_TEXT_SIZE_PT)
    } else {
        DEFAULT_TEXT_SIZE_PT
    };
    let ink = sanitize_ink(ink);
    format!(
        "#set page(width: {width_pt}pt, height: auto, margin: (rest: {TOP_MARGIN_CM}cm, bottom: 0.4cm), fill: none)\n#set text(size: {text_size_pt}pt, fill: rgb(\"{ink}\"))\n{}",
        psi_theme(ink)
    )
}

pub struct RenderOptions<'a> {
    pub width_pt: f64,
    pub text_size_pt: f64,
    pub preamble: &'a str,
    pub attachments: &'a [(String, Vec<u8>)],
    pub ink: &'a str,
}

impl Default for RenderOptions<'_> {
    fn default() -> Self {
        Self {
            width_pt: DEFAULT_WIDTH_PT,
            text_size_pt: DEFAULT_TEXT_SIZE_PT,
            preamble: "",
            attachments: &[],
            ink: "black",
        }
    }
}

pub fn render_as_svg(text: &str, options: RenderOptions) -> Result<String, String> {
    let source = format!(
        "{}{}\n{text}",
        card_preamble(options.width_pt, options.text_size_pt, options.ink),
        options.preamble
    );
    let world = SimpleWorld::new(&source, options.attachments);

    let warned = typst::compile::<typst_layout::PagedDocument>(&world);
    let document = warned.output.map_err(|errors| {
        errors
            .iter()
            .map(|e| e.message.to_string())
            .collect::<Vec<_>>()
            .join("; ")
    })?;

    let mut page = document
        .pages()
        .first()
        .ok_or_else(|| "document has no pages".to_string())?
        .clone();
    fit_top_overflow(&mut page.frame);
    Ok(typst_svg::svg(&page, &typst_svg::SvgOptions::default()))
}

#[tauri::command(async)]
pub fn render_typst(
    raw_typst: String,
    ink: String,
    preamble: String,
    images: Vec<(String, String)>,
    width_pt: f64,
    text_size_pt: f64,
) -> (u32, String) {
    use base64::Engine;

    let attachments: Vec<(String, Vec<u8>)> = images
        .into_iter()
        .filter_map(|(name, data)| {
            base64::engine::general_purpose::STANDARD
                .decode(data)
                .ok()
                .map(|bytes| (name, bytes))
        })
        .collect();

    match render_as_svg(
        &raw_typst,
        RenderOptions {
            ink: &ink,
            preamble: &preamble,
            attachments: &attachments,
            width_pt,
            text_size_pt,
        },
    ) {
        Ok(svg) => (0, svg),
        Err(err) => (1, err),
    }
}

/// Typst sizes lines by the text's `top-edge` metric, not by actual ink, so
/// tall inline math (e.g. `limits(=)^"a.e."`) on the first line can reach
/// above the page and get clipped by the SVG viewBox. If any ink sits above
/// the page, shift the content down (restoring the top margin) and grow the
/// page to fit. Ordinary ascenders only dip into the margin, so they're left be.
fn fit_top_overflow(frame: &mut Frame) {
    let Some(top) = ink_top(frame, Transform::identity()) else {
        return;
    };
    if top < Abs::zero() {
        let shift = Abs::cm(TOP_MARGIN_CM) - top;
        frame.translate(Point::with_y(shift));
        let size = frame.size();
        frame.set_size(Size::new(size.x, size.y + shift));
    }
}

/// The smallest y coordinate of any ink in `frame`, in page coordinates.
fn ink_top(frame: &Frame, ts: Transform) -> Option<Abs> {
    let at = |ts: Transform, pos: Point| ts.pre_concat(Transform::translate(pos.x, pos.y));
    let rect_top = |ts: Transform, rect: Rect| {
        [
            rect.min,
            rect.max,
            Point::new(rect.min.x, rect.max.y),
            Point::new(rect.max.x, rect.min.y),
        ]
        .into_iter()
        .map(|p| p.transform(ts).y)
        .reduce(Abs::min)
    };
    frame
        .items()
        .filter_map(|(pos, item)| match item {
            FrameItem::Group(group) => {
                ink_top(&group.frame, at(ts, *pos).pre_concat(group.transform))
            }
            FrameItem::Text(text) => rect_top(at(ts, *pos), text.bbox()),
            FrameItem::Shape(shape, _) => rect_top(at(ts, *pos), shape.bbox(true)),
            FrameItem::Image(_, size, _) => {
                rect_top(at(ts, *pos), Rect::from_pos_size(Point::zero(), *size))
            }
            FrameItem::Link(..) | FrameItem::Tag(_) => None,
        })
        .reduce(Abs::min)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn svg_height(svg: &str) -> f64 {
        let rest = &svg[svg.find("viewBox=\"").unwrap() + 9..];
        rest[..rest.find('"').unwrap()]
            .split(' ')
            .nth(3)
            .unwrap()
            .parse()
            .unwrap()
    }

    #[test]
    fn tall_inline_math_on_first_line_is_not_clipped() {
        let plain = render_as_svg("$x = y$", RenderOptions::default()).unwrap();
        let tall =
            render_as_svg("$x limits(=)^(mu\"-a.e.\") y$", RenderOptions::default()).unwrap();
        assert!(svg_height(&tall) > svg_height(&plain) + 3.0);
    }

    #[test]
    fn ordinary_ascenders_do_not_grow_the_page() {
        let x = render_as_svg("x", RenderOptions::default()).unwrap();
        let hello = render_as_svg("Hello", RenderOptions::default()).unwrap();
        assert_eq!(svg_height(&x), svg_height(&hello));
    }
}
