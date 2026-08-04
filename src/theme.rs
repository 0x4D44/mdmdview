// Theme colors module for application-wide theme support.
//
// Provides a centralized color palette (`ThemeColors`) holding every color that has to
// change when the user picks a different theme, replacing hardcoded Color32 values that
// were previously scattered across the renderer files.
//
// Key components:
//   - `ThemeColors`            — the 19-field palette, one value per theme-critical element.
//   - `ThemeColors::for_theme` — palette lookup for a `Theme` variant (the pure, testable entry).
//   - `ThemeColors::from_ui`   — palette lookup during rendering, reading the active theme
//                                out of the egui `Context` so render code does not have to
//                                thread a `Theme` parameter through every call site.
//   - `apply_theme_visuals`    — pushes a `Theme` into egui's `Style` and records it in the
//                                `Context` for `from_ui` to find.
//
// mdmdview ships its own hand-tuned DARK and LIGHT palettes. The four Catppuccin variants
// are derived from the `catppuccin-egui` crate: that crate styles the egui widgets, and its
// 26 named colors are mapped onto the fields here by `ThemeColors::from_catppuccin`, so a
// new Catppuccin-family theme costs one match arm instead of 19 hand-picked colors.
//
// Fits into the application as the single source of truth for color: `app.rs` applies the
// saved theme at startup and on every switch, and `markdown_renderer.rs`,
// `mermaid_renderer.rs` and `diagram_common.rs` read their colors from here.

use crate::window_state::Theme;
use egui::Color32;

/// egui `Context` memory key under which the active theme is stored.
///
/// `apply_theme_visuals` writes it; `ThemeColors::from_ui` reads it. Using the Context
/// rather than a process global keeps the value scoped to one UI, which matters because
/// the test suite builds many short-lived contexts.
fn active_theme_id() -> egui::Id {
    egui::Id::new("mdmdview_active_theme")
}

/// Centralized color palette for theme-critical UI elements.
///
/// Rendering code calls `ThemeColors::from_ui(ui)` to get the active palette; code that
/// already knows which theme it wants calls `ThemeColors::for_theme(theme)`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ThemeColors {
    // Links
    pub link: Color32,
    pub link_internal: Color32,
    // Code blocks
    pub code_bg: Color32,
    pub code_border: Color32,
    pub code_label: Color32,
    pub code_fallback_text: Color32,
    // Inline code
    pub inline_code_bg: Color32,
    pub inline_code_fg: Color32,
    // Blockquotes
    pub blockquote_bg: Color32,
    pub blockquote_border: Color32,
    pub blockquote_text: Color32,
    pub blockquote_bar: Color32,
    // Info/error boxes (mermaid)
    pub box_bg: Color32,
    pub box_border: Color32,
    pub box_title: Color32,
    pub box_body: Color32,
    // Status bar accents
    pub status_loading: Color32,
    pub status_queue: Color32,
    pub status_hint: Color32,
}

impl ThemeColors {
    /// Dark palette — matches the values that were originally hardcoded throughout the codebase.
    pub const DARK: Self = Self {
        link: Color32::from_rgb(120, 190, 255),
        link_internal: Color32::from_rgb(135, 206, 250), // Color32::LIGHT_BLUE
        code_bg: Color32::from_rgb(30, 30, 30),
        code_border: Color32::from_rgb(60, 60, 60),
        code_label: Color32::from_rgb(140, 140, 140),
        code_fallback_text: Color32::from_rgb(220, 220, 220),
        inline_code_bg: Color32::from_rgb(30, 30, 30),
        inline_code_fg: Color32::from_rgb(180, 255, 180),
        blockquote_bg: Color32::from_rgb(24, 24, 24),
        blockquote_border: Color32::from_rgb(40, 40, 40),
        blockquote_text: Color32::WHITE,
        blockquote_bar: Color32::from_rgb(255, 103, 25),
        box_bg: Color32::from_rgb(25, 25, 25),
        box_border: Color32::from_rgb(60, 60, 60),
        box_title: Color32::from_rgb(200, 160, 80),
        box_body: Color32::from_rgb(180, 180, 180),
        status_loading: Color32::from_rgb(120, 200, 255),
        status_queue: Color32::from_rgb(100, 150, 255),
        status_hint: Color32::GRAY,
    };

    /// Light palette — readable on white/light backgrounds.
    pub const LIGHT: Self = Self {
        link: Color32::from_rgb(0, 102, 204),
        link_internal: Color32::from_rgb(0, 80, 180),
        code_bg: Color32::from_rgb(245, 245, 245),
        code_border: Color32::from_rgb(210, 210, 210),
        code_label: Color32::from_rgb(120, 120, 120),
        code_fallback_text: Color32::from_rgb(50, 50, 50),
        inline_code_bg: Color32::WHITE,
        inline_code_fg: Color32::from_rgb(60, 80, 150),
        blockquote_bg: Color32::from_rgb(245, 245, 248),
        blockquote_border: Color32::from_rgb(215, 215, 220),
        blockquote_text: Color32::from_rgb(40, 40, 40),
        blockquote_bar: Color32::from_rgb(255, 103, 25),
        box_bg: Color32::from_rgb(245, 245, 245),
        box_border: Color32::from_rgb(200, 200, 200),
        box_title: Color32::from_rgb(160, 100, 20),
        box_body: Color32::from_rgb(80, 80, 80),
        status_loading: Color32::from_rgb(30, 120, 200),
        status_queue: Color32::from_rgb(30, 100, 200),
        status_hint: Color32::from_rgb(130, 130, 130),
    };

    /// Claude palette — warm paper background with a coral accent.
    pub const CLAUDE_LIGHT: Self = Self {
        link: Color32::from_rgb(193, 95, 60),
        link_internal: Color32::from_rgb(166, 83, 52),
        code_bg: Color32::from_rgb(240, 238, 230),
        code_border: Color32::from_rgb(227, 225, 217),
        code_label: Color32::from_rgb(140, 136, 124),
        code_fallback_text: Color32::from_rgb(40, 40, 38),
        inline_code_bg: Color32::from_rgb(240, 238, 230),
        inline_code_fg: Color32::from_rgb(150, 74, 44),
        blockquote_bg: Color32::from_rgb(245, 244, 238),
        blockquote_border: Color32::from_rgb(227, 225, 217),
        blockquote_text: Color32::from_rgb(61, 61, 58),
        blockquote_bar: Color32::from_rgb(217, 119, 87),
        box_bg: Color32::from_rgb(245, 244, 238),
        box_border: Color32::from_rgb(227, 225, 217),
        box_title: Color32::from_rgb(166, 83, 52),
        box_body: Color32::from_rgb(90, 88, 82),
        status_loading: Color32::from_rgb(193, 95, 60),
        status_queue: Color32::from_rgb(150, 120, 90),
        status_hint: Color32::from_rgb(140, 136, 124),
    };

    /// GitHub palette — the colors GitHub renders markdown with in light mode.
    pub const GITHUB_LIGHT: Self = Self {
        link: Color32::from_rgb(9, 105, 218),
        link_internal: Color32::from_rgb(5, 80, 174),
        code_bg: Color32::from_rgb(246, 248, 250),
        code_border: Color32::from_rgb(209, 217, 224),
        code_label: Color32::from_rgb(89, 99, 110),
        code_fallback_text: Color32::from_rgb(31, 35, 40),
        inline_code_bg: Color32::from_rgb(239, 241, 243),
        inline_code_fg: Color32::from_rgb(31, 35, 40),
        blockquote_bg: Color32::WHITE,
        blockquote_border: Color32::from_rgb(209, 217, 224),
        // GitHub renders blockquote text grey with a plain grey rule, not an accent bar.
        blockquote_text: Color32::from_rgb(89, 99, 110),
        blockquote_bar: Color32::from_rgb(209, 217, 224),
        box_bg: Color32::from_rgb(246, 248, 250),
        box_border: Color32::from_rgb(209, 217, 224),
        box_title: Color32::from_rgb(31, 35, 40),
        box_body: Color32::from_rgb(89, 99, 110),
        status_loading: Color32::from_rgb(9, 105, 218),
        status_queue: Color32::from_rgb(9, 105, 218),
        status_hint: Color32::from_rgb(89, 99, 110),
    };

    /// Claude dark palette — warm near-black rather than true black, same coral accent.
    pub const CLAUDE_DARK: Self = Self {
        link: Color32::from_rgb(217, 119, 87),
        link_internal: Color32::from_rgb(200, 140, 110),
        code_bg: Color32::from_rgb(31, 30, 29),
        code_border: Color32::from_rgb(62, 62, 59),
        code_label: Color32::from_rgb(140, 136, 124),
        code_fallback_text: Color32::from_rgb(232, 230, 225),
        inline_code_bg: Color32::from_rgb(48, 48, 46),
        inline_code_fg: Color32::from_rgb(224, 160, 130),
        blockquote_bg: Color32::from_rgb(48, 48, 46),
        blockquote_border: Color32::from_rgb(62, 62, 59),
        blockquote_text: Color32::from_rgb(232, 230, 225),
        blockquote_bar: Color32::from_rgb(217, 119, 87),
        box_bg: Color32::from_rgb(48, 48, 46),
        box_border: Color32::from_rgb(62, 62, 59),
        box_title: Color32::from_rgb(217, 119, 87),
        box_body: Color32::from_rgb(176, 172, 164),
        status_loading: Color32::from_rgb(217, 119, 87),
        status_queue: Color32::from_rgb(200, 150, 110),
        status_hint: Color32::from_rgb(140, 136, 124),
    };

    /// GitHub dark palette — GitHub's own dark markdown colors.
    pub const GITHUB_DARK: Self = Self {
        link: Color32::from_rgb(68, 147, 248),
        link_internal: Color32::from_rgb(49, 109, 190),
        code_bg: Color32::from_rgb(21, 27, 35),
        code_border: Color32::from_rgb(61, 68, 77),
        code_label: Color32::from_rgb(145, 152, 161),
        code_fallback_text: Color32::from_rgb(230, 237, 243),
        inline_code_bg: Color32::from_rgb(33, 38, 45),
        inline_code_fg: Color32::from_rgb(230, 237, 243),
        blockquote_bg: Color32::from_rgb(13, 17, 23),
        blockquote_border: Color32::from_rgb(61, 68, 77),
        blockquote_text: Color32::from_rgb(145, 152, 161),
        blockquote_bar: Color32::from_rgb(61, 68, 77),
        box_bg: Color32::from_rgb(21, 27, 35),
        box_border: Color32::from_rgb(61, 68, 77),
        box_title: Color32::from_rgb(230, 237, 243),
        box_body: Color32::from_rgb(145, 152, 161),
        status_loading: Color32::from_rgb(68, 147, 248),
        status_queue: Color32::from_rgb(68, 147, 248),
        status_hint: Color32::from_rgb(145, 152, 161),
    };

    /// Build a palette from one of the Catppuccin flavors.
    ///
    /// The mapping is deliberately written out field by field rather than generated, so it
    /// is obvious which Catppuccin color ends up where. It holds for all four flavors
    /// because Catppuccin gives every flavor the same 26 semantic slots — `base`/`mantle`/
    /// `crust` darkest to lightest surfaces, `text`/`subtext*`/`overlay*` decreasing text
    /// contrast, and named accents.
    pub fn from_catppuccin(t: catppuccin_egui::Theme) -> Self {
        Self {
            link: t.blue,
            link_internal: t.sapphire,
            code_bg: t.mantle,
            code_border: t.surface0,
            code_label: t.overlay1,
            code_fallback_text: t.text,
            inline_code_bg: t.surface0,
            inline_code_fg: t.green,
            blockquote_bg: t.mantle,
            blockquote_border: t.surface0,
            blockquote_text: t.text,
            blockquote_bar: t.peach,
            box_bg: t.mantle,
            box_border: t.surface1,
            box_title: t.yellow,
            box_body: t.subtext0,
            status_loading: t.sky,
            status_queue: t.lavender,
            status_hint: t.overlay0,
        }
    }

    /// Returns the palette for a specific theme.
    pub fn for_theme(theme: Theme) -> Self {
        match theme {
            Theme::Dark => Self::DARK,
            Theme::Light => Self::LIGHT,
            Theme::ClaudeLight => Self::CLAUDE_LIGHT,
            Theme::ClaudeDark => Self::CLAUDE_DARK,
            Theme::GitHubLight => Self::GITHUB_LIGHT,
            Theme::GitHubDark => Self::GITHUB_DARK,
            Theme::Latte => Self::from_catppuccin(catppuccin_egui::LATTE),
            Theme::Frappe => Self::from_catppuccin(catppuccin_egui::FRAPPE),
            Theme::Macchiato => Self::from_catppuccin(catppuccin_egui::MACCHIATO),
            Theme::Mocha => Self::from_catppuccin(catppuccin_egui::MOCHA),
        }
    }

    /// Returns the palette for the given dark/light mode.
    ///
    /// Kept for code and tests that only have the `visuals.dark_mode` bool to go on;
    /// it can never select a Catppuccin flavor. Prefer `from_ui` in render code.
    pub fn current(dark_mode: bool) -> Self {
        if dark_mode {
            Self::DARK
        } else {
            Self::LIGHT
        }
    }

    /// Returns the palette for the theme currently applied to this `Ui`'s context.
    ///
    /// Falls back to the dark/light bool when no theme has been applied yet, which is the
    /// case for the bare `Ui`s the unit tests build.
    pub fn from_ui(ui: &egui::Ui) -> Self {
        let stored = ui.ctx().data(|d| d.get_temp::<Theme>(active_theme_id()));
        match stored {
            Some(theme) => Self::for_theme(theme),
            None => Self::current(ui.visuals().dark_mode),
        }
    }

    /// Returns the syntect theme name used to highlight code blocks under this theme.
    ///
    /// All names are from syntect's `ThemeSet::load_defaults()`, so no theme files ship
    /// with the binary. The Catppuccin flavors have no syntect equivalent, so each is
    /// paired with the closest built-in by background lightness.
    pub fn syntect_theme(theme: Theme) -> &'static str {
        match theme {
            Theme::Dark => "base16-ocean.dark",
            Theme::Light => "InspiredGitHub",
            // InspiredGitHub is literally GitHub's own highlighting, so it is the right
            // pairing for both of the warm/plain light themes.
            Theme::ClaudeLight => "InspiredGitHub",
            Theme::GitHubLight => "InspiredGitHub",
            // Warm dark scheme for Claude, cooler blue-grey for GitHub, matching each
            // theme's own background temperature.
            Theme::ClaudeDark => "base16-eighties.dark",
            Theme::GitHubDark => "base16-ocean.dark",
            Theme::Latte => "InspiredGitHub",
            Theme::Frappe => "base16-ocean.dark",
            Theme::Macchiato => "base16-eighties.dark",
            Theme::Mocha => "base16-mocha.dark",
        }
    }
}

/// The surface and text colors an egui `Visuals` needs, for themes that are defined here
/// rather than supplied by a crate.
struct SurfaceColors {
    /// Window and panel background — the color the page reads as.
    background: Color32,
    /// Slightly offset background used for striped rows and faint fills.
    faint: Color32,
    /// Deepest background, used behind text edits and the raw view.
    extreme: Color32,
    /// Primary text color.
    text: Color32,
    /// Separators, frame outlines and widget borders.
    border: Color32,
    /// Hyperlink and selection color.
    accent: Color32,
}

/// Paint `surface` onto a style's visuals.
///
/// egui keeps text color per widget state rather than in one place, so each state is set
/// explicitly here. `override_text_color` is deliberately not used: it would also flatten
/// syntax highlighting and link colors.
fn apply_surface(style: &mut egui::Style, surface: SurfaceColors) {
    let visuals = &mut style.visuals;

    visuals.window_fill = surface.background;
    visuals.panel_fill = surface.background;
    visuals.faint_bg_color = surface.faint;
    visuals.extreme_bg_color = surface.extreme;
    visuals.hyperlink_color = surface.accent;

    visuals.widgets.noninteractive.bg_fill = surface.background;
    visuals.widgets.noninteractive.weak_bg_fill = surface.background;
    visuals.widgets.inactive.bg_fill = surface.faint;
    visuals.widgets.inactive.weak_bg_fill = surface.faint;
    visuals.widgets.hovered.bg_fill = surface.faint;
    visuals.widgets.hovered.weak_bg_fill = surface.faint;
    visuals.widgets.active.bg_fill = surface.faint;
    visuals.widgets.active.weak_bg_fill = surface.faint;

    visuals.widgets.noninteractive.fg_stroke.color = surface.text;
    visuals.widgets.inactive.fg_stroke.color = surface.text;
    visuals.widgets.hovered.fg_stroke.color = surface.text;
    visuals.widgets.active.fg_stroke.color = surface.text;

    visuals.widgets.noninteractive.bg_stroke.color = surface.border;
    visuals.widgets.inactive.bg_stroke.color = surface.border;
    visuals.widgets.hovered.bg_stroke.color = surface.border;
    visuals.widgets.active.bg_stroke.color = surface.border;
    visuals.window_stroke.color = surface.border;

    // Translucent so selected text stays readable through the highlight.
    visuals.selection.bg_fill = Color32::from_rgba_unmultiplied(
        surface.accent.r(),
        surface.accent.g(),
        surface.accent.b(),
        70,
    );
    visuals.selection.stroke.color = surface.text;
}

/// WCAG relative luminance of a color, 0.0 (black) to 1.0 (white).
fn relative_luminance(color: Color32) -> f32 {
    let channel = |value: u8| {
        let v = value as f32 / 255.0;
        if v <= 0.03928 {
            v / 12.92
        } else {
            ((v + 0.055) / 1.055).powf(2.4)
        }
    };
    0.2126 * channel(color.r()) + 0.7152 * channel(color.g()) + 0.0722 * channel(color.b())
}

/// WCAG contrast ratio between two colors, 1.0 (identical) to 21.0 (black on white).
fn contrast_ratio(a: Color32, b: Color32) -> f32 {
    let la = relative_luminance(a);
    let lb = relative_luminance(b);
    let (lighter, darker) = if la > lb { (la, lb) } else { (lb, la) };
    (lighter + 0.05) / (darker + 0.05)
}

/// Minimum contrast a background override must keep against the theme's text color before
/// the text is replaced. 4.5:1 is the WCAG AA threshold for body text.
const MIN_TEXT_CONTRAST: f32 = 4.5;

/// Text color forced onto a light background whose theme text would be unreadable.
const FORCED_DARK_TEXT: Color32 = Color32::from_rgb(24, 24, 24);
/// Text color forced onto a dark background whose theme text would be unreadable.
const FORCED_LIGHT_TEXT: Color32 = Color32::from_rgb(238, 238, 238);

/// Replace every widget-state text color in one go.
fn set_all_text_colors(style: &mut egui::Style, color: Color32) {
    let widgets = &mut style.visuals.widgets;
    widgets.noninteractive.fg_stroke.color = color;
    widgets.inactive.fg_stroke.color = color;
    widgets.hovered.fg_stroke.color = color;
    widgets.active.fg_stroke.color = color;
}

/// Apply a theme to egui's visuals and record it for `ThemeColors::from_ui`.
///
/// Clones the current style so the spacing/rounding set by `configure_egui_style()` is
/// preserved, then replaces only the visuals.
pub fn apply_theme_visuals(ctx: &egui::Context, theme: Theme, background: Option<[u8; 3]>) {
    // Record the selection first so any painting this frame already sees the new theme.
    ctx.data_mut(|d| d.insert_temp(active_theme_id(), theme));

    let mut style = (*ctx.style()).clone();

    // Start from egui's own dark or light base so every visuals field has a sane value,
    // then let the theme overwrite the parts it cares about.
    style.visuals = if theme.is_dark() {
        egui::Visuals::dark()
    } else {
        egui::Visuals::light()
    };

    match theme {
        Theme::Dark => {
            // mdmdview's signature true-black dark mode, for maximum contrast.
            style.visuals.window_fill = Color32::BLACK;
            style.visuals.panel_fill = Color32::BLACK;
            style.visuals.faint_bg_color = Color32::from_gray(20);
            style.visuals.extreme_bg_color = Color32::BLACK;
        }
        Theme::Light => {
            // egui's light visuals are used unchanged.
        }
        Theme::ClaudeLight => apply_surface(
            &mut style,
            SurfaceColors {
                background: Color32::from_rgb(250, 249, 245),
                faint: Color32::from_rgb(240, 238, 230),
                extreme: Color32::from_rgb(245, 244, 238),
                text: Color32::from_rgb(40, 40, 38),
                border: Color32::from_rgb(227, 225, 217),
                accent: Color32::from_rgb(217, 119, 87),
            },
        ),
        Theme::ClaudeDark => apply_surface(
            &mut style,
            SurfaceColors {
                background: Color32::from_rgb(38, 38, 36),
                faint: Color32::from_rgb(48, 48, 46),
                extreme: Color32::from_rgb(31, 30, 29),
                text: Color32::from_rgb(232, 230, 225),
                border: Color32::from_rgb(62, 62, 59),
                accent: Color32::from_rgb(217, 119, 87),
            },
        ),
        Theme::GitHubLight => apply_surface(
            &mut style,
            SurfaceColors {
                background: Color32::WHITE,
                faint: Color32::from_rgb(246, 248, 250),
                extreme: Color32::from_rgb(246, 248, 250),
                text: Color32::from_rgb(31, 35, 40),
                border: Color32::from_rgb(209, 217, 224),
                accent: Color32::from_rgb(9, 105, 218),
            },
        ),
        Theme::GitHubDark => apply_surface(
            &mut style,
            SurfaceColors {
                background: Color32::from_rgb(13, 17, 23),
                faint: Color32::from_rgb(21, 27, 35),
                extreme: Color32::from_rgb(21, 27, 35),
                text: Color32::from_rgb(230, 237, 243),
                border: Color32::from_rgb(61, 68, 77),
                accent: Color32::from_rgb(68, 147, 248),
            },
        ),
        Theme::Latte => catppuccin_egui::set_style_theme(&mut style, catppuccin_egui::LATTE),
        Theme::Frappe => catppuccin_egui::set_style_theme(&mut style, catppuccin_egui::FRAPPE),
        Theme::Macchiato => {
            catppuccin_egui::set_style_theme(&mut style, catppuccin_egui::MACCHIATO)
        }
        Theme::Mocha => catppuccin_egui::set_style_theme(&mut style, catppuccin_egui::MOCHA),
    }

    // A background override replaces the page color and nothing else — unless that would
    // leave the text unreadable, which is exactly what happens when a light background is
    // put under a dark theme. In that case the text color is replaced too; a setting that
    // makes the document unreadable is worse than one that bends its own rule.
    let mut effective_dark = theme.is_dark();
    if let Some(rgb) = background {
        let color = Color32::from_rgb(rgb[0], rgb[1], rgb[2]);
        style.visuals.window_fill = color;
        style.visuals.panel_fill = color;
        style.visuals.widgets.noninteractive.bg_fill = color;
        style.visuals.widgets.noninteractive.weak_bg_fill = color;

        effective_dark = relative_luminance(color) < 0.5;

        let themed_text = style.visuals.widgets.noninteractive.fg_stroke.color;
        if contrast_ratio(themed_text, color) < MIN_TEXT_CONTRAST {
            let readable = if effective_dark {
                FORCED_LIGHT_TEXT
            } else {
                FORCED_DARK_TEXT
            };
            set_all_text_colors(&mut style, readable);
            style.visuals.selection.stroke.color = readable;
        }
    }

    // Keep the bool in sync last: main.rs, the D2 renderer, the menu text color and several
    // tests branch on it, and catppuccin_egui does not necessarily set it. With an override
    // it follows the background actually on screen, not the theme's nominal darkness.
    style.visuals.dark_mode = effective_dark;

    ctx.set_style(style);
}

/// Apply dark or light visuals.
///
/// Thin wrapper kept for callers that only have a bool; it can only select the built-in
/// `Dark` and `Light` themes and never applies a background override.
pub fn apply_dark_mode_visuals(ctx: &egui::Context, dark: bool) {
    apply_theme_visuals(ctx, Theme::from_dark_mode(dark), None);
}

#[cfg(test)]
#[cfg_attr(coverage_nightly, coverage(off))]
mod tests {
    use super::*;

    #[test]
    fn test_current_returns_dark() {
        let tc = ThemeColors::current(true);
        assert_eq!(tc.link, ThemeColors::DARK.link);
        assert_eq!(tc.blockquote_text, ThemeColors::DARK.blockquote_text);
    }

    #[test]
    fn test_current_returns_light() {
        let tc = ThemeColors::current(false);
        assert_eq!(tc.link, ThemeColors::LIGHT.link);
        assert_eq!(tc.blockquote_text, ThemeColors::LIGHT.blockquote_text);
    }

    #[test]
    fn test_dark_palette_matches_hardcoded() {
        // Spot-check key DARK values match what was hardcoded in the codebase
        assert_eq!(ThemeColors::DARK.link, Color32::from_rgb(120, 190, 255));
        assert_eq!(
            ThemeColors::DARK.link_internal,
            Color32::from_rgb(135, 206, 250)
        );
        assert_eq!(
            ThemeColors::DARK.blockquote_bar,
            Color32::from_rgb(255, 103, 25)
        );
        assert_eq!(ThemeColors::DARK.blockquote_text, Color32::WHITE);
        assert_eq!(ThemeColors::DARK.code_bg, Color32::from_rgb(30, 30, 30));
    }

    #[test]
    fn test_light_palette_differs() {
        // Light link color must differ from dark link color
        assert_ne!(ThemeColors::LIGHT.link, ThemeColors::DARK.link);
        assert_ne!(
            ThemeColors::LIGHT.link_internal,
            ThemeColors::DARK.link_internal
        );
        assert_ne!(ThemeColors::LIGHT.code_bg, ThemeColors::DARK.code_bg);
        assert_ne!(
            ThemeColors::LIGHT.blockquote_text,
            ThemeColors::DARK.blockquote_text
        );
    }

    #[test]
    fn test_for_theme_matches_builtin_consts() {
        assert_eq!(ThemeColors::for_theme(Theme::Dark), ThemeColors::DARK);
        assert_eq!(ThemeColors::for_theme(Theme::Light), ThemeColors::LIGHT);
    }

    #[test]
    fn test_for_theme_catppuccin_flavors_are_distinct() {
        // Each flavor must produce its own palette, otherwise the menu entries are cosmetic.
        let latte = ThemeColors::for_theme(Theme::Latte);
        let frappe = ThemeColors::for_theme(Theme::Frappe);
        let macchiato = ThemeColors::for_theme(Theme::Macchiato);
        let mocha = ThemeColors::for_theme(Theme::Mocha);
        assert_ne!(latte, frappe);
        assert_ne!(frappe, macchiato);
        assert_ne!(macchiato, mocha);
        // ...and none of them may collide with the hand-tuned built-ins.
        assert_ne!(mocha, ThemeColors::DARK);
        assert_ne!(latte, ThemeColors::LIGHT);
    }

    #[test]
    fn test_from_catppuccin_maps_named_colors() {
        let mocha = ThemeColors::from_catppuccin(catppuccin_egui::MOCHA);
        assert_eq!(mocha.link, catppuccin_egui::MOCHA.blue);
        assert_eq!(mocha.blockquote_bar, catppuccin_egui::MOCHA.peach);
        assert_eq!(mocha.code_bg, catppuccin_egui::MOCHA.mantle);
        assert_eq!(mocha.box_body, catppuccin_egui::MOCHA.subtext0);
    }

    #[test]
    fn test_claude_and_github_palettes_are_distinct() {
        let claude = ThemeColors::for_theme(Theme::ClaudeLight);
        let github = ThemeColors::for_theme(Theme::GitHubLight);
        assert_eq!(claude, ThemeColors::CLAUDE_LIGHT);
        assert_eq!(github, ThemeColors::GITHUB_LIGHT);
        assert_ne!(claude, github);
        assert_ne!(claude, ThemeColors::LIGHT);
        assert_ne!(github, ThemeColors::LIGHT);
    }

    #[test]
    fn test_claude_and_github_are_light_themes() {
        assert!(!Theme::ClaudeLight.is_dark());
        assert!(!Theme::GitHubLight.is_dark());

        let ctx = egui::Context::default();
        for theme in [Theme::ClaudeLight, Theme::GitHubLight] {
            apply_theme_visuals(&ctx, theme, None);
            assert!(!ctx.style().visuals.dark_mode, "{theme:?} must be light");
        }
    }

    #[test]
    fn test_apply_surface_reaches_panel_and_text() {
        let ctx = egui::Context::default();

        apply_theme_visuals(&ctx, Theme::ClaudeLight, None);
        let style = ctx.style();
        assert_eq!(style.visuals.panel_fill, Color32::from_rgb(250, 249, 245));
        assert_eq!(
            style.visuals.widgets.noninteractive.fg_stroke.color,
            Color32::from_rgb(40, 40, 38)
        );
        assert_eq!(
            style.visuals.hyperlink_color,
            Color32::from_rgb(217, 119, 87)
        );

        apply_theme_visuals(&ctx, Theme::GitHubLight, None);
        let style = ctx.style();
        assert_eq!(style.visuals.panel_fill, Color32::WHITE);
        assert_eq!(style.visuals.faint_bg_color, Color32::from_rgb(246, 248, 250));
    }

    #[test]
    fn test_every_theme_applies_without_leaking_the_previous_one() {
        // Switching between themes must fully replace the visuals, not blend them.
        let ctx = egui::Context::default();
        apply_theme_visuals(&ctx, Theme::Dark, None);
        let dark_panel = ctx.style().visuals.panel_fill;

        apply_theme_visuals(&ctx, Theme::GitHubLight, None);
        assert_ne!(ctx.style().visuals.panel_fill, dark_panel);

        apply_theme_visuals(&ctx, Theme::Dark, None);
        assert_eq!(ctx.style().visuals.panel_fill, dark_panel);
    }

    #[test]
    fn test_contrast_ratio_extremes() {
        assert!((contrast_ratio(Color32::BLACK, Color32::WHITE) - 21.0).abs() < 0.1);
        assert!((contrast_ratio(Color32::WHITE, Color32::WHITE) - 1.0).abs() < 0.01);
    }

    #[test]
    fn test_light_background_on_dark_theme_forces_readable_text() {
        let ctx = egui::Context::default();

        // Claude Dark's text is near-white; on a light override it would vanish.
        apply_theme_visuals(&ctx, Theme::ClaudeDark, Some([250, 249, 245]));
        let style = ctx.style();
        let text = style.visuals.widgets.noninteractive.fg_stroke.color;
        let background = style.visuals.panel_fill;

        assert!(
            contrast_ratio(text, background) >= MIN_TEXT_CONTRAST,
            "text must stay readable on an overridden background"
        );
        // The effective mode follows the background actually on screen.
        assert!(!style.visuals.dark_mode);
    }

    #[test]
    fn test_dark_background_on_light_theme_forces_readable_text() {
        let ctx = egui::Context::default();

        apply_theme_visuals(&ctx, Theme::GitHubLight, Some([13, 17, 23]));
        let style = ctx.style();
        let text = style.visuals.widgets.noninteractive.fg_stroke.color;
        assert!(contrast_ratio(text, style.visuals.panel_fill) >= MIN_TEXT_CONTRAST);
        assert!(style.visuals.dark_mode);
    }

    #[test]
    fn test_compatible_background_keeps_the_theme_text_color() {
        let ctx = egui::Context::default();

        apply_theme_visuals(&ctx, Theme::ClaudeDark, None);
        let themed_text = ctx.style().visuals.widgets.noninteractive.fg_stroke.color;

        // A different dark background still contrasts fine, so the theme's own text stays.
        apply_theme_visuals(&ctx, Theme::ClaudeDark, Some([32, 33, 36]));
        assert_eq!(
            ctx.style().visuals.widgets.noninteractive.fg_stroke.color,
            themed_text
        );
    }

    #[test]
    fn test_syntect_theme_dark() {
        assert_eq!(ThemeColors::syntect_theme(Theme::Dark), "base16-ocean.dark");
    }

    #[test]
    fn test_syntect_theme_light() {
        assert_eq!(ThemeColors::syntect_theme(Theme::Light), "InspiredGitHub");
    }

    #[test]
    fn test_syntect_theme_names_exist_in_defaults() {
        // Every name returned must be loadable, or code blocks panic on index.
        let set = syntect::highlighting::ThemeSet::load_defaults();
        for theme in Theme::ALL {
            let name = ThemeColors::syntect_theme(theme);
            assert!(
                set.themes.contains_key(name),
                "syntect default themes have no entry named {name}"
            );
        }
    }

    #[test]
    fn test_apply_theme_visuals_sets_dark_mode_flag() {
        let ctx = egui::Context::default();

        apply_theme_visuals(&ctx, Theme::Mocha, None);
        assert!(ctx.style().visuals.dark_mode);

        apply_theme_visuals(&ctx, Theme::Latte, None);
        assert!(!ctx.style().visuals.dark_mode);
    }

    #[test]
    fn test_apply_theme_visuals_records_theme_for_from_ui() {
        let ctx = egui::Context::default();
        apply_theme_visuals(&ctx, Theme::Macchiato, None);

        let stored = ctx.data(|d| d.get_temp::<Theme>(active_theme_id()));
        assert_eq!(stored, Some(Theme::Macchiato));
    }

    #[test]
    fn test_apply_dark_mode_visuals_selects_builtin_themes() {
        let ctx = egui::Context::default();

        apply_dark_mode_visuals(&ctx, true);
        assert_eq!(
            ctx.data(|d| d.get_temp::<Theme>(active_theme_id())),
            Some(Theme::Dark)
        );
        // True-black is the distinguishing mark of mdmdview's own dark theme.
        assert_eq!(ctx.style().visuals.panel_fill, Color32::BLACK);

        apply_dark_mode_visuals(&ctx, false);
        assert_eq!(
            ctx.data(|d| d.get_temp::<Theme>(active_theme_id())),
            Some(Theme::Light)
        );
    }
}
