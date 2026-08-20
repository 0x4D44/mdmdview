use std::fs;
use std::io::Write;
use std::path::PathBuf;

#[derive(Debug, Clone, Copy)]
pub struct WindowState {
    pub pos: [f32; 2],
    pub size: [f32; 2],
    pub maximized: bool,
}

/// Mermaid diagram theme selection.
/// Auto resolves to Dark or Default based on the app's dark/light mode.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MermaidTheme {
    Auto,
    Dark,
    Default,
    Forest,
    Neutral,
}

impl MermaidTheme {
    /// Resolve Auto to a concrete theme based on the app's dark mode setting.
    /// Non-Auto variants pass through unchanged.
    pub fn resolve(self, dark_mode: bool) -> Self {
        match self {
            Self::Auto => {
                if dark_mode {
                    Self::Dark
                } else {
                    Self::Default
                }
            }
            other => other,
        }
    }

    /// Returns the Mermaid theme name string. Panics on Auto (must resolve first).
    pub fn theme_name(self) -> &'static str {
        match self {
            Self::Auto => panic!("MermaidTheme::Auto must be resolved before calling theme_name"),
            Self::Dark => "dark",
            Self::Default => "default",
            Self::Forest => "forest",
            Self::Neutral => "neutral",
        }
    }

    /// Returns the background fill RGBA for the diagram.
    /// Dark gets near-black, all light themes get white. Panics on Auto.
    pub fn bg_fill(self) -> [u8; 4] {
        match self {
            Self::Auto => panic!("MermaidTheme::Auto must be resolved before calling bg_fill"),
            Self::Dark => [20, 20, 20, 255],
            Self::Default | Self::Forest | Self::Neutral => [255, 255, 255, 255],
        }
    }

    /// Returns the journey section text fill color.
    /// Dark gets light gray, others get dark gray. Panics on Auto.
    pub fn journey_text_fill(self) -> &'static str {
        match self {
            Self::Auto => {
                panic!("MermaidTheme::Auto must be resolved before calling journey_text_fill")
            }
            Self::Dark => "#ccc",
            Self::Default | Self::Forest | Self::Neutral => "#333",
        }
    }

    /// Serialize to a settings string for persistence.
    pub fn as_setting(self) -> &'static str {
        match self {
            Self::Auto => "auto",
            Self::Dark => "dark",
            Self::Default => "default",
            Self::Forest => "forest",
            Self::Neutral => "neutral",
        }
    }

    /// Parse from a settings string. Unknown values default to Auto.
    pub fn from_setting(s: &str) -> Self {
        match s.trim().to_ascii_lowercase().as_str() {
            "auto" => Self::Auto,
            "dark" => Self::Dark,
            "default" => Self::Default,
            "forest" => Self::Forest,
            "neutral" => Self::Neutral,
            _ => Self::Auto,
        }
    }

    /// All concrete variants in menu display order.
    pub const ALL: [MermaidTheme; 5] = [
        Self::Auto,
        Self::Dark,
        Self::Default,
        Self::Forest,
        Self::Neutral,
    ];

    /// Display label for UI menus.
    pub fn label(self) -> &'static str {
        match self {
            Self::Auto => "Auto",
            Self::Dark => "Dark",
            Self::Default => "Default",
            Self::Forest => "Forest",
            Self::Neutral => "Neutral",
        }
    }
}

/// Application-wide color theme selection.
///
/// `Dark` and `Light` are mdmdview's own hand-tuned palettes and stay the defaults.
/// The four Catppuccin flavors come from the `catppuccin-egui` crate, which supplies both
/// the egui widget visuals and the named colors that `theme::ThemeColors` is derived from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Theme {
    Dark,
    Light,
    ClaudeLight,
    ClaudeDark,
    GitHubLight,
    GitHubDark,
    Latte,
    Frappe,
    Macchiato,
    Mocha,
}

impl Theme {
    /// True when this theme paints on a dark background.
    ///
    /// Everything that still reasons in terms of a dark/light bool — Mermaid's `Auto`
    /// resolution, `egui::Visuals`, the status bar label — asks this rather than reading
    /// `AppSettings::dark_mode` directly.
    pub fn is_dark(self) -> bool {
        match self {
            Self::Dark
            | Self::ClaudeDark
            | Self::GitHubDark
            | Self::Frappe
            | Self::Macchiato
            | Self::Mocha => true,
            Self::Light | Self::ClaudeLight | Self::GitHubLight | Self::Latte => false,
        }
    }

    /// The theme a bare dark/light bool maps to.
    ///
    /// Used for settings written by versions before themes existed, and by the
    /// bool-taking compatibility wrappers.
    pub fn from_dark_mode(dark: bool) -> Self {
        if dark {
            Self::Dark
        } else {
            Self::Light
        }
    }

    /// Serialize to a settings string for persistence.
    pub fn as_setting(self) -> &'static str {
        match self {
            Self::Dark => "dark",
            Self::Light => "light",
            Self::ClaudeLight => "claude-light",
            Self::ClaudeDark => "claude-dark",
            Self::GitHubLight => "github-light",
            Self::GitHubDark => "github-dark",
            Self::Latte => "latte",
            Self::Frappe => "frappe",
            Self::Macchiato => "macchiato",
            Self::Mocha => "mocha",
        }
    }

    /// Parse from a settings string.
    ///
    /// Returns `None` for anything unrecognized — including a missing key — so the caller
    /// can fall back to the legacy `dark_mode` bool instead of silently forcing a theme.
    pub fn from_setting(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "dark" => Some(Self::Dark),
            "light" => Some(Self::Light),
            // Bare "claude"/"github" are what the light-only build wrote; keep them working.
            "claude" | "claude-light" => Some(Self::ClaudeLight),
            "claude-dark" => Some(Self::ClaudeDark),
            "github" | "github-light" => Some(Self::GitHubLight),
            "github-dark" => Some(Self::GitHubDark),
            "latte" => Some(Self::Latte),
            "frappe" => Some(Self::Frappe),
            "macchiato" => Some(Self::Macchiato),
            "mocha" => Some(Self::Mocha),
            _ => None,
        }
    }

    /// All variants in menu display order.
    pub const ALL: [Theme; 10] = [
        Self::Dark,
        Self::Light,
        Self::ClaudeLight,
        Self::ClaudeDark,
        Self::GitHubLight,
        Self::GitHubDark,
        Self::Latte,
        Self::Frappe,
        Self::Macchiato,
        Self::Mocha,
    ];

    /// The next theme in `ALL`, wrapping at the end.
    ///
    /// Drives the status bar button and the theme shortcut, so both step through every
    /// theme rather than flipping between the two built-ins.
    pub fn next(self) -> Self {
        let index = Self::ALL.iter().position(|candidate| *candidate == self);
        match index {
            Some(index) => Self::ALL[(index + 1) % Self::ALL.len()],
            // Unreachable while ALL lists every variant. Falling back to the first entry
            // keeps the button working rather than panicking if one is ever missed.
            None => Self::ALL[0],
        }
    }

    /// Display label for UI menus.
    pub fn label(self) -> &'static str {
        match self {
            Self::Dark => "Dark",
            Self::Light => "Light",
            Self::ClaudeLight => "Claude Light",
            Self::ClaudeDark => "Claude Dark",
            Self::GitHubLight => "GitHub Light",
            Self::GitHubDark => "GitHub Dark",
            Self::Latte => "Catppuccin Latte",
            Self::Frappe => "Catppuccin Frappé",
            Self::Macchiato => "Catppuccin Macchiato",
            Self::Mocha => "Catppuccin Mocha",
        }
    }

    /// Compact label for the status bar, where horizontal space is reserved up front.
    /// "Macchiato" is the longest value and sets `STATUS_BAR_THEME_WIDTH` in `app.rs`.
    pub fn short_label(self) -> &'static str {
        match self {
            Self::Dark => "Dark",
            Self::Light => "Light",
            Self::ClaudeLight => "Claude",
            Self::ClaudeDark => "Claude",
            Self::GitHubLight => "GitHub",
            Self::GitHubDark => "GitHub",
            Self::Latte => "Latte",
            Self::Frappe => "Frappé",
            Self::Macchiato => "Macchiato",
            Self::Mocha => "Mocha",
        }
    }
}

/// How wide the centered document column is, as a share of the window.
///
/// The column is a fraction rather than a fixed width so the margins hold at any window
/// size or DPI. This enum is what makes that fraction adjustable instead of baked in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CenterWidth {
    Narrow,
    Medium,
    Wide,
    Full,
}

impl CenterWidth {
    /// Share of the window width the document column occupies.
    pub fn fraction(self) -> f32 {
        match self {
            Self::Narrow => 0.45,
            Self::Medium => 0.60,
            Self::Wide => 0.80,
            Self::Full => 1.00,
        }
    }

    pub fn as_setting(self) -> &'static str {
        match self {
            Self::Narrow => "narrow",
            Self::Medium => "medium",
            Self::Wide => "wide",
            Self::Full => "full",
        }
    }

    /// Parse from a settings string. Unknown values fall back to the default.
    pub fn from_setting(s: &str) -> Self {
        match s.trim().to_ascii_lowercase().as_str() {
            "narrow" => Self::Narrow,
            "wide" => Self::Wide,
            "full" => Self::Full,
            _ => Self::Medium,
        }
    }

    pub const ALL: [CenterWidth; 4] = [Self::Narrow, Self::Medium, Self::Wide, Self::Full];

    pub fn label(self) -> &'static str {
        match self {
            Self::Narrow => "Narrow (45%)",
            Self::Medium => "Medium (60%)",
            Self::Wide => "Wide (80%)",
            Self::Full => "Full width (100%)",
        }
    }
}

/// Parse a `#rrggbb` or `rrggbb` color. Returns `None` for anything else, which the
/// callers treat as "no override, use the theme's own background".
pub fn parse_hex_color(s: &str) -> Option<[u8; 3]> {
    let hex = s.trim().trim_start_matches('#');
    if hex.len() != 6 || !hex.chars().all(|c| c.is_ascii_hexdigit()) {
        return None;
    }
    let r = u8::from_str_radix(&hex[0..2], 16).ok()?;
    let g = u8::from_str_radix(&hex[2..4], 16).ok()?;
    let b = u8::from_str_radix(&hex[4..6], 16).ok()?;
    Some([r, g, b])
}

/// Format a color back to `#rrggbb` for persistence.
pub fn format_hex_color(rgb: [u8; 3]) -> String {
    format!("#{:02x}{:02x}{:02x}", rgb[0], rgb[1], rgb[2])
}

/// Application settings that persist across sessions
///
/// `dark_mode` is kept alongside `theme` rather than replaced by it: a large amount of
/// render and test code branches on a plain bool, and the settings file written by older
/// versions only has the bool. It is always `theme.is_dark()` — use `set_theme` to change
/// either one so the two cannot drift apart.
#[derive(Debug, Clone, Copy)]
pub struct AppSettings {
    pub allow_remote_images: bool,
    pub dark_mode: bool,
    pub theme: Theme,
    /// When true the rendered document is capped to a readable width and centered in the
    /// window instead of filling it from the left edge. Text stays left-aligned inside.
    pub centered_layout: bool,
    /// Width of the centered column, as a share of the window.
    pub center_width: CenterWidth,
    /// Background color that replaces the theme's own, when set.
    /// Only the page background changes; text, links and code colors stay with the theme.
    pub background_override: Option<[u8; 3]>,
    pub mermaid_theme: MermaidTheme,
}

impl AppSettings {
    /// Select a theme, keeping the derived `dark_mode` bool in sync.
    pub fn set_theme(&mut self, theme: Theme) {
        self.theme = theme;
        self.dark_mode = theme.is_dark();
    }
}

impl Default for AppSettings {
    fn default() -> Self {
        let dark = detect_os_dark_mode();
        Self {
            allow_remote_images: false,
            dark_mode: dark,
            theme: Theme::from_dark_mode(dark),
            // Off by default so an upgrade does not silently relayout existing documents.
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        }
    }
}

/// Detects the OS-level dark/light theme preference.
/// On Windows, reads `AppsUseLightTheme` from the Personalize registry key.
/// Returns `true` for dark mode, `false` for light mode.
/// Defaults to dark mode if the preference cannot be determined.
#[cfg(all(windows, not(test)))]
fn detect_os_dark_mode() -> bool {
    use winreg::enums::HKEY_CURRENT_USER;
    use winreg::RegKey;
    let hkcu = RegKey::predef(HKEY_CURRENT_USER);
    let Ok(key) =
        hkcu.open_subkey("Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize")
    else {
        return true; // default to dark if registry key missing
    };
    let value: u32 = key.get_value("AppsUseLightTheme").unwrap_or(0);
    // AppsUseLightTheme: 0 = dark mode, 1 = light mode
    value == 0
}

/// Non-Windows fallback: always default to dark mode.
#[cfg(not(windows))]
fn detect_os_dark_mode() -> bool {
    true
}

fn config_dir() -> Option<PathBuf> {
    #[cfg(target_os = "windows")]
    {
        if let Ok(appdata) = std::env::var("APPDATA") {
            let mut p = PathBuf::from(appdata);
            p.push("MarkdownView");
            return Some(p);
        }
    }

    #[cfg(target_os = "macos")]
    {
        if let Ok(home) = std::env::var("HOME") {
            let mut p = PathBuf::from(home);
            p.push("Library/Application Support/MarkdownView");
            return Some(p);
        }
    }

    // Linux / others: XDG or ~/.config
    if let Ok(xdg) = std::env::var("XDG_CONFIG_HOME") {
        let mut p = PathBuf::from(xdg);
        p.push("mdmdview");
        return Some(p);
    }
    if let Ok(home) = std::env::var("HOME") {
        let mut p = PathBuf::from(home);
        p.push(".config/mdmdview");
        return Some(p);
    }
    None
}

fn state_path() -> Option<PathBuf> {
    config_dir().map(|mut dir| {
        dir.push("window_state.txt");
        dir
    })
}

/// Ensures the config directory exists and creates a file within it.
/// Returns `Ok(None)` when no config directory is available.
fn create_config_file(filename: &str) -> std::io::Result<Option<fs::File>> {
    let Some(mut dir) = config_dir() else {
        return Ok(None);
    };
    if !dir.exists() {
        fs::create_dir_all(&dir)?;
    }
    dir.push(filename);
    fs::File::create(&dir).map(Some)
}

pub fn load_window_state() -> Option<WindowState> {
    #[cfg(windows)]
    {
        if let Some(ws) = load_window_state_registry() {
            return Some(ws);
        }
    }
    let path = state_path()?;
    let s = fs::read_to_string(path).ok()?;
    let parts: Vec<&str> = s.split_whitespace().collect();
    if parts.len() < 5 {
        return None;
    }
    let x = parts[0].parse::<f32>().ok()?;
    let y = parts[1].parse::<f32>().ok()?;
    let w = parts[2].parse::<f32>().ok()?;
    let h = parts[3].parse::<f32>().ok()?;
    let max = matches!(parts[4], "1" | "true" | "True");
    Some(WindowState {
        pos: [x, y],
        size: [w, h],
        maximized: max,
    })
}

pub fn save_window_state(state: &WindowState) -> std::io::Result<()> {
    #[cfg(windows)]
    {
        if let Err(e) = save_window_state_registry(state) {
            eprintln!("Failed to write window state to registry: {e}");
        }
    }
    if let Some(mut f) = create_config_file("window_state.txt")? {
        write_window_state(&mut f, state)?;
    }
    Ok(())
}

fn write_window_state(writer: &mut dyn Write, state: &WindowState) -> std::io::Result<()> {
    #[cfg(test)]
    if take_forced_file_write_error() {
        return Err(std::io::Error::other("forced write error"));
    }
    writeln!(
        writer,
        "{} {} {} {} {}",
        state.pos[0], state.pos[1], state.size[0], state.size[1], state.maximized as u8
    )
}

pub fn sanitize_window_state(ws: WindowState) -> Option<WindowState> {
    if !ws.pos[0].is_finite()
        || !ws.pos[1].is_finite()
        || !ws.size[0].is_finite()
        || !ws.size[1].is_finite()
    {
        return None;
    }

    const MIN_SIZE: f32 = 400.0;
    const MIN_WIDTH: f32 = 600.0;
    const MAX_SIZE: f32 = 10000.0;
    const MAX_POS: f32 = 20000.0;

    Some(WindowState {
        pos: [
            ws.pos[0].clamp(-MAX_POS, MAX_POS),
            ws.pos[1].clamp(-MAX_POS, MAX_POS),
        ],
        size: [
            ws.size[0].clamp(MIN_WIDTH, MAX_SIZE),
            ws.size[1].clamp(MIN_SIZE, MAX_SIZE),
        ],
        maximized: ws.maximized,
    })
}

#[cfg(all(windows, not(test)))]
fn load_window_state_registry() -> Option<WindowState> {
    use winreg::enums::HKEY_CURRENT_USER;
    use winreg::RegKey;
    let hkcu = RegKey::predef(HKEY_CURRENT_USER);
    let key = hkcu.open_subkey("Software\\MarkdownView").ok()?;
    // Position stored as u32 but interpreted as i32 to support negative
    // coordinates on multi-monitor setups (monitors left/above primary).
    let x_raw: u32 = key.get_value("PosX").ok()?;
    let y_raw: u32 = key.get_value("PosY").ok()?;
    let x = x_raw as i32;
    let y = y_raw as i32;
    let w: u32 = key.get_value("Width").ok()?;
    let h: u32 = key.get_value("Height").ok()?;
    let maximized: u32 = key.get_value("Maximized").unwrap_or(0);
    Some(WindowState {
        pos: [x as f32, y as f32],
        size: [w as f32, h as f32],
        maximized: maximized != 0,
    })
}

#[cfg(all(windows, not(test)))]
fn save_window_state_registry(state: &WindowState) -> std::io::Result<()> {
    use winreg::enums::{HKEY_CURRENT_USER, KEY_READ, KEY_WRITE};
    use winreg::RegKey;
    let hkcu = RegKey::predef(HKEY_CURRENT_USER);
    let (key, _disp) =
        hkcu.create_subkey_with_flags("Software\\MarkdownView", KEY_READ | KEY_WRITE)?;
    // Position stored as u32 reinterpreted from i32 to support negative
    // coordinates on multi-monitor setups (monitors left/above primary).
    let pos_to_u32 = |v: f32| -> u32 {
        let i = if v.is_finite() {
            v.clamp(i32::MIN as f32, i32::MAX as f32).round() as i32
        } else {
            0
        };
        i as u32
    };
    let to_u32 = |v: f32| -> u32 {
        if v.is_finite() {
            v.max(0.0).min(u32::MAX as f32).round() as u32
        } else {
            0
        }
    };
    key.set_value("PosX", &pos_to_u32(state.pos[0]))?;
    key.set_value("PosY", &pos_to_u32(state.pos[1]))?;
    key.set_value("Width", &to_u32(state.size[0]))?;
    key.set_value("Height", &to_u32(state.size[1]))?;
    key.set_value("Maximized", &(state.maximized as u32))?;
    Ok(())
}

// --- App Settings persistence ---

fn settings_path() -> Option<PathBuf> {
    config_dir().map(|mut dir| {
        dir.push("settings.txt");
        dir
    })
}

pub fn load_app_settings() -> AppSettings {
    #[cfg(windows)]
    {
        if let Some(settings) = load_app_settings_registry() {
            return settings;
        }
    }
    // Fall back to file-based storage
    let Some(path) = settings_path() else {
        return AppSettings::default();
    };
    let Ok(contents) = fs::read_to_string(path) else {
        return AppSettings::default();
    };
    let mut settings = AppSettings::default();
    // Collected rather than applied inline: `theme` and `dark_mode` describe the same
    // choice, and which one wins is decided after the whole file has been read.
    let mut parsed_theme: Option<Theme> = None;
    let mut parsed_dark: Option<bool> = None;
    for line in contents.lines() {
        if let Some((key, value)) = line.split_once('=') {
            match key.trim() {
                "allow_remote_images" => {
                    settings.allow_remote_images = matches!(value.trim(), "1" | "true");
                }
                "dark_mode" => {
                    parsed_dark = Some(matches!(value.trim(), "1" | "true"));
                }
                "theme" => {
                    parsed_theme = Theme::from_setting(value.trim());
                }
                "centered_layout" => {
                    settings.centered_layout = matches!(value.trim(), "1" | "true");
                }
                "center_width" => {
                    settings.center_width = CenterWidth::from_setting(value.trim());
                }
                "background" => {
                    settings.background_override = parse_hex_color(value.trim());
                }
                "mermaid_theme" => {
                    settings.mermaid_theme = MermaidTheme::from_setting(value.trim());
                }
                _ => {}
            }
        }
    }
    apply_theme_or_dark_mode(&mut settings, parsed_theme, parsed_dark);
    settings
}

/// Reconcile the two ways a theme can be stored.
///
/// An explicit `theme` always wins. Files written before themes existed only have
/// `dark_mode`, so that bool is promoted to the matching built-in theme. When neither is
/// present the defaults (which follow the OS preference) are left alone.
fn apply_theme_or_dark_mode(
    settings: &mut AppSettings,
    parsed_theme: Option<Theme>,
    parsed_dark: Option<bool>,
) {
    if let Some(theme) = parsed_theme {
        settings.set_theme(theme);
        return;
    }
    if let Some(dark) = parsed_dark {
        settings.set_theme(Theme::from_dark_mode(dark));
    }
}

pub fn save_app_settings(settings: &AppSettings) -> std::io::Result<()> {
    #[cfg(windows)]
    {
        if let Err(e) = save_app_settings_registry(settings) {
            eprintln!("Failed to write app settings to registry: {e}");
        }
    }
    if let Some(mut f) = create_config_file("settings.txt")? {
        write_app_settings_to(&mut f, settings)?;
    }
    Ok(())
}

fn write_app_settings_to(mut writer: impl Write, settings: &AppSettings) -> std::io::Result<()> {
    writeln!(
        writer,
        "allow_remote_images={}",
        settings.allow_remote_images as u8
    )?;
    // dark_mode is still written so a downgrade to an older build keeps a sane mode.
    writeln!(writer, "dark_mode={}", settings.dark_mode as u8)?;
    writeln!(writer, "theme={}", settings.theme.as_setting())?;
    writeln!(
        writer,
        "centered_layout={}",
        settings.centered_layout as u8
    )?;
    writeln!(writer, "center_width={}", settings.center_width.as_setting())?;
    writeln!(
        writer,
        "background={}",
        settings
            .background_override
            .map(format_hex_color)
            .unwrap_or_else(|| "auto".to_string())
    )?;
    writeln!(
        writer,
        "mermaid_theme={}",
        settings.mermaid_theme.as_setting()
    )?;
    Ok(())
}

#[cfg(all(windows, not(test)))]
fn load_app_settings_registry() -> Option<AppSettings> {
    use winreg::enums::HKEY_CURRENT_USER;
    use winreg::RegKey;
    let hkcu = RegKey::predef(HKEY_CURRENT_USER);
    let key = hkcu.open_subkey("Software\\MarkdownView").ok()?;
    let allow_remote: u32 = key.get_value("AllowRemoteImages").unwrap_or(0);
    let dark_mode = key
        .get_value::<u32, _>("DarkMode")
        .map(|v| v != 0)
        .unwrap_or_else(|_| detect_os_dark_mode());
    let mermaid_theme = key
        .get_value::<String, _>("MermaidTheme")
        .map(|s| MermaidTheme::from_setting(&s))
        .unwrap_or(MermaidTheme::Auto);
    let parsed_theme = key
        .get_value::<String, _>("Theme")
        .ok()
        .and_then(|s| Theme::from_setting(&s));
    let centered_layout: u32 = key.get_value("CenteredLayout").unwrap_or(0);
    let center_width = key
        .get_value::<String, _>("CenterWidth")
        .map(|s| CenterWidth::from_setting(&s))
        .unwrap_or(CenterWidth::Medium);
    let background_override = key
        .get_value::<String, _>("Background")
        .ok()
        .and_then(|s| parse_hex_color(&s));
    let mut settings = AppSettings {
        allow_remote_images: allow_remote != 0,
        dark_mode,
        theme: Theme::from_dark_mode(dark_mode),
        centered_layout: centered_layout != 0,
        center_width,
        background_override,
        mermaid_theme,
    };
    apply_theme_or_dark_mode(&mut settings, parsed_theme, Some(dark_mode));
    Some(settings)
}

#[cfg(all(windows, not(test)))]
fn save_app_settings_registry(settings: &AppSettings) -> std::io::Result<()> {
    use winreg::enums::{HKEY_CURRENT_USER, KEY_READ, KEY_WRITE};
    use winreg::RegKey;
    let hkcu = RegKey::predef(HKEY_CURRENT_USER);
    let (key, _disp) =
        hkcu.create_subkey_with_flags("Software\\MarkdownView", KEY_READ | KEY_WRITE)?;
    key.set_value("AllowRemoteImages", &(settings.allow_remote_images as u32))?;
    key.set_value("DarkMode", &(settings.dark_mode as u32))?;
    key.set_value("Theme", &settings.theme.as_setting())?;
    key.set_value("CenteredLayout", &(settings.centered_layout as u32))?;
    key.set_value("CenterWidth", &settings.center_width.as_setting())?;
    key.set_value(
        "Background",
        &settings
            .background_override
            .map(format_hex_color)
            .unwrap_or_else(|| "auto".to_string()),
    )?;
    key.set_value("MermaidTheme", &settings.mermaid_theme.as_setting())?;
    Ok(())
}

#[cfg(all(windows, test))]
thread_local! {
    static FORCED_OS_DARK_MODE: std::cell::RefCell<Option<bool>> =
        const { std::cell::RefCell::new(None) };
    static FORCED_SETTINGS_LOAD: std::cell::RefCell<Option<AppSettings>> =
        const { std::cell::RefCell::new(None) };
    static FORCED_SETTINGS_SAVE_ERROR: std::cell::RefCell<bool> =
        const { std::cell::RefCell::new(false) };
}

#[cfg(all(windows, test))]
fn detect_os_dark_mode() -> bool {
    FORCED_OS_DARK_MODE.with(|slot| slot.borrow().unwrap_or(true))
}

#[cfg(all(windows, test))]
fn force_os_dark_mode(dark: bool) {
    FORCED_OS_DARK_MODE.with(|slot| {
        *slot.borrow_mut() = Some(dark);
    });
}

#[cfg(all(windows, test))]
fn reset_os_dark_mode() {
    FORCED_OS_DARK_MODE.with(|slot| {
        *slot.borrow_mut() = None;
    });
}

#[cfg(all(windows, test))]
fn load_app_settings_registry() -> Option<AppSettings> {
    FORCED_SETTINGS_LOAD.with(|slot| slot.borrow_mut().take())
}

#[cfg(all(windows, test))]
fn save_app_settings_registry(_settings: &AppSettings) -> std::io::Result<()> {
    if take_forced_settings_save_error() {
        return Err(std::io::Error::other("forced settings registry error"));
    }
    Ok(())
}

#[cfg(all(windows, test))]
fn force_settings_load_once(settings: AppSettings) {
    FORCED_SETTINGS_LOAD.with(|slot| {
        *slot.borrow_mut() = Some(settings);
    });
}

#[cfg(all(windows, test))]
fn take_forced_settings_save_error() -> bool {
    FORCED_SETTINGS_SAVE_ERROR.with(|flag| flag.replace(false))
}

#[cfg(all(windows, test))]
fn force_settings_save_error_once() {
    FORCED_SETTINGS_SAVE_ERROR.with(|flag| {
        *flag.borrow_mut() = true;
    });
}

#[cfg(test)]
thread_local! {
    static FORCED_FILE_WRITE_ERROR: std::cell::RefCell<bool> =
        const { std::cell::RefCell::new(false) };
}

#[cfg(test)]
fn take_forced_file_write_error() -> bool {
    FORCED_FILE_WRITE_ERROR.with(|flag| flag.replace(false))
}

#[cfg(test)]
fn force_file_write_error_once() {
    FORCED_FILE_WRITE_ERROR.with(|flag| {
        *flag.borrow_mut() = true;
    });
}

#[cfg(all(windows, test))]
thread_local! {
    static FORCED_REGISTRY_LOAD: std::cell::RefCell<Option<WindowState>> =
        const { std::cell::RefCell::new(None) };
    static FORCED_REGISTRY_SAVE_ERROR: std::cell::RefCell<bool> =
        const { std::cell::RefCell::new(false) };
}

#[cfg(all(windows, test))]
fn take_forced_registry_load() -> Option<WindowState> {
    FORCED_REGISTRY_LOAD.with(|slot| slot.borrow_mut().take())
}

#[cfg(all(windows, test))]
fn take_forced_registry_save_error() -> bool {
    FORCED_REGISTRY_SAVE_ERROR.with(|flag| flag.replace(false))
}

#[cfg(all(windows, test))]
fn force_registry_load_once(state: WindowState) {
    FORCED_REGISTRY_LOAD.with(|slot| {
        *slot.borrow_mut() = Some(state);
    });
}

#[cfg(all(windows, test))]
fn force_registry_save_error_once() {
    FORCED_REGISTRY_SAVE_ERROR.with(|flag| {
        *flag.borrow_mut() = true;
    });
}

#[cfg(all(windows, test))]
fn load_window_state_registry() -> Option<WindowState> {
    take_forced_registry_load()
}

#[cfg(all(windows, test))]
fn save_window_state_registry(_state: &WindowState) -> std::io::Result<()> {
    if take_forced_registry_save_error() {
        return Err(std::io::Error::other("forced registry error"));
    }
    Ok(())
}

#[cfg(test)]
#[cfg_attr(coverage_nightly, coverage(off))]
mod tests {
    use super::*;
    use std::sync::{Mutex, OnceLock};
    use tempfile::TempDir;

    fn env_lock() -> std::sync::MutexGuard<'static, ()> {
        static ENV_LOCK: OnceLock<Mutex<()>> = OnceLock::new();
        ENV_LOCK
            .get_or_init(|| Mutex::new(()))
            .lock()
            .expect("env lock")
    }

    struct EnvGuard {
        key: &'static str,
        original: Option<String>,
    }

    impl EnvGuard {
        fn set(key: &'static str, value: &str) -> Self {
            let original = std::env::var(key).ok();
            std::env::set_var(key, value);
            Self { key, original }
        }

        fn unset(key: &'static str) -> Self {
            let original = std::env::var(key).ok();
            std::env::remove_var(key);
            Self { key, original }
        }
    }

    impl Drop for EnvGuard {
        fn drop(&mut self) {
            if let Some(value) = &self.original {
                std::env::set_var(self.key, value);
            } else {
                std::env::remove_var(self.key);
            }
        }
    }

    /// Helper to set platform-appropriate config env var and return expected config subdir.
    /// On Windows: sets APPDATA, returns "MarkdownView"
    /// On macOS: sets HOME, returns "Library/Application Support/MarkdownView"
    /// On Linux: sets XDG_CONFIG_HOME, returns "mdmdview"
    fn set_config_env(temp_path: &std::path::Path) -> (EnvGuard, PathBuf) {
        #[cfg(target_os = "windows")]
        {
            let guard = EnvGuard::set("APPDATA", temp_path.to_string_lossy().as_ref());
            let subdir = temp_path.join("MarkdownView");
            (guard, subdir)
        }
        #[cfg(target_os = "macos")]
        {
            let guard = EnvGuard::set("HOME", temp_path.to_string_lossy().as_ref());
            let subdir = temp_path.join("Library/Application Support/MarkdownView");
            (guard, subdir)
        }
        #[cfg(not(any(target_os = "windows", target_os = "macos")))]
        {
            let guard = EnvGuard::set("XDG_CONFIG_HOME", temp_path.to_string_lossy().as_ref());
            let subdir = temp_path.join("mdmdview");
            (guard, subdir)
        }
    }

    #[test]
    fn test_sanitize_window_state_clamps_and_rejects_invalid() {
        let invalid = WindowState {
            pos: [f32::NAN, 10.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid).is_none());

        let input = WindowState {
            pos: [-50.0, 25000.0],
            size: [100.0, 200.0],
            maximized: true,
        };
        let sanitized = sanitize_window_state(input).expect("expected sanitized state");
        // Negative positions are valid on multi-monitor (monitor left/above primary)
        assert_eq!(sanitized.pos[0], -50.0);
        assert_eq!(sanitized.pos[1], 20000.0);
        assert_eq!(sanitized.size[0], 600.0);
        assert_eq!(sanitized.size[1], 400.0);
        assert!(sanitized.maximized);
    }

    #[test]
    fn test_sanitize_window_state_rejects_non_finite_components() {
        let invalid_y = WindowState {
            pos: [10.0, f32::NAN],
            size: [800.0, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid_y).is_none());

        let invalid_w = WindowState {
            pos: [10.0, 20.0],
            size: [f32::NAN, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid_w).is_none());

        let invalid_h = WindowState {
            pos: [10.0, 20.0],
            size: [800.0, f32::NAN],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid_h).is_none());
    }

    #[test]
    fn test_save_and_load_window_state_from_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let state = WindowState {
            pos: [120.0, 80.0],
            size: [1024.0, 768.0],
            maximized: false,
        };
        save_window_state(&state).expect("save");

        let loaded = load_window_state().expect("load");
        assert_eq!(loaded.pos, state.pos);
        assert_eq!(loaded.size, state.size);
        assert_eq!(loaded.maximized, state.maximized);
    }

    #[test]
    fn test_save_window_state_creates_dir_and_writes_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        let _ = fs::remove_dir_all(&config_dir);

        let state = WindowState {
            pos: [10.0, 20.0],
            size: [800.0, 600.0],
            maximized: true,
        };
        save_window_state(&state).expect("save");

        let path = config_dir.join("window_state.txt");
        let contents = fs::read_to_string(&path).expect("read");
        let mut parts = contents.split_whitespace();
        let pos_x: f32 = parts.next().expect("pos x").parse().expect("parse pos x");
        let pos_y: f32 = parts.next().expect("pos y").parse().expect("parse pos y");
        let size_x: f32 = parts.next().expect("size x").parse().expect("parse size x");
        let size_y: f32 = parts.next().expect("size y").parse().expect("parse size y");
        let max_flag = parts.next().expect("max flag");
        assert_eq!(pos_x, state.pos[0]);
        assert_eq!(pos_y, state.pos[1]);
        assert_eq!(size_x, state.size[0]);
        assert_eq!(size_y, state.size[1]);
        assert_eq!(max_flag, "1");
    }

    #[test]
    fn test_write_window_state_error_propagates() {
        struct FailingWriter;

        impl Write for FailingWriter {
            fn write(&mut self, _buf: &[u8]) -> std::io::Result<usize> {
                Err(std::io::Error::other("fail"))
            }

            fn flush(&mut self) -> std::io::Result<()> {
                Ok(())
            }
        }

        let state = WindowState {
            pos: [1.0, 2.0],
            size: [3.0, 4.0],
            maximized: false,
        };
        let mut writer = FailingWriter;
        let err = write_window_state(&mut writer, &state).expect_err("err");
        assert_eq!(err.kind(), std::io::ErrorKind::Other);
        writer.flush().expect("flush");
    }

    #[test]
    fn test_save_window_state_errors_when_state_path_is_dir() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let state_dir = config_dir.join("window_state.txt");
        fs::create_dir_all(&state_dir).expect("create state dir");

        let state = WindowState {
            pos: [1.0, 2.0],
            size: [3.0, 4.0],
            maximized: false,
        };
        assert!(save_window_state(&state).is_err());
    }

    #[test]
    fn test_save_window_state_forced_write_error_propagates() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        force_file_write_error_once();
        let state = WindowState {
            pos: [1.0, 2.0],
            size: [3.0, 4.0],
            maximized: false,
        };
        let err = save_window_state(&state).expect_err("expected error");
        assert_eq!(err.kind(), std::io::ErrorKind::Other);
    }

    #[test]
    fn test_save_window_state_when_dir_exists() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());
        fs::create_dir_all(&config_dir).expect("create config dir");

        let state = WindowState {
            pos: [5.0, 6.0],
            size: [700.0, 500.0],
            maximized: false,
        };
        save_window_state(&state).expect("save");
        let path = config_dir.join("window_state.txt");
        assert!(path.exists());
    }

    #[test]
    #[cfg(windows)]
    fn test_load_window_state_prefers_registry_when_forced() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard = EnvGuard::set("APPDATA", temp.path().to_string_lossy().as_ref());

        let state = WindowState {
            pos: [42.0, 24.0],
            size: [800.0, 600.0],
            maximized: true,
        };
        force_registry_load_once(state);

        let loaded = load_window_state().expect("load");
        assert_eq!(loaded.pos, state.pos);
        assert_eq!(loaded.size, state.size);
        assert_eq!(loaded.maximized, state.maximized);
    }

    #[test]
    #[cfg(windows)]
    fn test_save_window_state_registry_error_still_writes_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard = EnvGuard::set("APPDATA", temp.path().to_string_lossy().as_ref());
        force_registry_save_error_once();

        let state = WindowState {
            pos: [10.0, 20.0],
            size: [1024.0, 768.0],
            maximized: false,
        };
        save_window_state(&state).expect("save");

        let path = temp.path().join("MarkdownView").join("window_state.txt");
        assert!(path.exists());
    }

    #[test]
    fn test_load_window_state_rejects_bad_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "10 20 30").expect("write bad data");

        assert!(load_window_state().is_none());
    }

    #[test]
    fn test_load_window_state_rejects_invalid_numbers() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "x y 10 20 true").expect("write bad data");

        assert!(load_window_state().is_none());
    }

    #[test]
    fn test_load_window_state_rejects_invalid_components() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");

        std::fs::write(&config, "10 y 30 40 1").expect("write bad data");
        assert!(load_window_state().is_none());

        std::fs::write(&config, "10 20 w 40 1").expect("write bad data");
        assert!(load_window_state().is_none());

        std::fs::write(&config, "10 20 30 h 1").expect("write bad data");
        assert!(load_window_state().is_none());
    }

    #[test]
    fn test_load_window_state_rejects_invalid_utf8() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, [0xFF, 0xFE, 0xFD]).expect("write bad data");

        assert!(load_window_state().is_none());
    }

    #[test]
    fn test_load_window_state_parses_maximized_true() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "10 20 300 400 true").expect("write data");

        let loaded = load_window_state().expect("load");
        assert!(loaded.maximized);
    }

    #[test]
    fn test_load_window_state_returns_none_when_missing() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        assert!(load_window_state().is_none());
    }

    #[test]
    fn test_config_dir_falls_back_to_xdg() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_home = EnvGuard::unset("HOME");
        let _guard_xdg = EnvGuard::set("XDG_CONFIG_HOME", temp.path().to_string_lossy().as_ref());

        let dir = config_dir().expect("config dir");
        assert!(dir.starts_with(temp.path()));
        assert!(dir.ends_with("mdmdview"));
    }

    #[test]
    fn test_config_dir_falls_back_to_home() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::unset("XDG_CONFIG_HOME");
        let _guard_home = EnvGuard::set("HOME", temp.path().to_string_lossy().as_ref());

        let dir = config_dir().expect("config dir");
        assert!(dir.starts_with(temp.path()));
        assert!(dir.ends_with(std::path::Path::new(".config").join("mdmdview")));
    }

    #[test]
    fn test_config_dir_none_without_env() {
        let _lock = env_lock();
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::unset("XDG_CONFIG_HOME");
        let _guard_home = EnvGuard::unset("HOME");

        assert!(config_dir().is_none());
        let state = WindowState {
            pos: [1.0, 2.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        save_window_state(&state).expect("save ok");
        assert!(load_window_state().is_none());
    }

    // ========== AppSettings Tests ==========

    #[test]
    fn test_load_app_settings_default_when_no_config() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        // No settings file exists - should return default
        let settings = load_app_settings();
        assert!(!settings.allow_remote_images);
    }

    #[test]
    #[cfg(windows)]
    fn test_load_app_settings_prefers_registry_when_forced() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard = EnvGuard::set("APPDATA", temp.path().to_string_lossy().as_ref());
        let forced = AppSettings {
            allow_remote_images: true,
            dark_mode: false,
            theme: Theme::Light,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Forest,
        };
        force_settings_load_once(forced);

        let loaded = load_app_settings();
        assert!(loaded.allow_remote_images);
        assert!(!loaded.dark_mode);
        assert_eq!(loaded.mermaid_theme, MermaidTheme::Forest);
    }

    #[test]
    fn test_load_app_settings_parses_true_value() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "allow_remote_images=true\n").expect("write");

        let settings = load_app_settings();
        assert!(settings.allow_remote_images);
    }

    #[test]
    fn test_load_app_settings_parses_one_value() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "allow_remote_images=1\n").expect("write");

        let settings = load_app_settings();
        assert!(settings.allow_remote_images);
    }

    #[test]
    fn test_load_app_settings_parses_false_value() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "allow_remote_images=0\n").expect("write");

        let settings = load_app_settings();
        assert!(!settings.allow_remote_images);
    }

    #[test]
    fn test_load_app_settings_ignores_unknown_keys() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(
            &settings_path,
            "unknown_key=value\nallow_remote_images=true\nother=123\n",
        )
        .expect("write");

        let settings = load_app_settings();
        assert!(settings.allow_remote_images);
    }

    #[test]
    fn test_load_app_settings_ignores_lines_without_equals() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(
            &settings_path,
            "no equals sign here\nallow_remote_images=true\n",
        )
        .expect("write");

        let settings = load_app_settings();
        assert!(settings.allow_remote_images);
    }

    #[test]
    fn test_load_app_settings_handles_whitespace() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "  allow_remote_images  =  true  \n").expect("write");

        let settings = load_app_settings();
        assert!(settings.allow_remote_images);
    }

    #[test]
    fn test_save_app_settings_creates_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            allow_remote_images: true,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        save_app_settings(&settings).expect("save");

        let settings_path = config_dir.join("settings.txt");
        assert!(settings_path.exists());
        let contents = fs::read_to_string(&settings_path).expect("read");
        assert!(contents.contains("allow_remote_images=1"));
    }

    #[test]
    fn test_write_app_settings_to_serializes_all_fields() {
        let mut buffer = Vec::new();
        let settings = AppSettings {
            allow_remote_images: true,
            dark_mode: false,
            theme: Theme::Light,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Forest,
        };

        write_app_settings_to(&mut buffer, &settings).expect("serialize settings");

        let contents = String::from_utf8(buffer).expect("settings utf8");
        assert_eq!(
            contents,
            "allow_remote_images=1\ndark_mode=0\ntheme=light\ncentered_layout=0\ncenter_width=medium\nbackground=auto\nmermaid_theme=forest\n"
        );
    }

    #[test]
    fn test_load_app_settings_parses_centered_layout() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "centered_layout=1\n").expect("write");

        let settings = load_app_settings();
        assert!(settings.centered_layout);
    }

    #[test]
    fn test_centered_layout_defaults_off_for_old_settings_files() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        // A settings file written before the setting existed must not turn it on.
        fs::write(&settings_path, "dark_mode=1\n").expect("write");

        let settings = load_app_settings();
        assert!(!settings.centered_layout);
    }

    #[test]
    fn test_save_and_load_app_settings_preserves_centered_layout() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            centered_layout: true,
            ..Default::default()
        };
        save_app_settings(&settings).expect("save");

        let loaded = load_app_settings();
        assert!(loaded.centered_layout);
    }

    #[test]
    fn test_center_width_fractions_are_ordered() {
        assert!(CenterWidth::Narrow.fraction() < CenterWidth::Medium.fraction());
        assert!(CenterWidth::Medium.fraction() < CenterWidth::Wide.fraction());
        assert_eq!(CenterWidth::Full.fraction(), 1.0);
    }

    #[test]
    fn test_center_width_setting_roundtrip() {
        for width in CenterWidth::ALL {
            assert_eq!(CenterWidth::from_setting(width.as_setting()), width);
        }
        // Unknown values fall back to the default rather than erroring.
        assert_eq!(CenterWidth::from_setting("enormous"), CenterWidth::Medium);
    }

    #[test]
    fn test_parse_hex_color() {
        assert_eq!(parse_hex_color("#1e1e1e"), Some([0x1e, 0x1e, 0x1e]));
        assert_eq!(parse_hex_color("FAF9F5"), Some([0xfa, 0xf9, 0xf5]));
        assert_eq!(parse_hex_color("  #0d1117 "), Some([0x0d, 0x11, 0x17]));
        assert_eq!(parse_hex_color("auto"), None);
        assert_eq!(parse_hex_color("#12345"), None);
        assert_eq!(parse_hex_color("#gggggg"), None);
        assert_eq!(parse_hex_color(""), None);
    }

    #[test]
    fn test_format_hex_color_roundtrip() {
        let rgb = [0x0d, 0x11, 0x17];
        assert_eq!(format_hex_color(rgb), "#0d1117");
        assert_eq!(parse_hex_color(&format_hex_color(rgb)), Some(rgb));
    }

    #[test]
    fn test_save_and_load_preserves_center_width_and_background() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            center_width: CenterWidth::Wide,
            background_override: Some([0x20, 0x21, 0x24]),
            ..Default::default()
        };
        save_app_settings(&settings).expect("save");

        let loaded = load_app_settings();
        assert_eq!(loaded.center_width, CenterWidth::Wide);
        assert_eq!(loaded.background_override, Some([0x20, 0x21, 0x24]));
    }

    #[test]
    fn test_background_auto_loads_as_no_override() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        fs::write(config_dir.join("settings.txt"), "background=auto\n").expect("write");

        assert_eq!(load_app_settings().background_override, None);
    }

    #[test]
    fn test_legacy_claude_and_github_setting_names_still_parse() {
        // Written by the build that shipped light-only Claude/GitHub themes.
        assert_eq!(Theme::from_setting("claude"), Some(Theme::ClaudeLight));
        assert_eq!(Theme::from_setting("github"), Some(Theme::GitHubLight));
        assert_eq!(Theme::from_setting("claude-dark"), Some(Theme::ClaudeDark));
        assert_eq!(Theme::from_setting("github-dark"), Some(Theme::GitHubDark));
    }

    #[test]
    fn test_theme_is_dark() {
        assert!(Theme::Dark.is_dark());
        assert!(Theme::Frappe.is_dark());
        assert!(Theme::Macchiato.is_dark());
        assert!(Theme::Mocha.is_dark());
        assert!(!Theme::Light.is_dark());
        assert!(!Theme::Latte.is_dark());
    }

    #[test]
    fn test_theme_from_dark_mode() {
        assert_eq!(Theme::from_dark_mode(true), Theme::Dark);
        assert_eq!(Theme::from_dark_mode(false), Theme::Light);
    }

    #[test]
    fn test_theme_setting_roundtrip() {
        for theme in Theme::ALL {
            let encoded = theme.as_setting();
            assert_eq!(
                Theme::from_setting(encoded),
                Some(theme),
                "theme {theme:?} did not survive a settings roundtrip"
            );
        }
    }

    #[test]
    fn test_theme_from_setting_is_case_and_space_insensitive() {
        assert_eq!(Theme::from_setting("  MOCHA "), Some(Theme::Mocha));
        assert_eq!(Theme::from_setting("Latte"), Some(Theme::Latte));
    }

    #[test]
    fn test_theme_from_setting_unknown_is_none() {
        // None is what makes the caller fall back to the legacy dark_mode bool.
        assert_eq!(Theme::from_setting("solarized"), None);
        assert_eq!(Theme::from_setting(""), None);
    }

    #[test]
    fn test_theme_next_visits_every_theme_and_wraps() {
        let start = Theme::ALL[0];
        let mut current = start;
        let mut seen = Vec::new();
        for _ in 0..Theme::ALL.len() {
            seen.push(current);
            current = current.next();
        }
        assert_eq!(current, start, "next must wrap back to the first theme");
        for theme in Theme::ALL {
            assert!(seen.contains(&theme), "{theme:?} is unreachable by cycling");
        }
    }

    #[test]
    fn test_theme_next_reaches_more_than_dark_and_light() {
        // The bug this replaced: the status bar button could only ever show two themes.
        let after_light = Theme::Light.next();
        assert_ne!(after_light, Theme::Dark);
        assert_ne!(after_light, Theme::Light);
    }

    #[test]
    fn test_theme_labels_are_unique() {
        let mut labels: Vec<&str> = Theme::ALL.iter().map(|t| t.label()).collect();
        labels.sort_unstable();
        let count = labels.len();
        labels.dedup();
        assert_eq!(labels.len(), count, "two themes share a menu label");
    }

    #[test]
    fn test_set_theme_syncs_dark_mode() {
        let mut settings = AppSettings::default();

        settings.set_theme(Theme::Latte);
        assert_eq!(settings.theme, Theme::Latte);
        assert!(!settings.dark_mode);

        settings.set_theme(Theme::Mocha);
        assert_eq!(settings.theme, Theme::Mocha);
        assert!(settings.dark_mode);
    }

    #[test]
    fn test_load_app_settings_theme_key_wins_over_dark_mode() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        // dark_mode says light, theme says a dark flavor: the theme is authoritative.
        fs::write(&settings_path, "dark_mode=0\ntheme=mocha\n").expect("write");

        let settings = load_app_settings();
        assert_eq!(settings.theme, Theme::Mocha);
        assert!(settings.dark_mode);
    }

    #[test]
    fn test_load_app_settings_legacy_dark_mode_promotes_to_theme() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        // A settings file written before themes existed.
        fs::write(&settings_path, "allow_remote_images=0\ndark_mode=0\n").expect("write");

        let settings = load_app_settings();
        assert_eq!(settings.theme, Theme::Light);
        assert!(!settings.dark_mode);
    }

    #[test]
    fn test_load_app_settings_unknown_theme_falls_back_to_dark_mode() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "dark_mode=1\ntheme=not_a_theme\n").expect("write");

        let settings = load_app_settings();
        assert_eq!(settings.theme, Theme::Dark);
        assert!(settings.dark_mode);
    }

    #[test]
    fn test_save_and_load_app_settings_preserves_theme() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let mut settings = AppSettings::default();
        settings.set_theme(Theme::Macchiato);
        save_app_settings(&settings).expect("save");

        let loaded = load_app_settings();
        assert_eq!(loaded.theme, Theme::Macchiato);
        assert!(loaded.dark_mode);
    }

    #[test]
    fn test_save_app_settings_creates_directory() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        // Ensure directory doesn't exist
        let _ = fs::remove_dir_all(&config_dir);

        let settings = AppSettings {
            allow_remote_images: false,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        save_app_settings(&settings).expect("save");

        assert!(config_dir.exists());
        let settings_path = config_dir.join("settings.txt");
        assert!(settings_path.exists());
    }

    #[test]
    fn test_save_and_load_app_settings_roundtrip() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            allow_remote_images: true,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        save_app_settings(&settings).expect("save");

        let loaded = load_app_settings();
        assert_eq!(loaded.allow_remote_images, settings.allow_remote_images);
        assert_eq!(loaded.dark_mode, settings.dark_mode);
    }

    #[test]
    fn test_load_app_settings_default_when_no_config_dir() {
        let _lock = env_lock();
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::unset("XDG_CONFIG_HOME");
        let _guard_home = EnvGuard::unset("HOME");

        let settings = load_app_settings();
        assert!(!settings.allow_remote_images);
    }

    #[test]
    fn test_save_app_settings_noop_when_no_config_dir() {
        let _lock = env_lock();
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::unset("XDG_CONFIG_HOME");
        let _guard_home = EnvGuard::unset("HOME");

        let settings = AppSettings {
            allow_remote_images: true,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        // Should succeed but do nothing
        save_app_settings(&settings).expect("save ok");
    }

    #[test]
    #[cfg(windows)]
    fn test_save_app_settings_registry_error_still_writes_file() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard = EnvGuard::set("APPDATA", temp.path().to_string_lossy().as_ref());
        force_settings_save_error_once();

        let settings = AppSettings {
            allow_remote_images: true,
            dark_mode: false,
            theme: Theme::Light,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Neutral,
        };

        save_app_settings(&settings).expect("save ok");

        let settings_path = temp.path().join("MarkdownView").join("settings.txt");
        let contents = fs::read_to_string(settings_path).expect("read");
        assert!(contents.contains("allow_remote_images=1"));
        assert!(contents.contains("dark_mode=0"));
        assert!(contents.contains("mermaid_theme=neutral"));
    }

    #[test]
    fn test_load_window_state_parses_maximized_true_capital() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "10 20 300 400 True").expect("write data");

        let loaded = load_window_state().expect("load");
        assert!(loaded.maximized);
    }

    #[test]
    fn test_load_window_state_parses_maximized_one() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "10 20 300 400 1").expect("write data");

        let loaded = load_window_state().expect("load");
        assert!(loaded.maximized);
    }

    #[test]
    fn test_load_window_state_parses_maximized_false_value() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        std::fs::create_dir_all(&config_dir).expect("create config dir");
        let config = config_dir.join("window_state.txt");
        std::fs::write(&config, "10 20 300 400 0").expect("write data");

        let loaded = load_window_state().expect("load");
        assert!(!loaded.maximized);
    }

    #[test]
    fn test_sanitize_window_state_infinity_rejected() {
        let invalid = WindowState {
            pos: [f32::INFINITY, 10.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid).is_none());

        let invalid2 = WindowState {
            pos: [10.0, f32::NEG_INFINITY],
            size: [800.0, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid2).is_none());
    }

    #[test]
    fn test_sanitize_window_state_infinity_in_size_rejected() {
        let invalid = WindowState {
            pos: [10.0, 20.0],
            size: [f32::INFINITY, 600.0],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid).is_none());

        let invalid2 = WindowState {
            pos: [10.0, 20.0],
            size: [800.0, f32::NEG_INFINITY],
            maximized: false,
        };
        assert!(sanitize_window_state(invalid2).is_none());
    }

    #[test]
    fn test_sanitize_window_state_preserves_multimonitor_positions() {
        // Monitor to the left of primary: negative X
        let left_monitor = WindowState {
            pos: [-1920.0, 100.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        let sanitized = sanitize_window_state(left_monitor).expect("valid multi-monitor position");
        assert_eq!(sanitized.pos[0], -1920.0);
        assert_eq!(sanitized.pos[1], 100.0);

        // Monitor above primary: negative Y
        let above_monitor = WindowState {
            pos: [200.0, -1080.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        let sanitized = sanitize_window_state(above_monitor).expect("valid multi-monitor position");
        assert_eq!(sanitized.pos[0], 200.0);
        assert_eq!(sanitized.pos[1], -1080.0);

        // Monitor to the right: position beyond primary bounds
        let right_monitor = WindowState {
            pos: [1920.0, 200.0],
            size: [800.0, 600.0],
            maximized: false,
        };
        let sanitized = sanitize_window_state(right_monitor).expect("valid multi-monitor position");
        assert_eq!(sanitized.pos[0], 1920.0);
        assert_eq!(sanitized.pos[1], 200.0);
    }

    #[test]
    fn test_settings_path_returns_some_when_config_exists() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let path = settings_path();
        assert!(path.is_some());
        assert!(path.unwrap().ends_with("settings.txt"));
    }

    #[test]
    fn test_state_path_returns_some_when_config_exists() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let path = state_path();
        assert!(path.is_some());
        assert!(path.unwrap().ends_with("window_state.txt"));
    }

    // ========== dark_mode persistence tests ==========

    #[test]
    fn test_dark_mode_default_inherits_os_dark() {
        force_os_dark_mode(true);
        assert!(AppSettings::default().dark_mode);
        reset_os_dark_mode();
    }

    #[test]
    fn test_dark_mode_default_inherits_os_light() {
        force_os_dark_mode(false);
        assert!(!AppSettings::default().dark_mode);
        reset_os_dark_mode();
    }

    #[test]
    fn test_settings_round_trip_dark_mode_true() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            allow_remote_images: false,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        save_app_settings(&settings).expect("save");
        let loaded = load_app_settings();
        assert!(loaded.dark_mode);
    }

    #[test]
    fn test_settings_round_trip_dark_mode_false() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            allow_remote_images: false,
            dark_mode: false,
            theme: Theme::Light,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Auto,
        };
        save_app_settings(&settings).expect("save");
        let loaded = load_app_settings();
        assert!(!loaded.dark_mode);
    }

    #[test]
    fn test_settings_missing_dark_mode_inherits_os_dark() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        force_os_dark_mode(true);
        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        // File with only allow_remote_images — no dark_mode line
        fs::write(&settings_path, "allow_remote_images=0\n").expect("write");

        let loaded = load_app_settings();
        assert!(loaded.dark_mode); // inherits OS dark mode
        reset_os_dark_mode();
    }

    #[test]
    fn test_settings_missing_dark_mode_inherits_os_light() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        force_os_dark_mode(false);
        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        // File with only allow_remote_images — no dark_mode line
        fs::write(&settings_path, "allow_remote_images=0\n").expect("write");

        let loaded = load_app_settings();
        assert!(!loaded.dark_mode); // inherits OS light mode
        reset_os_dark_mode();
    }

    #[test]
    fn test_settings_dark_mode_zero_is_false() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "dark_mode=0\n").expect("write");

        let loaded = load_app_settings();
        assert!(!loaded.dark_mode);
    }

    // ========== MermaidTheme Tests ==========

    #[test]
    fn test_mermaid_theme_resolve_auto_dark() {
        assert_eq!(MermaidTheme::Auto.resolve(true), MermaidTheme::Dark);
    }

    #[test]
    fn test_mermaid_theme_resolve_auto_light() {
        assert_eq!(MermaidTheme::Auto.resolve(false), MermaidTheme::Default);
    }

    #[test]
    fn test_mermaid_theme_resolve_explicit_passthrough() {
        assert_eq!(MermaidTheme::Dark.resolve(false), MermaidTheme::Dark);
        assert_eq!(MermaidTheme::Default.resolve(true), MermaidTheme::Default);
        assert_eq!(MermaidTheme::Forest.resolve(true), MermaidTheme::Forest);
        assert_eq!(MermaidTheme::Neutral.resolve(false), MermaidTheme::Neutral);
    }

    #[test]
    fn test_mermaid_theme_name() {
        assert_eq!(MermaidTheme::Dark.theme_name(), "dark");
        assert_eq!(MermaidTheme::Default.theme_name(), "default");
        assert_eq!(MermaidTheme::Forest.theme_name(), "forest");
        assert_eq!(MermaidTheme::Neutral.theme_name(), "neutral");
    }

    #[test]
    #[should_panic(expected = "MermaidTheme::Auto must be resolved before calling theme_name")]
    fn test_mermaid_theme_name_panics_on_auto() {
        let _ = MermaidTheme::Auto.theme_name();
    }

    #[test]
    fn test_mermaid_theme_bg_fill() {
        assert_eq!(MermaidTheme::Dark.bg_fill(), [20, 20, 20, 255]);
        assert_eq!(MermaidTheme::Default.bg_fill(), [255, 255, 255, 255]);
        assert_eq!(MermaidTheme::Forest.bg_fill(), [255, 255, 255, 255]);
        assert_eq!(MermaidTheme::Neutral.bg_fill(), [255, 255, 255, 255]);
    }

    #[test]
    #[should_panic(expected = "MermaidTheme::Auto must be resolved before calling bg_fill")]
    fn test_mermaid_theme_bg_fill_panics_on_auto() {
        let _ = MermaidTheme::Auto.bg_fill();
    }

    #[test]
    fn test_mermaid_theme_journey_text_fill() {
        assert_eq!(MermaidTheme::Dark.journey_text_fill(), "#ccc");
        assert_eq!(MermaidTheme::Default.journey_text_fill(), "#333");
        assert_eq!(MermaidTheme::Forest.journey_text_fill(), "#333");
        assert_eq!(MermaidTheme::Neutral.journey_text_fill(), "#333");
    }

    #[test]
    #[should_panic(
        expected = "MermaidTheme::Auto must be resolved before calling journey_text_fill"
    )]
    fn test_mermaid_theme_journey_text_fill_panics_on_auto() {
        let _ = MermaidTheme::Auto.journey_text_fill();
    }

    #[test]
    fn test_mermaid_theme_settings_roundtrip() {
        for theme in MermaidTheme::ALL {
            let s = theme.as_setting();
            let parsed = MermaidTheme::from_setting(s);
            assert_eq!(parsed, theme, "roundtrip failed for {s}");
        }
    }

    #[test]
    fn test_mermaid_theme_from_setting_unknown_defaults_to_auto() {
        assert_eq!(MermaidTheme::from_setting("bogus"), MermaidTheme::Auto);
        assert_eq!(MermaidTheme::from_setting(""), MermaidTheme::Auto);
    }

    #[test]
    #[cfg(target_os = "windows")]
    fn test_config_dir_falls_back_to_xdg_when_appdata_unset() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::set("XDG_CONFIG_HOME", temp.path().to_string_lossy().as_ref());
        let _guard_home = EnvGuard::unset("HOME");

        let dir = config_dir().expect("should resolve via XDG_CONFIG_HOME");
        assert!(dir.ends_with("mdmdview"));
    }

    #[test]
    #[cfg(target_os = "windows")]
    fn test_config_dir_falls_back_to_home_when_appdata_and_xdg_unset() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let _guard_appdata = EnvGuard::unset("APPDATA");
        let _guard_xdg = EnvGuard::unset("XDG_CONFIG_HOME");
        let _guard_home = EnvGuard::set("HOME", temp.path().to_string_lossy().as_ref());

        let dir = config_dir().expect("should resolve via HOME");
        assert!(dir.ends_with(".config/mdmdview") || dir.ends_with(".config\\mdmdview"));
    }

    #[test]
    fn test_mermaid_theme_from_setting_case_insensitive() {
        assert_eq!(MermaidTheme::from_setting("DARK"), MermaidTheme::Dark);
        assert_eq!(MermaidTheme::from_setting("Forest"), MermaidTheme::Forest);
        assert_eq!(
            MermaidTheme::from_setting(" neutral "),
            MermaidTheme::Neutral
        );
    }

    #[test]
    fn test_mermaid_theme_label() {
        assert_eq!(MermaidTheme::Auto.label(), "Auto");
        assert_eq!(MermaidTheme::Dark.label(), "Dark");
        assert_eq!(MermaidTheme::Default.label(), "Default");
        assert_eq!(MermaidTheme::Forest.label(), "Forest");
        assert_eq!(MermaidTheme::Neutral.label(), "Neutral");
    }

    #[test]
    fn test_settings_persistence_mermaid_theme() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, _config_dir) = set_config_env(temp.path());

        let settings = AppSettings {
            allow_remote_images: false,
            dark_mode: true,
            theme: Theme::Dark,
            centered_layout: false,
            center_width: CenterWidth::Medium,
            background_override: None,
            mermaid_theme: MermaidTheme::Forest,
        };
        save_app_settings(&settings).expect("save");
        let loaded = load_app_settings();
        assert_eq!(loaded.mermaid_theme, MermaidTheme::Forest);
    }

    #[test]
    fn test_settings_missing_mermaid_theme_defaults_to_auto() {
        let _lock = env_lock();
        let temp = TempDir::new().expect("temp dir");
        let (_guard, config_dir) = set_config_env(temp.path());

        fs::create_dir_all(&config_dir).expect("create config dir");
        let settings_path = config_dir.join("settings.txt");
        fs::write(&settings_path, "dark_mode=1\n").expect("write");

        let loaded = load_app_settings();
        assert_eq!(loaded.mermaid_theme, MermaidTheme::Auto);
    }
}
