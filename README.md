# ![Traynard](assets/logo.png) Traynard

[[简体中文](docs/README.zh_CN.md)]

Traynard is a Windows desktop utility for minimizing any application window to the system tray, A.K.A. "notification area". The project is inspired by [Traymond](https://github.com/fcFn/traymond) and completely rewritten in Lazarus (free pascal). The original project (Traymond 增强版) code can be accessed from the [traymond](https://github.com/tabris17/traynard/tree/traymond) branch.

![Popup Menu](docs/screenshot-popup-menu.png)

## Features

- **Global hotkeys**: minimize the foreground window to a tray icon or the tray menu, restore the last/all windows, toggle "Always on Top", toggle auto-minimize, toggle custom rules, and open/close the main window.
- **Extended system menu**: add "Minimize to Tray Icon", "Minimize to Tray Menu" and "Always on Top" to the system menu of every window.
- **Auto-minimize**: mark individual windows so that minimizing them sends them to the system tray.
- **Custom rules**: match windows by title, window class and application path using equals, contains, starts with, ends with, regex match or "any"; trigger on window creation, title change, minimizing, a per-rule hotkey or deactivation. Each rule can set its own minimize position, notification behavior and hotkey. Rules triggered on window creation can wait a configurable delay (0–99 seconds) before matching the window again with its latest title, class and path.
- **Launcher**: define commands to run automatically at startup, manually or via hotkey, and automatically minimize the windows created by these processes (including multi-process applications).
- **Tray management**: minimize windows to the Traynard tray menu or to separate tray icons, and group tray items by application.
- **Notifications**: notify when a window is minimized to the tray.
- **Always-on-top highlight**: draw a colored border around windows marked as "Always on Top".
- **Startup options**: start with Windows, optionally as administrator; optionally show the main window on startup.
- **Multi-language support**: English, 日本語, 简体中文, 香港繁體, 臺灣正體.

## Installation

Download from the [Releases](https://github.com/tabris17/traynard/releases/latest) page. Traynard requires 64-bit Windows. Three packages are provided:

1. **Installer** (`traynard-setup.exe`): installs Traynard with Start Menu (and optionally desktop) shortcuts. User data is stored in the user's **AppData** folder.
2. **Portable** (`traynard-portable.zip`): extract it any location and run **traynard.exe**. Configuration data is stored in the **data** folder within the program directory.
3. **Standalone** (`traynard-standalone.zip`): a single executable file. User data is stored in the user's **AppData** folder.

It can also be installed via **[scoop](https://scoop.sh/)** command:

```cmd
scoop install https://github.com/tabris17/traynard/releases/latest/download/traynard.json
```

## Usage

By default, the hotkey **"Shift + Win + Z"** minimizes the foreground window to a tray icon, just like the original Traymond. Hotkeys can be customized, cleared or bound to other actions in the settings.

Left-click the Traynard tray icon to restore the last minimized window, double-click it to open the main window, or right-click it to open the tray menu.

You can choose whether to minimize a window to a new tray icon or to a **Traynard** main icon popup menu item, either globally ("Default minimize to") or individually per rule and launch entry.

Traynard provides the following methods for minimizing windows:

1. Global hotkeys
2. Main dashboard for window management
3. Extended system menu of the target window
4. Mark the window as "**Auto-minimize**"
5. Custom rules
6. Launcher

### Rules

A rule matches a window by its **Window Title**, **Window Class** and **Application Path** (each with equals, contains, starts with, ends with, regex match or "any"). It can trigger on:

- **Window creation**: as soon as the window opens. Click **Delay** to wait 0–99 seconds before matching; when the delay expires, the window is matched again using its latest title, class and path.
- **Window title change**: when the title changes and matches the rule.
- **Window minimizing**: when you minimize the window.
- **Hotkey**: when you press the hotkey set in the rule.
- **Window deactivated**: when you switch to another window.

Each rule can specify where to minimize the window (**Tray Menu**, **Tray Icon** or follow global settings) and whether to show a notification (**Never**, **First-time only**, **Always** or follow global settings).

### Launcher

Launch entries define a command (executable, arguments and working directory) and how it is launched: **Automatic** (when Traynard starts), **Manual** (from the tray menu) or by **Hotkey**. Windows created by the launched processes are minimized to the tray according to the entry's "Trigger On" options (window creation, minimizing, deactivated), with an option to support multi-process applications.

### Options

The Options page lets you configure autorun at system startup (optionally as administrator), showing the main window on startup, tray menu/icon grouping, notifications, the always-on-top highlight border, the default minimize position, language, global hotkeys, system menu items, and the enabling of auto-minimize, custom rules (including applying rules to existing windows at startup) and the launcher.

## Screenshot

![Main](docs/screenshot-main.png)

![Rules](docs/screenshot-rules.png)

![Launcher](docs/screenshot-launcher.png)

![Options](docs/screenshot-options.png)

## Known Issues

1. Unable to operate the windows of **UWP** applications.
2. Unable to operate the windows of applications running as administrator, unless traynard is also run as administrator.
3. When "**Extended system menu**" is enabled, the following applications have compatibility issues:
   - Microsoft Edge
4. Extended system menu does not support 32-bit applications.
