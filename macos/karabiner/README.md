[dotfiles](../../README.md) › macOS › Karabiner

# My 36-key layout on the MacBook

I use a Piantor every day. Like my Corne, it has six thumb keys. On the MacBook, the space bar stands in for both inner thumbs. Tap it for Return, hold it for Command. The two Command and two Option keys take the other four jobs.

**[Find a character or shortcut](https://github.com/eduarbo/qmk_userspace/blob/main/users/eduarbo/README.md#find-a-key)** · [All layer maps](https://github.com/eduarbo/qmk_userspace/blob/main/users/eduarbo/README.md#layers) · [App-specific rules](#app-specific-rules)

<picture>
  <source media="(max-width: 600px)" srcset="docs/macbook-mobile.svg">
  <img src="docs/macbook.svg" alt="Physical MacBook keycaps with printed labels, tap actions and hold actions.">
</picture>

On each highlighted key the small top label is the **printed keycap**, the center is the **tap**, and the bottom is the **hold**. A single action applies on press.

## Layers

| I want… | Hold these printed MacBook keys |
| --- | --- |
| Symbols · digits, punctuation and arrows | **Right ⌘** |
| Super · browser, screenshot and window shortcuts | **Left ⌥** |
| Hyper · [my app launcher](../hammerspoon/README.md#app-launcher) | **Left ⌥ + right ⌘**, either order, then tap a letter |
| FN · function keys, media and brightness | **Left ⌥ first**, then the **space bar** or **right ⌥** |

**Everyday Shift is under my left thumb.** Hold the printed **left ⌘** and tap a letter for a capital. For shifted punctuation, hold **right ⌘** for Symbols, add **left ⌘** for Shift, then tap `U` / `I` for `{` / `}` or `B` for `_`. On the split, those same thumbs hold Tab and Space.

### MacBook rollover and Shift

My built-in keyboard sometimes drops a key when several are held together. Karabiner can only remap the events it receives. If a Symbols chord hits that rollover limit, I keep **right ⌘** held and use **A** or **;** in place of **left ⌘**. The same key still gives me an accent when tapped.

- **Type ñ** on the U.S. input layout. Hold **right ⌘**, tap **;**, release **right ⌘**, then type **N**.
- **Recover a dropped underscore**. Hold **right ⌘** and **;**, tap **B**, then release both. For the other hand, hold **A** in place of **;** and tap **U** for **{**.

<picture>
  <source media="(prefers-reduced-motion: reduce)" srcset="https://raw.githubusercontent.com/eduarbo/qmk_userspace/main/docs/symbols-tap-hold.svg">
  <source media="(max-width: 600px)" srcset="https://raw.githubusercontent.com/eduarbo/qmk_userspace/main/docs/gestures/macbook-symbols-mobile.gif">
  <img src="https://raw.githubusercontent.com/eduarbo/qmk_userspace/main/docs/gestures/macbook-symbols.gif" alt="On a MacBook, hold right Command. Tap semicolon, release the layer and tap N for ñ. Hold right Command and semicolon, then tap B for underscore.">
</picture>

Both holds send left Shift. On the base, the printed **Caps Lock** and **quote** keys are extra left and right Shift keys. The [shared Symbols guide](https://github.com/eduarbo/qmk_userspace/blob/main/users/eduarbo/README.md#macbook-rollover-and-shift) shows the tap/hold diagram and character lookup.

### What changes on the laptop

- **Caps.** Symbols + `Z` toggles macOS Caps Lock. The splits use QMK Caps Word there.
- **Raycast.** Tap the printed **right ⌥** to send **F16**, my Raycast shortcut. On the Piantor, tap the right outer thumb.
- **Thumb shortcuts.** Hold the **space bar** and tap **left ⌘** to send ⌘Space. Hold **right ⌘** and tap the **space bar** to send ⌘Return.
- **Profiles.** Both Default profiles contain the layout. The one labeled “disable built-in kbd” also disables the laptop keyboard when a matching Corne, Piantor or Flan36 is connected. **Empty** has no custom rules.
- **External keyboards.** Firmware settings, Winux and Gamepad live on the QMK boards. Karabiner's Super rule also handles `Q A Z X C V B` from those boards, so the screenshot and app-switching shortcuts work when I plug a split into my Mac.

## App-specific rules

**Emacs-style editing** works everywhere except editors, terminals, games, virtual
machines, remote desktops and X11 apps:

| Shortcut | Action |
| --- | --- |
| `⌃W` / `⌃U` / `⌃D` | Delete the previous word / to line start / to line end |
| `⌃B` / `⌃F` | Move one word back / forward |
| `⌃⌫` | Delete forward |

**Civilization V** gets a one-handed layer on every keyboard while the game is in front:

| Key | Sends | Key | Sends |
| --- | --- | --- | --- |
| `Q` | `⌫` | `F` | `.` (next unit) |
| `W` | `Home` (previous city) | `G` | `M` (move) |
| `R` | `End` (next city) | `Z` | `F` (fortify) |
| `T` | `U` (upgrade) | `X` | `H` (heal) |
| `S` | `,` (previous unit) | `C` | `S` (set up artillery) |
| `D` | `F3` | `V` | `⌃A` (attack) |

Tapping right ⌘ sends `⇧Return` (next turn).

## Development

From `macos/karabiner`, use the Node version in [.node-version](.node-version) and install dependencies with `npm ci`. The TypeScript [rules and profile order](config/karabiner.ts) generate the checked-in JSON.

| Command | Does |
| --- | --- |
| `npm run build` | Generates `json/` and deploys it to Karabiner |
| `npm test` | Runs the tests, including parity with the QMK userspace |
| `npm run docs` | Redraws both MacBook maps from the YAML legends and JSON positions |
| `npm run prettier` | Formats the sources |

- **Deploy:** the build copies `json/karabiner.json` to `~/.config/karabiner` and keeps the
  profile selected in Karabiner's menu; Karabiner reloads it on its own. Edit the TypeScript,
  not Karabiner's settings, because the next build replaces them.
- **Parity test:** it compares the thirty finger-key positions on Base, Symbols and FN. It reads `~/dev/eduarbo/qmk_userspace` (set `QMK_USERSPACE` for another
  path) and is skipped when that checkout is missing. Run it after changing either side.
- **Rule order:** Karabiner uses the first rule that matches, so app-specific and chord rules
  come before the base layer in `config/karabiner.ts`.
