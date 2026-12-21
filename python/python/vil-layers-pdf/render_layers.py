import json
import re
import sys
from html import escape

LAYER_COUNT = 3
LAYER_TITLES = ["Layer 0  Base", "Layer 1  Numbers / Symbols  (hold ' )", "Layer 2  F-keys / Media / Arrows  (hold Tab)"]

PAGE_WIDTH_MM = 210
PAGE_HEIGHT_MM = 297
KEY_SIZE_MM = 16
KEY_GAP_MM = 1.6
KEY_PITCH_MM = KEY_SIZE_MM + KEY_GAP_MM
HALF_SPLIT_MM = 14
THUMB_DROP_MM = 3
TITLE_HEIGHT_MM = 8
LAYER_SPACING_MM = 10

MOD_NAMES = {"CTL": "Ctrl", "ALT": "Opt", "SFT": "Shift", "GUI": "Cmd"}

KEY_LABELS = {
    "QUOTE": "'", "SCOLON": ";", "COMMA": ",", "DOT": ".", "SLASH": "/",
    "LBRACKET": "[", "RBRACKET": "]", "BSLASH": "\\", "GRAVE": "`",
    "MINUS": "-", "EQUAL": "=", "ESCAPE": "Esc", "SPACE": "Space",
    "TAB": "Tab", "BSPACE": "Bksp", "ENTER": "Enter", "NO": "",
    "PGDOWN": "PgDn", "PGUP": "PgUp", "HOME": "Home", "END": "End",
    "LEFT": "←", "DOWN": "↓", "UP": "↑", "RIGHT": "→",
    "LSHIFT": "Shift", "RSHIFT": "Shift",
    "BTN1": "L-Click", "BTN2": "R-Click",
    "MS_L": "Ms ←", "MS_D": "Ms ↓", "MS_U": "Ms ↑", "MS_R": "Ms →",
    "MSTP": "Stop", "MUTE": "Mute", "VOLD": "Vol-", "VOLU": "Vol+",
    "MPLY": "Play", "MPRV": "Prev", "MNXT": "Next",
    "SLEP": "Sleep", "BRIU": "Bri+", "BRID": "Bri-",
    "QK_BOOT": "Boot",
}


SHIFTED_LABELS = {
    "1": "!", "2": "@", "3": "#", "4": "$", "5": "%",
    "6": "^", "7": "&", "8": "*", "9": "(", "0": ")",
    "'": '"', ";": ":", ",": "<", ".": ">", "/": "?",
    "[": "{", "]": "}", "\\": "|", "`": "~", "-": "_", "=": "+",
}
SHIFTED_LABEL_OFFSET_Y_MM = 5
TAP_BELOW_SHIFTED_OFFSET_Y_MM = 10.5


def basic_label(keycode):
    name = keycode.removeprefix("KC_")
    return KEY_LABELS.get(name, name)


def key_labels(keycode):
    """Return (tap_label, hold_label)."""
    if keycode == "KC_TRNS":
        return "", ""
    shifted = re.fullmatch(r"[LR]SFT\((\w+)\)", keycode)
    if shifted:
        label = basic_label(shifted.group(1))
        return SHIFTED_LABELS.get(label, "Shift+" + label), ""
    mod_tap = re.fullmatch(r"[LR](CTL|ALT|SFT|GUI)_T\((\w+)\)", keycode)
    if mod_tap:
        return basic_label(mod_tap.group(2)), MOD_NAMES[mod_tap.group(1)]
    layer_tap = re.fullmatch(r"LT(\d+)\((\w+)\)", keycode)
    if layer_tap:
        return basic_label(layer_tap.group(2)), "L" + layer_tap.group(1)
    if re.fullmatch(r"KC_\w+|QK_\w+", keycode):
        return basic_label(keycode), ""
    return keycode.replace("KC_", ""), ""


def layer_activator(keycode):
    match = re.fullmatch(r"(?:LT(\d+)\(\w+\)|MO\((\d+)\))", keycode)
    return int(match.group(1) or match.group(2)) if match else None


def key_positions():
    """Yield (matrix_row, matrix_col, x_mm, y_mm) for every physical key, relative to layer origin."""
    right_half_x_mm = 5 * KEY_PITCH_MM - KEY_GAP_MM + HALF_SPLIT_MM
    for half_index, half_x_mm in enumerate([0, right_half_x_mm]):
        for row in range(3):
            for col in range(5):
                yield half_index * 4 + row, col, half_x_mm + col * KEY_PITCH_MM, row * KEY_PITCH_MM
        thumb_y_mm = 3 * KEY_PITCH_MM + THUMB_DROP_MM
        first_thumb_col = 3 if half_index == 0 else 0
        for col in range(2):
            yield half_index * 4 + 3, col, half_x_mm + (first_thumb_col + col) * KEY_PITCH_MM, thumb_y_mm


def font_size_mm(label):
    return {1: 5.5, 2: 4.6, 3: 4.2, 4: 3.8, 5: 3.4, 6: 3.0, 7: 2.8}.get(len(label), 2.2)


def render_key(x_mm, y_mm, tap, hold, is_held_layer_key, is_transparent):
    if is_held_layer_key:
        fill, text_color, tap, hold = "#333", "#fff", "held", ""
    elif is_transparent:
        fill, text_color = "#eee", "#000"
    else:
        fill, text_color = "#fff", "#000"
    parts = [f'<rect x="{x_mm:.2f}" y="{y_mm:.2f}" width="{KEY_SIZE_MM}" height="{KEY_SIZE_MM}" rx="1.8" '
             f'fill="{fill}" stroke="#555" stroke-width="0.3"/>']
    center_x_mm = x_mm + KEY_SIZE_MM / 2
    tap_y_mm = y_mm + KEY_SIZE_MM / 2 + (0 if hold else font_size_mm(tap) * 0.35)
    shifted = SHIFTED_LABELS.get(tap, "")
    if shifted:
        tap_y_mm = y_mm + TAP_BELOW_SHIFTED_OFFSET_Y_MM
        parts.append(f'<text x="{center_x_mm:.2f}" y="{y_mm + SHIFTED_LABEL_OFFSET_Y_MM:.2f}" font-size="3.6" '
                     f'fill="#444" text-anchor="middle">{escape(shifted)}</text>')
    if tap:
        parts.append(f'<text x="{center_x_mm:.2f}" y="{tap_y_mm:.2f}" font-size="{font_size_mm(tap)}" '
                     f'fill="{text_color}" text-anchor="middle">{escape(tap)}</text>')
    if hold:
        parts.append(f'<text x="{center_x_mm:.2f}" y="{y_mm + KEY_SIZE_MM - 2.2:.2f}" font-size="2.8" '
                     f'fill="#666" text-anchor="middle">{escape(hold)}</text>')
    return "".join(parts)


def render_layer(layout, layer_index, origin_x_mm, origin_y_mm):
    parts = [f'<text x="{origin_x_mm:.2f}" y="{origin_y_mm + 5:.2f}" font-size="5" font-weight="bold">'
             f'{escape(LAYER_TITLES[layer_index])}</text>']
    keys_y_mm = origin_y_mm + TITLE_HEIGHT_MM
    for row, col, x_mm, y_mm in key_positions():
        keycode = layout[layer_index][row][col]
        tap, hold = key_labels(keycode)
        is_held = layer_index > 0 and layer_activator(layout[0][row][col]) == layer_index
        parts.append(render_key(origin_x_mm + x_mm, keys_y_mm + y_mm, tap, hold, is_held, keycode == "KC_TRNS"))
    return "\n".join(parts)


def render_page(layout):
    board_width_mm = 10 * KEY_PITCH_MM - 2 * KEY_GAP_MM + HALF_SPLIT_MM
    layer_height_mm = TITLE_HEIGHT_MM + 4 * KEY_PITCH_MM + THUMB_DROP_MM
    content_height_mm = LAYER_COUNT * layer_height_mm + (LAYER_COUNT - 1) * LAYER_SPACING_MM
    origin_x_mm = (PAGE_WIDTH_MM - board_width_mm) / 2
    first_origin_y_mm = (PAGE_HEIGHT_MM - content_height_mm) / 2
    layers = [render_layer(layout, i, origin_x_mm, first_origin_y_mm + i * (layer_height_mm + LAYER_SPACING_MM))
              for i in range(LAYER_COUNT)]
    legend = (f'<text x="{origin_x_mm:.2f}" y="{PAGE_HEIGHT_MM - 10}" font-size="3" fill="#666">'
              'Small grey text = action when held. Blank grey = transparent (falls through to base). '
              'Blank white = does nothing. Dark = layer key being held.</text>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="{PAGE_WIDTH_MM}mm" height="{PAGE_HEIGHT_MM}mm" '
            f'viewBox="0 0 {PAGE_WIDTH_MM} {PAGE_HEIGHT_MM}" font-family="Helvetica, Arial, sans-serif">\n'
            + "\n".join(layers) + "\n" + legend + "\n</svg>\n")


def main():
    input_path, output_path = sys.argv[1], sys.argv[2]
    with open(input_path) as input_file:
        layout = json.load(input_file)["layout"]
    with open(output_path, "w") as output_file:
        output_file.write(render_page(layout))


if __name__ == "__main__":
    main()
