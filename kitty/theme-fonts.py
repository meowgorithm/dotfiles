from kitty.fast_data_types import add_timer, get_options, os_window_font_size
from kitty.fonts import render
from kitty.options.utils import parse_font_spec

LIGHT_REGULAR = parse_font_spec('family=MonoLisaCode wght=450')
LIGHT_BOLD = parse_font_spec('family=MonoLisaCode wght=750')

_active_faces = None
_light = False
_pending = False


def _schedule(boss):
    global _pending
    light = not get_options().background.is_dark
    if _pending or (_active_faces is render.current_faces and _light == light):
        return
    _pending = True
    add_timer(lambda timer_id: _apply(boss), 0.01, False)


def _apply(boss):
    global _active_faces, _light, _pending
    _pending = False
    opts = get_options()
    light = not opts.background.is_dark
    if not light and (_active_faces is not render.current_faces or not _light):
        _active_faces = render.current_faces
        _light = False
        return
    if light:
        opts = opts._replace(font_family=LIGHT_REGULAR, bold_font=LIGHT_BOLD)
    sizes = {window_id: os_window_font_size(window_id) for window_id in boss.os_window_map}
    render.set_font_family(opts)
    _active_faces = render.current_faces
    _light = light
    for window_id, size in sizes.items():
        if size:
            os_window_font_size(window_id, size, True)
            boss.os_window_map[window_id].resize()
    for window in boss.all_windows:
        window.refresh(reload_all_gpu_data=True)


def on_tab_bar_dirty(boss, _window, _data):
    _schedule(boss)
