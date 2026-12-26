import os

from kitty.tabs import SpecialWindow
from kittens.tui.handler import result_handler


def main(args):
    pass


@result_handler(no_ui=True)
def handle_result(args, answer, target_window_id, boss):
    window = boss.window_id_map.get(target_window_id)

    if window is None:
        return

    tab = window.tabref()

    if tab is None:
        return

    env, data = boss.process_stdin_source(
        window, "@ansi_wrap"
    )
    data = data.replace(b"\r\n", b"\n").replace(b"\r", b"\n")

    cmd = [
        "nvim",
        "-u", "NONE",
        "-i", "NONE",
        "-n",
        "-",
        "-c",
        "source " + os.path.expanduser("~/.config/kitty/scrollback.vim"),
    ]

    tab.new_special_window(
        SpecialWindow(
            cmd,
            stdin=data,
            env=env,
            cwd=window.cwd_of_child,
            override_title=window.title,
            overlay_for=window.id,
            overlay_behind=True,
        ),
        copy_colors_from=window,
    )
