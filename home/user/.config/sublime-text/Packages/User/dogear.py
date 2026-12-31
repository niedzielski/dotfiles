import json
import os
from pathlib import Path

import sublime
import sublime_plugin

cache = Path(sublime.cache_path()).parent / 'dogear.json'
max_files = 1_000

# IDs of tabs that loaded in the background, where Sublime can't scroll yet.
waiting = set()


# Sublime only remembers where you were in files that are still open.
class Dogear(sublime_plugin.EventListener):
    def on_load(self, view):
        # a timeout, since Sublime jumps to a line, if any, just after this.
        sublime.set_timeout(lambda: restore(view))

    def on_activated(self, view):
        if view.id() in waiting:
            sublime.set_timeout(lambda: restore(view))

    def on_pre_close(self, view):
        waiting.discard(view.id())
        path = view.file_name()
        sheet = view.sheet()
        # a preview, or a tab that was never shown, isn't a visit.
        if not path or not sheet or sheet.is_transient() or not is_shown(view):
            return
        files = read_files()
        # the last closed goes last, and the first are forgotten.
        files.pop(path, None)
        files[path] = {
            # characters, since pixels change with the font and window.
            'top': view.layout_to_text(view.viewport_position()),
            'cursor': view.sel()[0].b if view.sel() else 0,
        }
        write_files(dict(list(files.items())[-max_files:]))


def is_shown(view):
    # asking also updates the layout, which is wrong just after a load.
    return view.viewport_extent()[0] > 0


def read_files():
    try:
        return json.loads(cache.read_text())
    except FileNotFoundError:
        return {}


def restore(view):
    if not view.is_valid():
        return
    if not is_shown(view):
        waiting.add(view.id())
        return
    waiting.discard(view.id())
    file = read_files().get(view.file_name())
    # don't undo a jump, such as to a search result.
    if not file or list(view.sel()) != [sublime.Region(0)]:
        return
    view.sel().clear()
    view.sel().add(min(file['cursor'], view.size()))
    _, y = view.text_to_layout(min(file['top'], view.size()))
    view.set_viewport_position((0, y), animate=False)


def write_files(files):
    # replaced in one step, so a crash can't leave half a file.
    tmp = cache.with_suffix('.tmp')
    tmp.write_text(json.dumps(files, indent=2))
    os.replace(tmp, cache)
