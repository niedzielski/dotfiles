import webbrowser

import sublime_plugin

# the module, not its class, which Sublime would register twice.
from Default import open_context_url


# for ctrl+click, since a mouse binding runs only one command.
class OpenUrlOrGotoDefinitionCommand(sublime_plugin.TextCommand):
    def run(self, edit, event):
        # a ctrl+drag selects text and opens nothing.
        if any(not region.empty() for region in self.view.sel()):
            return
        url = open_context_url.OpenContextUrlCommand(self.view).find_url(event)
        if url:
            webbrowser.open_new_tab(url)
        else:
            self.view.window().run_command('goto_definition')

    def want_event(self):
        return True
