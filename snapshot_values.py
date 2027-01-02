# Saves this week's player values into value_history.js, which the career charts read.
# It opens the built site the same way a first-time visitor would, so the numbers match what people see.
# Run by GitHub: python snapshot_values.py site
import datetime, functools, http.server, json, os, sys, threading

FILE = "value_history.js"
PREFIX = "window.DYNASTY_VALUES="

history = {}
if os.path.exists(FILE):
    with open(FILE) as f:
        history = json.loads(f.read().strip().removeprefix(PREFIX).removesuffix(";"))

today = datetime.date.today()
if history and (today - datetime.date.fromisoformat(max(history))).days < 7:
    print("Values were recorded in the last 7 days. Nothing to do.")
    sys.exit(0)

from playwright.sync_api import sync_playwright

class Quiet(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *args):
        pass

server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), functools.partial(Quiet, directory=sys.argv[1]))
threading.Thread(target=server.serve_forever, daemon=True).start()

with sync_playwright() as p:
    browser = p.chromium.launch()
    page = browser.new_page()
    page.goto(f"http://127.0.0.1:{server.server_port}/index.html")
    # wait for Sleeper's players to load, then give votes a moment to arrive
    page.wait_for_function("typeof all !== 'undefined' && !!all && P.filter(x => x.p != 'PICK').length > 200", timeout=120000)
    page.wait_for_timeout(15000)
    values = page.evaluate("Object.fromEntries(P.filter(x => x.p != 'PICK' && x.v >= 50).map(x => [x.sid, Math.round(x.v)]))")
    browser.close()
server.shutdown()

if len(values) < 150:
    sys.exit(f"Only {len(values)} values found, so nothing was saved.")
history[today.isoformat()] = values
with open(FILE, "w") as f:
    f.write(PREFIX + json.dumps(history, separators=(",", ":")) + ";\n")
print(f"Recorded {len(values)} player values for {today}.")
