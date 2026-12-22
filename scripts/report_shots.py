"""Take a picture of each published example report that does not have one yet.

Usage: python3 scripts/report_shots.py [--all]   (--all retakes every picture)
Needs Chrome, plus sips (macOS) or ImageMagick.
"""
import json, os, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
CHROME = os.environ.get("CHROME") or shutil.which("google-chrome") or shutil.which("chromium") or \
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
OUT = "assets/shots"

def slug(key): return re.sub(r"[^a-z0-9]+", "-", key.lower())

def shoot(c):
    png = os.path.join(tempfile.mkdtemp(), "s.png")
    jpg = f"{OUT}/{slug(c['key'])}.jpg"
    # A private profile per run, so this never touches a real browser session.
    cmd = [CHROME, "--headless=new", "--disable-gpu", "--hide-scrollbars", "--no-first-run",
           f"--user-data-dir={tempfile.mkdtemp()}", "--window-size=1280,1000",
           "--virtual-time-budget=8000", f"--screenshot={png}", c["example"]["url"]]
    try:
        subprocess.run(cmd, timeout=50, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    except subprocess.TimeoutExpired:
        pass
    if not os.path.exists(png): return f"missing {c['key']}"
    tool = ["sips", "-s", "format", "jpeg", "-s", "formatOptions", "70", "--resampleWidth", "800", png, "--out", jpg] \
        if shutil.which("sips") else ["convert", png, "-resize", "800x", "-quality", "70", jpg]
    subprocess.run(tool, check=True, stdout=subprocess.DEVNULL)
    return f"ok {c['key']} {os.path.getsize(jpg)//1024}KB"

os.makedirs(OUT, exist_ok=True)
todo = [c for c in json.load(open("data/catalog.json"))["components"] if (c.get("example") or {}).get("url")
        and ("--all" in sys.argv or not os.path.exists(f"{OUT}/{slug(c['key'])}.jpg"))]
with ThreadPoolExecutor(5) as ex:
    for line in ex.map(shoot, todo): print(line)
