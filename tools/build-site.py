# SPDX-License-Identifier: GPL-3.0-or-later
"""Run python3 tools/build-site.py to build _site/ for GitHub Pages.

Edit the named paragraphs and source blocks in README.org and TUTORIAL.org.
docs/index.html supplies the layout and the illustrative conversation.
Only the referenced video and the rendered page go into the Pages artifact.
"""

import re
from html import escape
from pathlib import Path
from shutil import copyfile

ROOT = Path(__file__).resolve().parents[1]
DOCS = ROOT / "docs"
OUT = ROOT / "_site"
REPO = "https://github.com/hsaliak/emagent"


def excerpt(name, org):
    """Read one named Org paragraph or literal Elisp block. Never evaluate it."""
    parts = re.split(rf"(?im)^#\+name: +{re.escape(name)}[ \t]*\n", org)
    if len(parts) != 2:
        raise ValueError(f"Expected exactly one Org excerpt named {name}")
    text = parts[1]
    if name.startswith("config-"):
        block = re.match(r"(?ims)^#\+begin_src emacs-lisp[^\n]*\n(.+?)\n#\+end_src$", text)
        if not block or not block[1].strip():
            raise ValueError(f"Missing emacs-lisp block for {name}")
        return escape(block[1])
    paragraph = " ".join(text.partition("\n\n")[0].split())
    if not paragraph or paragraph.startswith(("#", "* ")):
        raise ValueError(f"Missing paragraph for {name}")
    html = re.sub(r"~([^~]+)~", r"<code>\1</code>", escape(paragraph))
    return re.sub(r"\[\[\*Agents\]\[([^]]+)\]\]",
                  rf'<a class="textlink" href="{REPO}#agents">\1</a>', html)


def build():
    readme = (ROOT / "README.org").read_text(encoding="utf-8")
    tutorial = (ROOT / "TUTORIAL.org").read_text(encoding="utf-8")
    template = (DOCS / "index.html").read_text(encoding="utf-8")
    videos = re.findall(r"\[\[file:docs/(media/[\w.-]+\.mp4)\]", readme)
    if len(videos) != 1:
        raise ValueError("Expected one walkthrough MP4 link in README.org")
    video = videos[0]

    def render(match):
        name = match[1]
        return video if name == "video" else excerpt(name, readme + "\n\n" + tutorial)

    page = re.sub(r"\{\{([\w-]+)\}\}", render, template)
    (OUT / "media").mkdir(parents=True, exist_ok=True)
    copyfile(DOCS / video, OUT / video)
    (OUT / "index.html").write_text(page, encoding="utf-8")


if __name__ == "__main__":
    build()
