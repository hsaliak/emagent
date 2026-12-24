# SPDX-License-Identifier: GPL-3.0-or-later
"""Run python3 tools/build-site.py to build _site/ for GitHub Pages.

Edit the named paragraphs and source blocks in README.org and TUTORIAL.org.
docs/index.html supplies the layout and the illustrative conversation.
Install Pandoc 3 to render the Org guides. No generated HTML is committed.
"""

import re
import subprocess
from html.parser import HTMLParser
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
                  rf'<a class="textlink" href="readme.html#agents">\1</a>', html)


# Source, output path, navigation label, page heading.
GUIDES = [
    ("README.org", "readme.html", "README", "emagent"),
    ("TUTORIAL.org", "tutorial.html", "Tutorial", "Your first chat"),
    ("docs/emagent.org", "manual.html", "Manual", "User manual"),
    ("docs/keybindings.org", "keybindings.html", "Keybindings", "Keybindings"),
    ("docs/mcp.org", "mcp.html", "MCP servers", "MCP servers"),
    ("CHANGELOG.org", "changelog.html", "Changelog", "Changelog"),
]


def heading_id(title):
    """Return the id that pandoc gives a heading with TITLE."""
    slug = re.sub(r"[^\w\s.-]", "", title.lower()).strip()
    return re.sub(r"\s+", "-", slug)


def web_links(org, video):
    """Adapt Org links for the flat Pages directory without editing the sources."""
    # Pandoc's Org reader leaves [[*Heading]] links unresolved.
    org = re.sub(r"\[\[\*([^]]+)\]\[", lambda m: f"[[#{heading_id(m.group(1))}][", org)
    for section in ("Install", "Agents"):
        org = org.replace(f"[[file:README.org][{section}]]",
                          f"[[file:readme.html#{section.lower()}][{section}]]")
    for path, dest, _, _ in GUIDES:
        org = org.replace(f"[[file:{path}]", f"[[file:{dest}]")
        if path.startswith("docs/"):
            org = org.replace(f"[[file:{path.removeprefix('docs/')}]", f"[[file:{dest}]")
    for path in ("AGENTS.md", "docs/README.org"):
        org = org.replace(f"[[file:{path}]", f"[[{REPO}/blob/main/{path}]")
    org = org.replace("=TUTORIAL.org=", "[[file:tutorial.html][the tutorial]]")
    org = org.replace(f"[[file:docs/{video}]", f"[[file:{video}]")
    # Serve the tracked video instead of GitHub's README-only attachment.
    return re.sub(r"(?m)^https://github.com/user-attachments/assets/[\w-]+$",
                  f'#+html: <video controls preload="none" playsinline src="{video}"></video>', org)


def build_guides(home, video):
    """Share the homepage styles, header and footer. Pandoc builds the contents."""
    header, rest = home.split("<!-- Page body -->")
    footer = rest.split("<!-- Shared footer -->")[1].split("</footer>")[0]
    header = header.replace('href="#', 'href="index.html#')
    for path, dest, label, heading in GUIDES:
        links = []
        for _, href, name, _ in GUIDES:
            current = ' aria-current="page"' if href == dest else ''
            links.append(f'<a href="{href}"{current}>{name}</a>')
        org = (ROOT / path).read_text(encoding="utf-8")
        result = subprocess.run(
            ["pandoc", "--from=org", "--to=html5", "--wrap=none",
             "--no-highlight", "--shift-heading-level-by=1", "--toc", "--toc-depth=2",
             "--template", str(DOCS / "guide.html"),
             "-V", f"heading={heading}", "-V", f"source={REPO}/blob/main/{path}",
             "-V", "guides=" + "\n".join(links)],
            input=web_links(org, video), text=True, stdout=subprocess.PIPE, check=True,
        )
        if 'class="spurious-link"' in result.stdout:
            raise ValueError(f"Unresolved Org link in {path}")
        top = re.sub(r"<title>.*?</title>", f"<title>{label} — emagent</title>", header)
        page = top + result.stdout + footer + "</footer></body></html>\n"
        (OUT / dest).write_text(page, encoding="utf-8")


class PageLinks(HTMLParser):
    """Collect anchors and links for the build-time navigation check."""

    def __init__(self, path):
        super().__init__()
        self.ids = set()
        self.links = []
        self.feed(path.read_text(encoding="utf-8"))
        self.close()

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "a" and "href" in attrs:
            self.links.append(attrs["href"])


def check_links():
    pages = {name: PageLinks(OUT / name)
             for name in ["index.html"] + [guide[1] for guide in GUIDES]}
    for name, page in pages.items():
        for link in page.links:
            if link.startswith(("https:", "http:", "mailto:")):
                continue
            dest, _, anchor = link.partition("#")
            dest = dest or name
            if dest in pages and (not anchor or anchor in pages[dest].ids):
                continue
            if dest.startswith("media/") and (OUT / dest).is_file():
                continue
            raise ValueError(f"Broken link in {name}: {link}")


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
    copyfile(DOCS / "media/emagent.svg", OUT / "media/emagent.svg")
    (OUT / "index.html").write_text(page, encoding="utf-8")
    build_guides(page, video)
    check_links()


if __name__ == "__main__":
    build()
