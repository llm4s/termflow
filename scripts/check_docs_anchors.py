#!/usr/bin/env python3
"""Check that links to page sections (`#anchor`) in the built docs site exist.

mdbook-linkcheck2 checks links between pages, but not the section part.

Usage: scripts/check_docs_anchors.py <html directory written by mdbook build>
Exits non-zero for a broken link, or if there was nothing to check.
"""

import sys
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit

# mdBook writes these from the other pages, with links that do not resolve from their own path.
GENERATED = {"print.html", "404.html", "toc.html"}


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__()
        self.ids = set()
        self.links = []
        self.feed(path.read_text(encoding="utf-8"))

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        self.ids.update(attrs[key] for key in ("id", "name") if attrs.get(key))
        if tag == "a" and attrs.get("href"):
            self.links.append(attrs["href"])


if len(sys.argv) != 2:
    sys.exit(__doc__)

root = Path(sys.argv[1]).resolve()
pages = {path: Page(path) for path in sorted(root.rglob("*.html")) if path.name not in GENERATED}

checked = broken = 0
for path, page in pages.items():
    for href in page.links:
        url = urlsplit(href)
        if url.scheme or url.netloc or not url.fragment:
            continue
        target = (path.parent / unquote(url.path)).resolve() if url.path else path
        if target.is_dir():
            target /= "index.html"
        if target not in pages:
            # Missing pages are for linkcheck2 to report; the Scaladoc under api/ is added after this check.
            print(f"not checked, page is not in the build: {path.relative_to(root)}: {href}")
            continue
        checked += 1
        if unquote(url.fragment) not in pages[target].ids:
            broken += 1
            print(f"broken: {path.relative_to(root)}: {href}", file=sys.stderr)

print(f"{checked} section links checked on {len(pages)} pages, {broken} broken")
if not checked:
    sys.exit(f"{sys.argv[0]}: no section links found in {root}")
sys.exit(1 if broken else 0)
