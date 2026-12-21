#!/pi/venvs/feeds/bin/python
"""Normalize DuckDuckGo Lite HTML search results as JSON."""

import json
import sys
from urllib.parse import parse_qs, urlparse

from bs4 import BeautifulSoup


def target_url(href):
    if "uddg=" in href:
        query = parse_qs(urlparse(href).query)
        values = query.get("uddg")
        if not values:
            return None
        return values[0]
    return href


def main():
    soup = BeautifulSoup(sys.stdin.read(), "html.parser")
    results = []
    for link in soup.select("a.result-link"):
        href = link.get("href")
        if not href:
            continue
        url = target_url(href)
        if not url or not url.startswith(("http://", "https://")):
            continue
        row = link.find_parent("tr")
        snippet = (
            row.find("td", class_="result-snippet")
            if row
            else link.find_next("td", class_="result-snippet")
        )
        content = snippet.get_text(" ", strip=True) if snippet else ""
        results.append(
            {
                "title": link.get_text(" ", strip=True) or url,
                "url": url,
                "content": content,
            }
        )
    json.dump({"results": results}, sys.stdout)


if __name__ == "__main__":
    main()
