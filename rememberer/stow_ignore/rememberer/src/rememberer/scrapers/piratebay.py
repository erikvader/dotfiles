# pylint: disable=wildcard-import, unused-wildcard-import
from .scraping import *


def piratebayScraper(soup: Soup, url: ParseResult, **_kwargs) -> List[Thing]:
    def path_to_key(query: str) -> str:
        return extract_parameter(query, "id")

    def torrentPage():
        title = soup.select_one("#name")
        if title is None:
            raise ParseException("couldn't find the name")
        title_txt = scrape_text(title)
        if not title_txt:
            raise ParseException("title name empty")
        key = path_to_key(url.query)

        return [Thing(name=title_txt, key=key, jsmark=change_color_on(title, "green"))]

    def searchPage():
        if soup.select_one("#torrents") is None:
            raise ParseException("the HTML is not as expected")

        results = []
        for main_a in soup.select("#torrents span.item-title > a[href]"):
            name = scrape_text(main_a)
            if not name:
                raise ParseException("title name empty")

            if "href" not in main_a.attrs:
                raise ParseException("the a-tag is missing href")
            key = path_to_key(main_a["href"].removeprefix("/description.php?"))

            results.append(
                Thing(name=name, key=key, jsmark=change_color_on(main_a, "green"))
            )

        return results

    if url.path.startswith("/description.php"):
        return torrentPage()
    elif url.path.startswith("/search.php"):
        return searchPage()
    else:
        raise UserError("wrong page")
