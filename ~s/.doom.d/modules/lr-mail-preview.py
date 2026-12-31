"""Read bounded, local-only snippets for a batch of folded mu4e conversations."""
import json
import re
import sys
from email import policy
from email.parser import BytesParser
from html.parser import HTMLParser


class VisibleText(HTMLParser):
    def __init__(self):
        super().__init__()
        self.skip = None
        self.text = []

    def handle_starttag(self, tag, attrs):
        if self.skip:
            return
        if tag in {"head", "style", "script", "blockquote", "title"}:
            self.skip = tag
        elif tag in {"br", "p", "div", "li", "tr"}:
            self.text.append("\n")

    def handle_endtag(self, tag):
        if tag == self.skip:
            self.skip = None

    def handle_data(self, data):
        if not self.skip:
            self.text.append(data)


def preview(path):
    # No network, attachment extraction, or decryption. The first MIME part
    # normally contains the body, even for messages with large attachments.
    with open(path, "rb") as stream:
        message = BytesParser(policy=policy.default).parsebytes(stream.read(128 * 1024))
    if message.get_content_type() == "multipart/encrypted":
        return ""
    body = message.get_body(preferencelist=("plain", "html"))
    if not body:
        return ""
    text = body.get_content()
    if body.get_content_subtype() == "html":
        parser = VisibleText()
        parser.feed(text)
        text = "".join(parser.text)
    lines = []
    for line in text.splitlines():
        line = line.strip()
        if line.startswith((">", "-----Original Message", "-----BEGIN PGP MESSAGE")) or line == "--":
            break
        if re.match(r"^On .*wrote:$", line):
            break
        lines.append(line)
    return " ".join(" ".join(lines).split())[:320]


if __name__ == "__main__":
    snippets = []
    for path in json.load(sys.stdin):
        try:
            snippets.append(preview(path))
        except Exception:
            # Moved mail and malformed MIME must not stop the rest of the batch.
            snippets.append("")
    json.dump(snippets, sys.stdout)
