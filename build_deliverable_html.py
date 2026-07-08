"""
Builds the Extra Credit 2 deliverable as a standalone .html from
EXTRA_CREDIT_2_NOTES.md, embedding the four deployment screenshots as base64
(so the single .html file is fully self-contained / portable).

Installs `markdown` on first run.

Run from the folder that contains EXTRA_CREDIT_2_NOTES.md AND a screenshots/
subfolder (e.g. C:\\miate):

    python build_deliverable_html.py

Output: EXTRA_CREDIT_2_Deliverable.html  (next to the notes file)
"""

import base64
import os
import re
import sys
import subprocess


def _ensure(pkg, import_name=None):
    name = import_name or pkg
    try:
        __import__(name)
    except ImportError:
        print(f"Installing {pkg} ...")
        subprocess.check_call([sys.executable, "-m", "pip", "install", pkg])


def main() -> None:
    _ensure("markdown")
    import markdown as md

    here = os.path.dirname(os.path.abspath(__file__))
    src = os.path.join(here, "EXTRA_CREDIT_2_NOTES.md")
    out = os.path.join(here, "EXTRA_CREDIT_2_Deliverable.html")

    if not os.path.exists(src):
        print(f"ERROR: {src} not found. Run this from the folder with "
              f"EXTRA_CREDIT_2_NOTES.md (e.g. C:\\miate).")
        sys.exit(1)

    with open(src, "r", encoding="utf-8") as f:
        text = f.read()

    # Embed images as base64 data URIs so the .html is self-contained.
    def _embed_img(m):
        alt, path = m.group(1), m.group(2)
        ap = os.path.normpath(os.path.join(here, path))
        if not os.path.exists(ap):
            return f"*[missing image: {path}]*"
        ext = os.path.splitext(ap)[1].lstrip(".").lower() or "png"
        with open(ap, "rb") as im:
            b64 = base64.b64encode(im.read()).decode("ascii")
        return f'![{alt}](data:image/{ext};base64,{b64})'

    text = re.sub(r"!\[([^\]]*)\]\(([^)]+)\)", _embed_img, text)

    body = md.markdown(text, extensions=["tables", "fenced_code"])

    html = f"""<!DOCTYPE html>
<html><head><meta charset="utf-8">
<title>Extra Credit 2 — MIATE Cloud Deployment</title>
<style>
  body {{ font-family: 'Segoe UI', Helvetica, Arial, sans-serif; color: #16233a;
          line-height: 1.5; max-width: 900px; margin: 2rem auto; padding: 0 1.2rem; }}
  h1 {{ color: #7a0019; border-bottom: 2px solid #7a0019; padding-bottom: 6px; }}
  h2 {{ color: #0B1F33; border-bottom: 1px solid #E4E9EF; padding-bottom: 4px;
        margin-top: 28px; }}
  h3 {{ color: #13314f; }}
  table {{ border-collapse: collapse; width: 100%; margin: 12px 0; }}
  th, td {{ border: 1px solid #cfd8e3; padding: 7px 10px; text-align: left;
            vertical-align: top; }}
  th {{ background: #0B1F33; color: #fff; }}
  tr:nth-child(even) td {{ background: #f7f9fc; }}
  code {{ background: #f2f5f9; padding: 1px 5px; border-radius: 3px;
          font-family: Consolas, monospace; }}
  pre {{ background: #f2f5f9; padding: 10px 12px; border-radius: 6px;
         border: 1px solid #E4E9EF; overflow-x: auto; }}
  pre code {{ background: none; padding: 0; }}
  img {{ max-width: 100%; border: 1px solid #cfd8e3; border-radius: 6px;
         margin: 8px 0 16px 0; }}
  a {{ color: #2E86DE; }}
</style></head><body>
{body}
</body></html>
"""

    with open(out, "w", encoding="utf-8") as f:
        f.write(html)
    print(f"WROTE {out}")


if __name__ == "__main__":
    main()
