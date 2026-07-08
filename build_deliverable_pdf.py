"""
Builds the Extra Credit 2 deliverable PDF from EXTRA_CREDIT_2_NOTES.md,
embedding the four deployment screenshots.

Pure-Python (xhtml2pdf) so it runs anywhere without system libraries. Installs
its own dependencies (markdown, xhtml2pdf) on first run.

Run from the folder that contains EXTRA_CREDIT_2_NOTES.md AND a screenshots/
subfolder (e.g. C:\\miate):

    python build_deliverable_pdf.py

Output: EXTRA_CREDIT_2_Deliverable.pdf  (next to the notes file)
"""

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
    _ensure("xhtml2pdf", "xhtml2pdf")

    import markdown as md
    from xhtml2pdf import pisa

    here = os.path.dirname(os.path.abspath(__file__))
    src = os.path.join(here, "EXTRA_CREDIT_2_NOTES.md")
    out = os.path.join(here, "EXTRA_CREDIT_2_Deliverable.pdf")

    if not os.path.exists(src):
        print(f"ERROR: {src} not found. Run this from the folder with "
              f"EXTRA_CREDIT_2_NOTES.md (e.g. C:\\miate).")
        sys.exit(1)

    with open(src, "r", encoding="utf-8") as f:
        text = f.read()

    # Convert image paths to absolute file paths so xhtml2pdf can find them.
    def _abspath_img(m):
        alt, path = m.group(1), m.group(2)
        ap = os.path.normpath(os.path.join(here, path))
        return f"![{alt}]({ap.replace(os.sep, '/')})"

    text = re.sub(r"!\[([^\]]*)\]\(([^)]+)\)", _abspath_img, text)

    body = md.markdown(text, extensions=["tables", "fenced_code"])

    # xhtml2pdf ignores <colgroup>/table-layout:fixed, so it crushes the middle
    # column. The reliable fix is to stamp an explicit width="" onto EVERY <th>
    # and <td> cell. We size columns per-table by their number of columns, with a
    # sensible bias (first column widest for a label, middle column readable).
    WIDTH_PROFILES = {
        2: [45, 55],
        3: [34, 26, 40],   # Service | Config | $  -> Config gets real room
        4: [28, 24, 24, 24],
    }

    def _fix_table(m):
        table_html = m.group(0)
        first_row = re.search(r"<tr>(.*?)</tr>", table_html, re.S)
        if not first_row:
            return table_html
        ncol = len(re.findall(r"<t[hd]", first_row.group(1)))
        widths = WIDTH_PROFILES.get(ncol, [round(100 / ncol)] * ncol if ncol else [])
        if not widths:
            return table_html

        def _fix_row(rm):
            row = rm.group(0)
            i = {"n": 0}
            def _cell(cm):
                tag = cm.group(1)
                w = widths[i["n"]] if i["n"] < len(widths) else widths[-1]
                i["n"] += 1
                return f'<{tag} width="{w}%"'
            return re.sub(r"<(th|td)", _cell, row)

        return re.sub(r"<tr>.*?</tr>", _fix_row, table_html, flags=re.S)

    body = re.sub(r"<table>.*?</table>", _fix_table, body, flags=re.S)

    html = f"""
    <html><head><meta charset="utf-8"><style>
      @page {{ size: A4; margin: 2cm; }}
      body {{ font-family: Helvetica, Arial, sans-serif; font-size: 10.5pt;
              color: #16233a; line-height: 1.45; }}
      h1 {{ color: #7a0019; font-size: 19pt; border-bottom: 2px solid #7a0019;
            padding-bottom: 4px; }}
      h2 {{ color: #0B1F33; font-size: 14pt; margin-top: 18px;
            border-bottom: 1px solid #E4E9EF; padding-bottom: 3px; }}
      h3 {{ color: #13314f; font-size: 12pt; }}
      table {{ border-collapse: collapse; width: 100%; margin: 8px 0; }}
      th, td {{ border: 1px solid #cfd8e3; padding: 5px 8px; font-size: 9.5pt;
                text-align: left; vertical-align: top;
                word-wrap: break-word; }}
      th {{ background: #0B1F33; color: #fff; }}
      code {{ background: #f2f5f9; padding: 1px 4px; border-radius: 3px;
              font-family: Consolas, monospace; font-size: 9pt; }}
      pre {{ background: #f2f5f9; padding: 8px 10px; border-radius: 6px;
             border: 1px solid #E4E9EF; font-size: 9pt; }}
      img {{ max-width: 100%; border: 1px solid #cfd8e3; margin: 6px 0 14px 0; }}
      a {{ color: #2E86DE; text-decoration: none; }}
    </style></head><body>{body}</body></html>
    """

    with open(out, "w+b") as f:
        result = pisa.CreatePDF(html, dest=f)

    if result.err:
        print("ERROR: PDF generation reported errors.")
        sys.exit(1)
    print(f"WROTE {out}")


if __name__ == "__main__":
    main()
