"""
Builds the Extra Credit 2 deliverable as a Word .docx from
EXTRA_CREDIT_2_NOTES.md, embedding the four deployment screenshots.

Word renders table column widths natively, so tables look clean (no crushed
column like the PDF converter). Installs python-docx on first run.

Run from the folder that contains EXTRA_CREDIT_2_NOTES.md AND a screenshots/
subfolder (e.g. C:\\miate):

    python build_deliverable_docx.py

Output: EXTRA_CREDIT_2_Deliverable.docx  (next to the notes file)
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
    _ensure("python-docx", "docx")

    from docx import Document
    from docx.shared import Pt, Inches, RGBColor
    from docx.enum.text import WD_ALIGN_PARAGRAPH

    here = os.path.dirname(os.path.abspath(__file__))
    src = os.path.join(here, "EXTRA_CREDIT_2_NOTES.md")
    out = os.path.join(here, "EXTRA_CREDIT_2_Deliverable.docx")

    if not os.path.exists(src):
        print(f"ERROR: {src} not found. Run this from the folder with "
              f"EXTRA_CREDIT_2_NOTES.md (e.g. C:\\miate).")
        sys.exit(1)

    with open(src, "r", encoding="utf-8") as f:
        lines = f.read().split("\n")

    doc = Document()
    doc.styles["Normal"].font.name = "Calibri"
    doc.styles["Normal"].font.size = Pt(10.5)

    INK = RGBColor(0x0B, 0x1F, 0x33)
    CRIMSON = RGBColor(0x7A, 0x00, 0x19)

    def add_inline(par, text):
        """Render **bold**, `code`, and plain runs into a paragraph."""
        for seg in re.split(r"(\*\*[^*]+\*\*|`[^`]+`)", text):
            if not seg:
                continue
            if seg.startswith("**") and seg.endswith("**"):
                r = par.add_run(seg[2:-2]); r.bold = True
            elif seg.startswith("`") and seg.endswith("`"):
                r = par.add_run(seg[1:-1]); r.font.name = "Consolas"
                r.font.size = Pt(9.5)
            else:
                par.add_run(seg)

    def strip_inline(text):
        text = re.sub(r"\*\*([^*]+)\*\*", r"\1", text)
        text = re.sub(r"`([^`]+)`", r"\1", text)
        return text

    i = 0
    n = len(lines)
    while i < n:
        line = lines[i]

        # Images:  ![alt](path)
        img = re.match(r"!\[([^\]]*)\]\(([^)]+)\)", line.strip())
        if img:
            path = os.path.normpath(os.path.join(here, img.group(2)))
            if os.path.exists(path):
                try:
                    doc.add_picture(path, width=Inches(6.0))
                    doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
                except Exception as e:
                    doc.add_paragraph(f"[image: {img.group(2)} — {e}]")
            else:
                doc.add_paragraph(f"[missing image: {img.group(2)}]")
            i += 1
            continue

        # Headings
        if line.startswith("# "):
            p = doc.add_paragraph(); r = p.add_run(strip_inline(line[2:]))
            r.bold = True; r.font.size = Pt(18); r.font.color.rgb = CRIMSON
            i += 1; continue
        if line.startswith("## "):
            p = doc.add_paragraph(); r = p.add_run(strip_inline(line[3:]))
            r.bold = True; r.font.size = Pt(13.5); r.font.color.rgb = INK
            i += 1; continue
        if line.startswith("### "):
            p = doc.add_paragraph(); r = p.add_run(strip_inline(line[4:]))
            r.bold = True; r.font.size = Pt(11.5); r.font.color.rgb = INK
            i += 1; continue

        # Horizontal rule
        if line.strip() == "---":
            i += 1; continue

        # Tables: a line with | ... | followed by a |---| separator
        if line.strip().startswith("|") and i + 1 < n and re.match(
                r"^\s*\|[\s:|-]+\|\s*$", lines[i + 1]):
            header = [c.strip() for c in line.strip().strip("|").split("|")]
            rows = []
            j = i + 2
            while j < n and lines[j].strip().startswith("|"):
                rows.append([c.strip() for c in lines[j].strip().strip("|").split("|")])
                j += 1
            table = doc.add_table(rows=1, cols=len(header))
            table.style = "Light Grid Accent 1"
            for k, h in enumerate(header):
                cell = table.rows[0].cells[k]
                cell.paragraphs[0].text = ""
                add_inline(cell.paragraphs[0], h)
                for run in cell.paragraphs[0].runs:
                    run.bold = True
            for row in rows:
                cells = table.add_row().cells
                for k in range(len(header)):
                    val = row[k] if k < len(row) else ""
                    cells[k].paragraphs[0].text = ""
                    add_inline(cells[k].paragraphs[0], val)
            doc.add_paragraph()
            i = j; continue

        # Fenced code block
        if line.strip().startswith("```"):
            j = i + 1; code = []
            while j < n and not lines[j].strip().startswith("```"):
                code.append(lines[j]); j += 1
            p = doc.add_paragraph()
            r = p.add_run("\n".join(code))
            r.font.name = "Consolas"; r.font.size = Pt(9)
            i = j + 1; continue

        # Bullet list
        m = re.match(r"^(\s*)[-*] (.*)$", line)
        if m:
            p = doc.add_paragraph(style="List Bullet")
            add_inline(p, strip_inline_keep := m.group(2))
            i += 1; continue

        # Numbered list
        m = re.match(r"^\s*\d+\.\s+(.*)$", line)
        if m:
            p = doc.add_paragraph(style="List Number")
            add_inline(p, m.group(1))
            i += 1; continue

        # Blank line
        if not line.strip():
            i += 1; continue

        # Plain paragraph
        p = doc.add_paragraph()
        add_inline(p, line)
        i += 1

    doc.save(out)
    print(f"WROTE {out}")


if __name__ == "__main__":
    main()
