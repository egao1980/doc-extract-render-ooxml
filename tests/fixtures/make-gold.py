"""Freeze what openpyxl / python-docx read from the files the Lisp writer made.

    DOC_EXTRACT_OOXML_REGEN=1 cl-repo test      # rewrites tests/fixtures/written/*
    uv run --with openpyxl==3.1.5 --with python-docx==1.1.2 \
        python -I tests/fixtures/make-gold.py tests/fixtures

written/report.xlsx  -> openpyxl-gold.sexp
written/report.docx  -> python-docx-gold.sexp
The tests compare these readings with what the writer meant to write.
"""
import datetime
import os
import sys

out = sys.argv[1]


def sexp(v):
    if v is None:
        return "nil"
    if v is True:
        return "t"
    if v is False:
        return "nil"
    if isinstance(v, str):
        return '"' + v.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if isinstance(v, (int, float)):
        return repr(v)
    if isinstance(v, dict):
        return "(" + " ".join(":%s %s" % (k, sexp(x)) for k, x in v.items()) + ")"
    return "(" + " ".join(sexp(x) for x in v) + ")"


def cell_value(c):
    v = c.value
    if isinstance(v, bool):
        return "TRUE" if v else "FALSE"
    if isinstance(v, (datetime.datetime, datetime.date, datetime.time)):
        return v.isoformat()
    if isinstance(v, datetime.timedelta):
        return repr(v.total_seconds())
    if isinstance(v, (int, float)):
        return repr(v)
    return v


def xlsx_gold(path):
    from openpyxl import load_workbook

    wb = load_workbook(path)
    sheets = []
    for ws in wb.worksheets:
        cells = []
        for row in ws.iter_rows():
            for c in row:
                if c.value is None:
                    continue
                cells.append([c.coordinate, c.data_type, cell_value(c),
                              c.number_format, bool(c.font.b)])
        sheets.append({"title": ws.title, "state": ws.sheet_state,
                       "merged": sorted(str(r) for r in ws.merged_cells.ranges),
                       "cells": cells})
    return {"title": wb.properties.title, "creator": wb.properties.creator,
            "sheets": sheets}


def docx_gold(path):
    import docx

    d = docx.Document(path)
    body = []
    for block in d.element.body.iterchildren():
        tag = block.tag.rsplit("}", 1)[-1]
        if tag == "p":
            p = docx.text.paragraph.Paragraph(block, d)
            numpr = p._p.pPr.numPr if p._p.pPr is not None else None
            runs = [[r.text, bool(r.bold), bool(r.italic)] for r in p.runs if r.text]
            links = [[h.address, h.text] for h in p.hyperlinks]
            body.append({"p": p.style.name, "text": p.text,
                         "ilvl": (numpr.ilvl.val if numpr is not None and numpr.ilvl is not None
                                  else None),
                         "runs": runs, "links": links})
        elif tag == "tbl":
            t = docx.table.Table(block, d)
            body.append({"table": [[c.text for c in row.cells] for row in t.rows]})
    sec = d.sections[0]
    return {"title": d.core_properties.title, "author": d.core_properties.author,
            "body": body,
            "header": [p.text for p in sec.header.paragraphs],
            "footer": [p.text for p in sec.footer.paragraphs]}


for name, fn, gold in [("report.xlsx", xlsx_gold, "openpyxl-gold.sexp"),
                       ("report.docx", docx_gold, "python-docx-gold.sexp")]:
    path = os.path.join(out, "written", name)
    if os.path.exists(path):
        with open(os.path.join(out, gold), "w", encoding="utf-8") as f:
            f.write(sexp(fn(path)) + "\n")
