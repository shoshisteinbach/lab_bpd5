# -*- coding: utf-8 -*-
"""
בניית המצגת של שבוע 8 מתוך הפלטים של bpd_week8.R (README שבוע 8, סעיף 8).

התבנית: המצגת הסופית של שבוע 7 (אותן פריסות, גופן Assistant וצבעים). השקפים שלה
נמחקים ושקפים חדשים נבנים. לפי ההערה על שבוע 7: הכותרת היא שלב הניתוח, ובכל שקף
הקשר, טבלה או גרף אחד, ומלבן מסקנה אחד.
הגרפים בנויים ב-PowerPoint. רק גרף העקומות (13,291 מדידות) הוא תמונה מ-R.
כל מספר נקרא מקובץ CSV ב-output, כך שאחרי הרצה מחדש של ה-R מריצים גם את הקובץ הזה.

הרצה מתיקיית השורש:  python3 "week 8/build_slides.py"
זהירות: הקובץ נבנה מחדש מאפס. אחרי עריכה ידנית של המצגת לא מריצים אותו שוב.
דרישות: python-pptx, lxml.
"""
import csv
import os
import re

from lxml import etree
from pptx import Presentation
from pptx.chart.data import CategoryChartData, XyChartData
from pptx.dml.color import RGBColor
from pptx.enum.chart import (XL_CHART_TYPE, XL_LABEL_POSITION, XL_LEGEND_POSITION,
                             XL_MARKER_STYLE, XL_TICK_MARK)
from pptx.enum.dml import MSO_LINE_DASH_STYLE
from pptx.enum.shapes import MSO_SHAPE
from pptx.enum.text import MSO_ANCHOR, MSO_AUTO_SIZE
from pptx.oxml.ns import qn
from pptx.util import Inches, Pt

TEMPLATE = os.path.join("week 7", "BPD_week7_presentation.pptx")
OUT = os.path.join("week 8", "BPD_week8_presentation.pptx")
OUTD = os.path.join("week 8", "output")
W7D = os.path.join("week 7", "output")
W5D = os.path.join("week 5", "output")

# ---- צבעים: כמו בשבועות 3–6 ----
NAVY, TEXT, MUTED = "14303F", "4F606C", "7A8C99"
GOLD_BG, GOLD_LN, GOLD_TX = "FBF1DF", "B8862E", "7A5212"
CARD, BORDER, GRID, AXIS = "EEF3F6", "D5DDE3", "E3E8EC", "B9C3CA"
ROW_ALT, ROW_HI = "F5F8FA", "FBE8DD"
# משמעות קבועה, כמו בגרפי ה-R: כתום = המודל הסופי (רגרסיית אחוזונים),
# אפור-כחלחל = שאר השיטות וה-AI, כחול = Hadlock, אפור = היעד.
ORANGE, ORANGE_LT = "C2510F", "E3A07A"
ALT, ALT_LT = "4F606C", "A9B5BE"
BLUE, TARGET = "0B6AA8", "8C969E"



# ======================== כלי עזר לטקסט ========================
def T(text, size=16, bold=False, color=TEXT):
    return (text, size, bold, color)


def style_run(r, size, bold=False, color=TEXT, font="Assistant", lang="he-IL"):
    f = r.font
    f.size = Pt(size)
    f.bold = bold
    f.color.rgb = RGBColor.from_string(color)
    rPr = r._r.get_or_add_rPr()
    rPr.set("lang", lang)
    for tag in ("a:latin", "a:cs"):
        el = rPr.find(qn(tag))
        if el is None:
            el = etree.SubElement(rPr, qn(tag))
        el.set("typeface", font)


# הטקסט נכתב כמו בשבוע 7: כל משפט הוא קטע אחד שמסומן כעברית. אם PowerPoint יהפוך "P3"
# ל-"3P", משנים ל-True ואז מספרים ומילים באנגלית נכתבים כקטעים נפרדים שמסומנים כאנגלית.
SPLIT_LATIN = False
LATIN = re.compile(r"[A-Za-z0-9]+(?:[.,\-–+/%]*[A-Za-z0-9]+)*%?")


def split_script(text):
    if not SPLIT_LATIN:
        return [(text, False)]
    if not has_hebrew(text):
        return [(text, True)]
    out, pos = [], 0
    for m in LATIN.finditer(text):
        if m.start() > pos:
            out.append((text[pos:m.start()], False))
        out.append((m.group(), True))
        pos = m.end()
    if pos < len(text):
        out.append((text[pos:], False))
    return out


def has_hebrew(s):
    return any("֐" <= ch <= "׿" for ch in str(s))


def add_para(tf, runs, first, align="r", rtl=True, after=4):
    p = tf.paragraphs[0] if first else tf.add_paragraph()
    pPr = p._p.get_or_add_pPr()
    pPr.set("algn", align)
    pPr.set("rtl", "1" if rtl else "0")
    p.space_after = Pt(after)
    for text, size, bold, color in runs:
        for k, line in enumerate(text.split("\v")):             # \v = ירידת שורה בתוך הפסקה
            if k:
                p.add_line_break()
            for piece, latin in split_script(line):
                r = p.add_run()
                r.text = piece
                style_run(r, size, bold, color, lang="en-US" if latin else "he-IL")
    return p


def fill_tf(tf, paras, after=4):
    """paras: רשימה של פסקאות. פסקה = רשימת runs, או dict עם runs/align/after."""
    for i, pr in enumerate(paras):
        if isinstance(pr, dict):
            add_para(tf, pr["runs"], i == 0, pr.get("align", "r"), pr.get("rtl", True), pr.get("after", after))
        else:
            add_para(tf, pr, i == 0, after=after)


def set_insets(tf, lr=0.05, tb=0.03):
    tf.margin_left = tf.margin_right = Inches(lr)
    tf.margin_top = tf.margin_bottom = Inches(tb)


def textbox(slide, x, y, w, h, paras, anchor=MSO_ANCHOR.TOP, after=4, name=None):
    tb = slide.shapes.add_textbox(Inches(x), Inches(y), Inches(w), Inches(h))
    if name:
        tb.name = name
    tf = tb.text_frame
    tf.word_wrap = True
    tf.auto_size = MSO_AUTO_SIZE.NONE
    tf.vertical_anchor = anchor
    set_insets(tf)
    fill_tf(tf, paras, after)
    return tb


def box(slide, x, y, w, h, fill, line=None, paras=None, inset=0.15, anchor=MSO_ANCHOR.TOP,
        after=4, shape=MSO_SHAPE.ROUNDED_RECTANGLE, name=None):
    shp = slide.shapes.add_shape(shape, Inches(x), Inches(y), Inches(w), Inches(h))
    if name:
        shp.name = name
    if shape == MSO_SHAPE.ROUNDED_RECTANGLE:
        shp.adjustments[0] = 0.08
    shp.fill.solid()
    shp.fill.fore_color.rgb = RGBColor.from_string(fill)
    if line:
        shp.line.color.rgb = RGBColor.from_string(line)
        shp.line.width = Pt(1.25)
    else:
        shp.line.fill.background()
    etree.SubElement(shp._element.spPr, qn("a:effectLst"))     # בלי צל
    tf = shp.text_frame
    tf.word_wrap = True
    tf.auto_size = MSO_AUTO_SIZE.NONE
    tf.vertical_anchor = anchor
    set_insets(tf, inset, inset * 0.6)
    if paras:
        fill_tf(tf, paras, after)
    return shp


def card(slide, x, y, w, h, title, body, size=16):
    paras = [[T(title, 18, True, NAVY)]]
    bodies = body if isinstance(body, list) else [body]
    paras += [[T(b, size, False, TEXT)] for b in bodies]
    return box(slide, x, y, w, h, CARD, None, paras, name="Card")


def caption(slide, x, y, w, text, h=0.3, align="r", size=12.5):
    return textbox(slide, x, y, w, h, [{"runs": [T(text, size, False, MUTED)], "align": align}])


# ======================== כלי עזר לשקף ========================
def page_number(slide, n):
    tb = slide.shapes.add_textbox(Inches(0.6), Inches(7.05), Inches(0.6), Inches(0.3))
    tb.name = "Page number"
    tf = tb.text_frame
    set_insets(tf)
    p = tf.paragraphs[0]
    pPr = p._p.get_or_add_pPr()
    pPr.set("algn", "l")
    pPr.set("rtl", "1")
    fld = etree.SubElement(p._p, qn("a:fld"))
    fld.set("id", "{B6F15528-21DE-4FAA-801E-634DDDAF4B2B}")
    fld.set("type", "slidenum")
    rPr = etree.SubElement(fld, qn("a:rPr"))
    rPr.set("lang", "he-IL")
    rPr.set("sz", "1000")
    sf = etree.SubElement(rPr, qn("a:solidFill"))
    etree.SubElement(sf, qn("a:srgbClr")).set("val", MUTED)
    etree.SubElement(rPr, qn("a:latin")).set("typeface", "Assistant")
    etree.SubElement(rPr, qn("a:cs")).set("typeface", "Assistant")
    etree.SubElement(fld, qn("a:t")).text = str(n)


def set_title(slide, text, size=30, color=NAVY):
    # בתבנית הכותרת היא placeholder מסוג title עם idx=100, ולכן shapes.title לא מוצא אותה
    ph = next(sh for sh in slide.placeholders if "TITLE" in str(sh.placeholder_format.type))
    ph.text_frame.text = ""
    add_para(ph.text_frame, [T(text, size, True, color)], True, after=0)


def content_slide(title, context, n, notes=None, hidden=False):
    """כותרת = שלב הניתוח. מתחתיה משפט ההקשר, צמוד לטבלה או לגרף."""
    s = prs.slides.add_slide(prs.slide_layouts[1])          # CONTENT
    set_title(s, title)
    if context:
        textbox(s, 0.6, 1.12, 12.13, 0.78, [[T(context, 18)]], name="Context")
    page_number(s, n)
    if notes:
        s.notes_slide.notes_text_frame.text = "מקור הנתונים: " + notes
    if hidden:
        s._element.set("show", "0")
    return s


def bottom_box(slide, parts, y=6.0, h=0.92, size=18, important=False):
    """המלבן שבתחתית השקף. parts = רשימה של (כותרת, טקסט), שורה לכל חלק. הכותרת אומרת מה באמת כתוב שם:
    מסקנה, שאלה, הסתייגות, הצעד הבא. important = מלבן זהב, רק לנקודות המרכזיות של העבודה."""
    paras = [[T(label + " ", size, True, GOLD_TX if important else NAVY), T(text, size)] for label, text in parts]
    return box(slide, 0.6, y, 12.13, h, GOLD_BG if important else CARD, GOLD_LN if important else None, paras,
               anchor=MSO_ANCHOR.MIDDLE, after=2 if len(parts) > 1 else 0, name="Bottom box")


# ======================== טבלאות ========================
def _ln(parent, tag):
    ln = etree.SubElement(parent, qn(tag))
    ln.set("w", "6350")
    sf = etree.SubElement(ln, qn("a:solidFill"))
    etree.SubElement(sf, qn("a:srgbClr")).set("val", BORDER)


def table(slide, x, y, col_w, rows, row_h=0.42, size=16, highlight=(), target=(), blue=(), rtl=True, center=True):
    """rows[0] = כותרת. ב-RTL העמודה הראשונה היא הימנית. highlight = המודל הסופי (כתום),
    target = שורת היעד (אפור), blue = Hadlock."""
    nr, nc = len(rows), len(rows[0])
    gf = slide.shapes.add_table(nr, nc, Inches(x), Inches(y), Inches(sum(col_w)), Inches(row_h * nr))
    tbl = gf.table
    tbl._tbl.tblPr.set("rtl", "1" if rtl else "0")
    tbl._tbl.tblPr.set("bandRow", "0")
    for j, w in enumerate(col_w):
        tbl.columns[j].width = Inches(w)
    for i, row in enumerate(rows):
        tbl.rows[i].height = Inches(row_h)
        for j, val in enumerate(row):
            fill, color, bold = "FFFFFF", (NAVY if j == 0 else TEXT), j == 0
            if i == 0:
                fill, color, bold = NAVY, "FFFFFF", True
            elif i in highlight:
                fill, color, bold = ROW_HI, (ORANGE if j == 0 else NAVY), True
            elif i in target:
                fill, color, bold = GRID, NAVY, True
            elif i in blue and j == 0:
                color = BLUE
            cell_fill(tbl.cell(i, j), str(val), size, bold, color, fill,
                      "ctr" if (j > 0 and center) or (j == 0 and not has_hebrew(val)) else "r")
    return gf


def cell_fill(cell, text, size, bold, color, fill, align="ctr"):
    heb = has_hebrew(text)
    cell.text_frame.word_wrap = True
    add_para(cell.text_frame, [T(text, size, bold, color)], True, align=align, rtl=heb, after=0)
    tcPr = cell._tc.get_or_add_tcPr()
    for k in list(tcPr):
        tcPr.remove(k)
    for a, v in (("marL", "82296"), ("marR", "82296"), ("marT", "27432"), ("marB", "27432"), ("anchor", "ctr")):
        tcPr.set(a, v)
    for tag in ("a:lnL", "a:lnR", "a:lnT", "a:lnB"):
        _ln(tcPr, tag)
    sf = etree.SubElement(tcPr, qn("a:solidFill"))
    etree.SubElement(sf, qn("a:srgbClr")).set("val", fill)


# ======================== גרפים ========================
def font_cs(font, size, color=TEXT, bold=False):
    font.size = Pt(size)
    font.bold = bold
    font.name = "Assistant"
    font.color.rgb = RGBColor.from_string(color)
    rPr = font._rPr
    if rPr.find(qn("a:cs")) is None:
        etree.SubElement(rPr, qn("a:cs")).set("typeface", "Assistant")


def rich_text(tf, text, size, color, bold=False):
    tf.text = ""
    add_para(tf, [T(text, size, bold, color)], True, align="ctr", after=0)


def style_axes(ch, x_title=None, y_title=None, xmin=None, xmax=None, xunit=None,
               ymin=None, ymax=None, yunit=None, xfmt="0", yfmt="0"):
    xa, ya = ch.category_axis, ch.value_axis
    for ax, title, lo, hi, unit, fmt in ((xa, x_title, xmin, xmax, xunit, xfmt), (ya, y_title, ymin, ymax, yunit, yfmt)):
        font_cs(ax.tick_labels.font, 13.5)
        if fmt and hasattr(ax, "minimum_scale"):
            ax.tick_labels.number_format = fmt
            ax.tick_labels.number_format_is_linked = False
        if lo is not None:
            ax.minimum_scale = lo
        if hi is not None:
            ax.maximum_scale = hi
        if unit is not None:
            ax.major_unit = unit
        if title:
            ax.has_title = True
            rich_text(ax.axis_title.text_frame, title, 13.5, TEXT)
    xa.has_major_gridlines = False
    xa.format.line.color.rgb = RGBColor.from_string(AXIS)
    ya.has_major_gridlines = True
    ya.major_gridlines.format.line.color.rgb = RGBColor.from_string(GRID)
    ya.format.line.fill.background()


def chart_title(ch, text):
    ch.has_title = True
    rich_text(ch.chart_title.text_frame, text, 16, NAVY)


def legend(ch, hide=()):
    ch.has_legend = True
    ch.legend.position = XL_LEGEND_POSITION.BOTTOM
    ch.legend.include_in_layout = False
    font_cs(ch.legend.font, 13.5)
    pos = ch.legend._element.find(qn("c:legendPos"))
    for idx in sorted(hide, reverse=True):
        le = etree.Element(qn("c:legendEntry"))
        etree.SubElement(le, qn("c:idx")).set("val", str(idx))
        etree.SubElement(le, qn("c:delete")).set("val", "1")
        pos.addnext(le)


def xy_chart(slide, x, y, w, h, series):
    """series: dict(name, xs, ys, color, width, dash, marker, line=True)"""
    cd = XyChartData()
    for s in series:
        ser = cd.add_series(s["name"])
        for a, b in zip(s["xs"], s["ys"]):
            ser.add_data_point(a, b)
    gf = slide.shapes.add_chart(XL_CHART_TYPE.XY_SCATTER_LINES_NO_MARKERS,
                                Inches(x), Inches(y), Inches(w), Inches(h), cd)
    ch = gf.chart
    for s, ser in zip(series, ch.plots[0].series):
        ser.smooth = False
        ln = ser.format.line
        if s.get("line", True):
            ln.color.rgb = RGBColor.from_string(s["color"])
            ln.width = Pt(s.get("width", 2.25))
            if s.get("dash"):
                ln.dash_style = MSO_LINE_DASH_STYLE.DASH
        else:
            ln.fill.background()
        if s.get("marker"):
            ser.marker.style = XL_MARKER_STYLE.CIRCLE
            ser.marker.size = s.get("marker_size", 6)
            ser.marker.format.fill.solid()
            ser.marker.format.fill.fore_color.rgb = RGBColor.from_string(s["color"])
            ser.marker.format.line.color.rgb = RGBColor.from_string(s["color"])
        else:
            ser.marker.style = XL_MARKER_STYLE.NONE
    return ch


def bar_chart(slide, x, y, w, h, cats, values, colors, horizontal=False, fmt="0.0", gap=60, label_size=13.5):
    cd = CategoryChartData()
    cd.categories = cats
    cd.add_series("s", values)
    kind = XL_CHART_TYPE.BAR_CLUSTERED if horizontal else XL_CHART_TYPE.COLUMN_CLUSTERED
    gf = slide.shapes.add_chart(kind, Inches(x), Inches(y), Inches(w), Inches(h), cd)
    ch = gf.chart
    plot = ch.plots[0]
    plot.gap_width = gap
    plot.vary_by_categories = False
    ser = plot.series[0]
    for i, c in enumerate(colors):
        pt = ser.points[i]
        pt.format.fill.solid()
        pt.format.fill.fore_color.rgb = RGBColor.from_string(c)
        pt.format.line.fill.background()
    plot.has_data_labels = True
    dl = plot.data_labels
    dl.number_format = fmt
    dl.number_format_is_linked = False
    dl.position = XL_LABEL_POSITION.OUTSIDE_END
    font_cs(dl.font, label_size, NAVY)
    ch.has_legend = False
    return ch


def error_bars(ser, plus, minus, color, width=1.0, xy=True, cap=True):
    """רווח סמך לכל נקודה: אורך הקו מעל ומתחת לנקודה (ערכים מוחלטים)."""
    eb = etree.Element(qn("c:errBars"))
    if xy:
        etree.SubElement(eb, qn("c:errDir")).set("val", "y")
    etree.SubElement(eb, qn("c:errBarType")).set("val", "both")
    etree.SubElement(eb, qn("c:errValType")).set("val", "cust")
    etree.SubElement(eb, qn("c:noEndCap")).set("val", "0" if cap else "1")
    for tag, vals in (("c:plus", plus), ("c:minus", minus)):
        nl = etree.SubElement(etree.SubElement(eb, qn(tag)), qn("c:numLit"))
        etree.SubElement(nl, qn("c:formatCode")).text = "General"
        etree.SubElement(nl, qn("c:ptCount")).set("val", str(len(vals)))
        for i, v in enumerate(vals):
            pt = etree.SubElement(nl, qn("c:pt"))
            pt.set("idx", str(i))
            etree.SubElement(pt, qn("c:v")).text = repr(float(v))
    ln = etree.SubElement(etree.SubElement(eb, qn("c:spPr")), qn("a:ln"))
    ln.set("w", str(int(width * 12700)))
    etree.SubElement(etree.SubElement(ln, qn("a:solidFill")), qn("a:srgbClr")).set("val", color)
    ser._element.find(qn("c:xVal") if xy else qn("c:cat")).addprevious(eb)


def point_marker(ser, i, color, filled, size=7):
    """נקודה מלאה (filled) או ריקה עם מסגרת בצבע"""
    m = ser.points[i].marker
    m.style = XL_MARKER_STYLE.CIRCLE
    m.size = size
    m.format.fill.solid()
    m.format.fill.fore_color.rgb = RGBColor.from_string(color if filled else "FFFFFF")
    m.format.line.color.rgb = RGBColor.from_string(color)
    m.format.line.width = Pt(1.5)


def multi_bar_chart(slide, x, y, w, h, cats, series, horizontal=False, fmt="0.0", gap=60, label_size=12):
    """series: רשימה של (שם, ערכים, צבע). עמודות מקובצות, תווית ערך על כל עמודה."""
    cd = CategoryChartData()
    cd.categories = cats
    for name, vals, _ in series:
        cd.add_series(name, vals)
    kind = XL_CHART_TYPE.BAR_CLUSTERED if horizontal else XL_CHART_TYPE.COLUMN_CLUSTERED
    ch = slide.shapes.add_chart(kind, Inches(x), Inches(y), Inches(w), Inches(h), cd).chart
    plot = ch.plots[0]
    plot.gap_width = gap
    plot.overlap = 0
    for (_, _, col), ser in zip(series, plot.series):
        ser.format.fill.solid()
        ser.format.fill.fore_color.rgb = RGBColor.from_string(col)
        ser.format.line.fill.background()
    plot.has_data_labels = True
    dl = plot.data_labels
    dl.number_format = fmt
    dl.number_format_is_linked = False
    dl.position = XL_LABEL_POSITION.OUTSIDE_END
    font_cs(dl.font, label_size, NAVY)
    return ch


# ======================== נתונים ========================
def rd(name, d=OUTD):
    with open(os.path.join(d, name + ".csv"), encoding="utf-8") as f:
        return list(csv.DictReader(f))


def num(r, k):
    return float(r[k])


def f1(v):
    return f"{float(v):.1f}"


def f3(v):
    return f"{float(v):.3f}"


PCTS = ["3", "5", "10", "95", "97.5"]
PLABS = ["P" + p for p in PCTS]
FINAL = "quantile_regression"
NAMES = {"quantile_regression": "רגרסיית אחוזונים", "spline": "רגרסיה עם splines",
         "polynomial": "רגרסיה פולינומיאלית", "weekly_normal": "ממוצע וסטיית תקן לפי שבוע",
         "weekly_empirical": "אחוזונים לפי שבוע", "hadlock": "Hadlock, בשימוש היום"}
ORDER = list(NAMES)                                                     # מהקנס הנמוך לגבוה

tab = {r["method"]: r for r in rd("01_test_table")}
summ = {r["method"]: r for r in rd("01_test_summary")}
pen = {m: num(r, "penalty") for m, r in summ.items()}
assert sorted(ORDER, key=pen.get) == ORDER
cons = {r["method"]: r for r in rd("03_considerations")}
noise = {r["file"]: r for r in rd("04_penalty_vs_noise")}
PERFECT = num(noise["test"], "perfect_curve_penalty")
check = {(r["file"], r["check"]): num(r, "value") for r in rd("00_data_check")}
tt = {float(r["percentile"]): r for r in rd("04_train_vs_test")}
week = rd("05_by_week")
wk = {(r["week"], r["percentile"]): r for r in week}
runs = {(r["percentile"], r["from_week"]): r for r in rd("05_bias_runs") if r["status"] == "bias"}
band = {r["week"]: num(r, "noise_pp_95") for r in rd("00_expected_noise") if r["file"] == "test" and r["percentile"] == "10"}
age, preg = rd("06_by_mom_age"), rd("07_by_preg_num")
ai = {r["model"]: r for r in rd("08_ai_vs_final")}
day = {(r["model"], int(r["day_in_week"])): num(r, "observed_pct")
       for r in rd("08_day_in_week") if r["percentile"] == "10"}
ties = rd("02_test_ties_summary")
thr = rd("04_percentiles_by_week", W7D)
# הקנס באימון: על הריונות שהוסתרו מהמודל. לפולינומיאלי יש רק קנס על הנתונים שעליהם הותאם
_w7pen = {(r["model"], r["evaluation"]): num(r, "penalty") for r in rd("07_penalty", W7D)}
PEN_TRAIN = {FINAL: _w7pen[("quantile regression", "hidden")], "spline": _w7pen[("week 5 normal spline", "hidden")],
             "polynomial": next(num(r, "penalty_all_data") for r in rd("07_penalty_all", W5D) if r["model"] == "week4")}
BETTER = {r["method"]: r["leader_better_pct"] for r in rd("03_choice")}
JUMP10 = next(num(r, "mean_jump_pp") for r in ties if r["percentile"] == "10")
BY_CHANCE = next(r["outside_ci_by_chance"] for r in rd("00_expected_noise_summary") if r["file"] == "test")
N_W14 = wk[("14", "3")]["n_scans"]
formulas = {r["percentile"]: r["formula"] for r in rd("04_formulas", W7D)}
N_TEST = int(check[("test", "measurements")])
P10_W22 = num(wk[("22", "10")], "observed_pct")

# מה שכתוב בטקסט כעובדה נבדק כאן, כדי שלא יישאר ניסוח ישן אם הנתונים ישתנו
assert {k for k in runs} == {("3", "21"), ("5", "21"), ("10", "21"), ("10", "29"), ("5", "38"), ("10", "38")}
assert all(abs(num(r, "shift_needed_mm")) <= 1.0001 for r in runs.values())
assert {(r["group"], r["percentile"]) for r in age if r["status"] == "bias"} == {
    ("<25", "5"), ("30-34", "3"), ("30-34", "5"), ("30-34", "10")}
assert {(r["group"], r["percentile"]) for r in preg if r["status"] == "bias"} == {("2", "95"), ("3", "95"), ("2", "97.5")}


# ======================== כלי עזר לגרפים של השבוע ========================
def latin_ticks(ax):
    """תוויות ציר שהן מספרים או P3: מסומנות כאנגלית, כדי שלא יתהפכו"""
    for d in ax._element.iter(qn("a:defRPr")):
        d.set("lang", "en-US")


def no_axis(ax):
    ax.visible = False
    ax.has_major_gridlines = False


def plot_area(ch, x, y, w, h):
    """קובע בדיוק איפה אזור הציור בתוך הגרף (חלקים מ-0 עד 1), כדי שעמודות יתיישרו עם טבלה שלידן"""
    pa = ch._chartSpace.find(".//" + qn("c:plotArea"))
    old = pa.find(qn("c:layout"))
    if old is not None:
        pa.remove(old)
    lay = etree.Element(qn("c:layout"))
    m = etree.SubElement(lay, qn("c:manualLayout"))
    etree.SubElement(m, qn("c:layoutTarget")).set("val", "inner")
    for k in ("xMode", "yMode"):
        etree.SubElement(m, qn("c:" + k)).set("val", "edge")
    for k, v in (("x", x), ("y", y), ("w", w), ("h", h)):
        etree.SubElement(m, qn("c:" + k)).set("val", str(v))
    pa.insert(0, lay)


def group_chart(slide, x, w, p, rows, labels, ylim, unit, y=2.05, h=3.5, first=False):
    """אחוז מתחת לסף בכל קבוצה, עם רווח סמך 95%. כתום = הטיה, אפור = תקין, מקווקו = היעד."""
    z = [r for r in rows if r["percentile"] == p]
    cd = CategoryChartData()
    cd.categories = labels
    cd.add_series("היעד", [float(p)] * len(z))
    cd.add_series("אחוז בפועל", [num(r, "observed_pct") for r in z])
    ch = slide.shapes.add_chart(XL_CHART_TYPE.LINE_MARKERS, Inches(x), Inches(y), Inches(w), Inches(h), cd).chart
    ch.has_legend = False
    goal, obs = ch.plots[0].series
    goal.smooth = obs.smooth = False
    goal.marker.style = XL_MARKER_STYLE.NONE
    goal.format.line.color.rgb = RGBColor.from_string(TARGET)
    goal.format.line.width = Pt(1.75)
    goal.format.line.dash_style = MSO_LINE_DASH_STYLE.DASH
    obs.format.line.fill.background()
    for i, r in enumerate(z):
        bias = r["status"] == "bias"
        point_marker(obs, i, ORANGE if bias else TARGET, True, 12 if bias else 9)
        dl = obs.points[i].data_label
        rich_text(dl.text_frame, f1(r["observed_pct"]), 14 if bias else 13, ORANGE if bias else NAVY, bias)
        dl.position = XL_LABEL_POSITION.RIGHT
    error_bars(obs, [num(r, "boot_high_pct") - num(r, "observed_pct") for r in z],
               [num(r, "observed_pct") - num(r, "boot_low_pct") for r in z], ALT_LT, 1.75, xy=False)
    chart_title(ch, f"P{p}: היעד {p}%")
    style_axes(ch, None, "אחוז המדידות מתחת לסף" if first else None, ymin=ylim[0], ymax=ylim[1], yunit=unit)
    font_cs(ch.category_axis.tick_labels.font, 13)
    latin_ticks(ch.value_axis)
    return ch


# ======================== בניית המצגת ========================
prs = Presentation(TEMPLATE)
sld_ids = prs.slides._sldIdLst
for sld in list(sld_ids):                       # מוחקים את שקפי שבוע 7, ואת רשימת המקטעים שמפנה אליהם
    prs.part.drop_rel(sld.rId)
    sld_ids.remove(sld)
for ext in prs.part._element.findall(".//" + qn("p:extLst") + "/" + qn("p:ext")):
    if ext.find("{http://schemas.microsoft.com/office/powerpoint/2010/main}sectionLst") is not None:
        ext.getparent().remove(ext)
prs.core_properties.title = "BPD week 8"

# ---------- 1. שער ----------
s = prs.slides.add_slide(prs.slide_layouts[2])               # DARK
set_title(s, "בחירת המודל הסופי לאחוזוני BPD", size=44, color="FFFFFF")
textbox(s, 0.6, 4.0, 12.13, 0.5, [[T("השוואת חמש השיטות על קובץ הבדיקה, אפיון המודל שנבחר והמלצה לרופא", 22, False, "C9DCE8")]])
textbox(s, 0.6, 6.3, 12.13, 0.3, [[T("קבוצת BPD5  |  מעבדה סטטיסטית  |  שבוע 8  |  דצמבר 2026", 14, False, "9FB6C6")]])

# ---------- 2. מטרת הניתוח ----------
s = content_slide("מטרת הניתוח",
                  "בשבועות 4-7 בנינו חמש שיטות לחישוב אחוזוני BPD, כולן על מדידות מהשנים 2000-2007. "
                  "עכשיו צריך להמליץ לרופא על אחת מהן.", 2, "00_data_check.csv")
table(s, 0.6, 2.15, [4.6, 7.53], [
    ["השיטה", "איך מחושב הסף"],
    [NAMES["polynomial"], "נוסחה לממוצע ולפיזור"],
    [NAMES["spline"], "נוסחה לממוצע ולפיזור, גמישה יותר"],
    [NAMES["weekly_normal"], "טבלה, בהנחה שההתפלגות נורמלית"],
    [NAMES["weekly_empirical"], "טבלה, ישירות מהמדידות של כל שבוע"],
    [NAMES["quantile_regression"], "נוסחה נפרדת לכל אחוזון, בלי הנחת נורמליות"]], row_h=0.56, size=18, center=False)
bottom_box(s, [("הצעד הבא:", f"נשווה את כולן על קובץ הבדיקה: {N_TEST:,} מדידות מהשנים 2008-2010, שלא שימשו לבניית אף שיטה.")])

# ---------- 3. שיטת ההשוואה ----------
s = content_slide("שיטת ההשוואה",
                  "סף P10 טוב הוא סף שבאמת 10% מהמדידות נמצאות מתחתיו, בכל שבוע. הגרף מראה את זה עבור שיטה אחת, "
                  "ובכל שבוע רואים פער אחר מהיעד.", 3,
                  "05_by_week.csv, 00_expected_noise.csv, 00_expected_noise_summary.csv, 02_test_ties_summary.csv")
weeks = sorted(int(w) for w in band)
obs10 = [num(wk[(str(w), "10")], "observed_pct") for w in weeks]
ch = xy_chart(s, 0.6, 2.0, 7.5, 3.9, [
    dict(name="הטווח של 95% שרעש לבדו נותן", xs=weeks, ys=[10] * len(weeks), color="DCE3E8", width=9),
    dict(name="היעד", xs=[13, 40], ys=[10, 10], color=TARGET, width=1.75, dash=True),
    dict(name="אחוז המדידות מתחת ל-P10", xs=weeks, ys=obs10, color=ORANGE, width=2, marker=True, marker_size=7)])
ser = ch.plots[0].series
# רצועה רציפה: קו עבה בכל שבוע, ברוחב של שבוע אחד בציר ובלי כובע, באותו צבע כמו הקו שבמקרא
error_bars(ser[0], [band[str(w)] for w in weeks], [band[str(w)] for w in weeks], "DCE3E8", 17.5, cap=False)
chart_title(ch, "רגרסיית אחוזונים, P10 לפי שבוע")
style_axes(ch, "שבוע הריון", "אחוז המדידות מתחת לסף", xmin=13, xmax=40, xunit=1, ymin=0, ymax=18, yunit=2)
xa = ch.category_axis
xa.minimum_scale, xa.maximum_scale, xa.major_unit, xa.minor_unit = 12, 40, 2, 1
xa.major_tick_mark = xa.minor_tick_mark = XL_TICK_MARK.OUTSIDE
xa.tick_labels.number_format = '[<13]"";[>39]"";0'
for ax in (ch.category_axis, ch.value_axis):
    latin_ticks(ax)
i22 = weeks.index(22)
rich_text(ser[2].points[i22].data_label.text_frame, f"שבוע 22: {f1(P10_W22)}%", 14, ORANGE, True)
ser[2].points[i22].data_label.position = XL_LABEL_POSITION.BELOW
legend(ch)
card(s, 8.35, 1.89, 4.38, 1.62, "איך מסכמים? קנס האחוזונים",
     "ממוצע הפערים מהיעד, בכל השבועות ובכל האחוזונים. כל פער מותאם לאחוזון שלו.\vקנס נמוך = שיטה מדויקת.")
card(s, 8.35, 3.61, 4.38, 2.53, "למה לא מצפים ל-0?",
     [f"רעש: גם עקומה מושלמת תקבל קנס של כ-{f3(PERFECT)}.",
      "ערכים חוזרים: המדידות במילימטרים שלמים. הזזת הסף במ\"מ אחד מקפיצה את האחוז שמתחת ל-P10 "
      f"בכ-{JUMP10:.0f} נקודות, ולכן לרוב אי אפשר לפגוע בדיוק ביעד.",
      "בגרף: נקודה מחוץ לרצועה האפורה היא פער שקשה להסביר ברעש בלבד."])
bottom_box(s, [("מה מחפשים:", f"את השיטה עם הקנס הנמוך ביותר, כמה שיותר קרוב ל-{f3(PERFECT)}.")], y=6.24, h=0.78)

# ---------- 4. כל השבועות יחד ----------
s = content_slide("השוואת השיטות: כל השבועות יחד",
                  "אחוז המדידות בקובץ הבדיקה שנמצאות בפועל מתחת לכל סף. ככל שהמספר קרוב לשורת היעד, השיטה מדויקת יותר.",
                  4, "01_test_table.csv")
rows = [["אחוז המדידות מתחת לסף"] + PLABS, ["היעד"] + PCTS]
rows += [[NAMES[m]] + [f1(tab[m][p]) for p in PLABS] for m in ORDER]
table(s, 0.6, 2.05, [4.63] + [1.5] * 5, rows, row_h=0.46, size=18, target=(1,), highlight=(2,), blue=(7,))
bottom_box(s, [("מה רואים:", "רגרסיית האחוזונים קרובה ליעד בכל חמשת האחוזונים."),
               ("השאלה הבאה:", "טעויות בשבועות שונים יכולות להתקזז. האם היא מדויקת גם בכל שבוע בנפרד?")])

# ---------- 5. לפי שבוע ----------
s = content_slide("השוואת השיטות: לפי שבוע",
                  "בדקנו כל שיטה ב-130 צירופים: 26 שבועות כפול 5 אחוזונים. לכל שיטה הקנס, ובכמה צירופים היעד מחוץ לרווח "
                  "הסמך של 95%. השורה הראשונה היא נקודת ההשוואה: עקומה מושלמת, שטועה רק בגלל רעש.", 5,
                  "01_test_summary.csv, 00_expected_noise_summary.csv")
bars = [("עקומה מושלמת", PERFECT, "B9C3CA", "כ-" + BY_CHANCE)]
bars += [(NAMES[m], pen[m], ORANGE if m == FINAL else BLUE if m == "hadlock" else ALT, summ[m]["outside_ci_of_130"])
         for m in ORDER]
HEAD, ROW, TOP = 0.5, 0.48, 2.02                                     # שורת כותרת, ואחריה שורה לכל שיטה
box(s, 0.6, TOP, 8.9, HEAD, NAVY, None, [{"runs": [T("קנס האחוזונים. נמוך = מדויק יותר", 16, True, "FFFFFF")],
    "align": "ctr", "after": 0}], anchor=MSO_ANCHOR.MIDDLE, shape=MSO_SHAPE.RECTANGLE, name="Chart header")
ch = bar_chart(s, 0.6, TOP + HEAD, 8.9, ROW * len(bars), [b[0] for b in bars], [b[1] for b in bars], [b[2] for b in bars],
               horizontal=True, fmt="0.000", gap=45, label_size=16)
ch.has_title = False
style_axes(ch, ymin=0, ymax=0.16, yfmt="0.00")
no_axis(ch.value_axis)
ch.category_axis.reverse_order = True
ch.category_axis.major_tick_mark = XL_TICK_MARK.NONE
font_cs(ch.category_axis.tick_labels.font, 16)
plot_area(ch, 0.33, 0.0, 0.65, 1.0)
t = s.shapes.add_table(len(bars) + 1, 1, Inches(9.6), Inches(TOP), Inches(3.13), Inches(HEAD + ROW * len(bars))).table
t._tbl.tblPr.set("bandRow", "0")
for i, (label, b) in enumerate([("מחוץ לרווח הסמך, מתוך 130", None)] + [(b[3], b) for b in bars]):
    t.rows[i].height = Inches(HEAD if i == 0 else ROW)
    hi = b is not None and b[2] == ORANGE
    cell_fill(t.cell(i, 0), label, 16 if i == 0 else 18, i == 0 or hi, "FFFFFF" if i == 0 else ORANGE if hi else TEXT,
              NAVY if i == 0 else ROW_HI if hi else "FFFFFF")
assert min((int(summ[m]["outside_ci_of_130"]), m) for m in ORDER)[1] == FINAL
bottom_box(s, [("מסקנה:", "גם לפי שבוע רגרסיית האחוזונים מדויקת ביותר, וכל השיטות שלנו טובות בהרבה מ-Hadlock."),
               ("מה נשאר להכריע:", "ההבדל בין שלוש השיטות הראשונות קטן, ולכן הדיוק לבדו לא מספיק.")])

# ---------- 6. בחירת המודל ----------
s = content_slide("בחירת המודל הסופי",
                  "שלוש שיטות קרובות מאוד בדיוק, ולכן שוקלים גם את פשטות הנוסחה ואת הגמישות להוספת אחוזונים.",
                  6, "03_choice.csv, 03_considerations.csv, week 7/output/07_penalty.csv, week 5/output/07_penalty_all.csv")
rows = [["השיטה", "קנס בבדיקה", "קנס באימון", "מספר המקדמים", "הוספת אחוזון חדש"]]
for m in ORDER[:3]:
    rows.append([NAMES[m], f3(pen[m]), f3(PEN_TRAIN[m]) + ("*" if m == "polynomial" else ""), cons[m]["n_coefficients"],
                 "מיידית" if cons[m]["any_percentile"] == "TRUE" else "דורשת התאמה חדשה"])
table(s, 0.6, 1.8, [3.6, 1.95, 1.95, 2.0, 2.63], rows, row_h=0.46, size=18, highlight=(1,))
caption(s, 0.6, 3.68, 12.13, "קנס באימון: על הריונות שהוסתרו מהמודל בזמן ההתאמה. בפולינומיאלית (*) הוא חושב על הנתונים שעליהם "
        "הותאמה, וזה דווקא יתרון עבורה.", h=0.34, size=14)
assert min(PEN_TRAIN, key=PEN_TRAIN.get) == FINAL
box(s, 0.6, 4.12, 12.13, 2.8, GOLD_BG, GOLD_LN, [
    [T("איזה מודל נמליץ לרופא?", 20, True, GOLD_TX)],
    [T("בחרנו: ", 18, True, NAVY), T("רגרסיית אחוזונים.", 18, True, ORANGE)],
    [T("למה: ", 18, True, NAVY), T("הדיוק הוא השיקול החשוב ביותר, והיא המדויקת ביותר בבדיקה ובאימון. כשדגמנו מחדש את קובץ הבדיקה, "
       f"היא ניצחה את splines ב-{float(BETTER['spline']):.0f}% מהדגימות ואת הפולינומיאלית ב-{float(BETTER['polynomial']):.0f}%.", 18)],
    [T("המחיר: ", 18, True, NAVY), T("יותר מקדמים, ופחות גמישות לאחוזונים נוספים.", 18)],
    [T("גילוי נאות: ", 18, True, NAVY),
     T("ההבדל בבדיקה על גבול הרעש. לפי הכלל שקבענו מראש, במצב כזה בוחרים במודל הפשוט, הפולינומיאלי. "
       "סטינו מהכלל אחרי שראינו את התוצאות.", 18)]],
    anchor=MSO_ANCHOR.MIDDLE, after=4, inset=0.15, name="Decision")

# ---------- 7. העקומות ----------
s = content_slide("המודל הסופי: העקומות",
                  "חמש העקומות של המודל שבחרנו, על נתוני קובץ הבדיקה. בכחול: Hadlock, השיטה שבשימוש היום.",
                  7, "03_final_curves_slide.png, 01_test_coverage.csv, week 7/output/04_percentiles_by_week.csv")
s.shapes.add_picture(os.path.join(OUTD, "03_final_curves_slide.png"), Inches(0.6), Inches(1.75), width=Inches(12.1))
had = [num(r, "hadlock_P10") - num(r, "P10") for r in thr if 22 <= float(r["week"]) <= 25]
assert min(had) > 1
bottom_box(s, [("מה רואים:", "העקומות מלוות את הנתונים ברוב ההריון (שקף 10 מראה איפה פחות)."),
               ("ההבדל מ-Hadlock:", f"בשבועות 22-25 סף P10 שלו גבוה ב-{min(had):.0f} עד {max(had):.0f} מ\"מ, "
                "והוא מסמן יותר מדי עוברים כקטנים.")])

# ---------- 8. הנוסחה ----------
s = content_slide("המודל הסופי: הנוסחה",
                  "כדי לחשב סף מציבים בנוסחה את w, גיל ההריון בשבועות (22 שבועות ו-3 ימים הם 22.43). "
                  "אותה נוסחה לכל האחוזונים, עם מקדמים שונים.", 8,
                  "week 7/output/04_formulas.csv, week 7/output/04_percentiles_by_week.csv")
box(s, 0.6, 2.05, 12.13, 0.72, "FFFFFF", BORDER, [
    {"runs": [T("P(w) = b0 + b1·w + b2·w² + b3·w³ + b4·(w−21)³₊ + b5·(w−23)³₊ + b6·(w−26)³₊", 20, True, NAVY)],
     "align": "ctr", "rtl": False, "after": 0}], anchor=MSO_ANCHOR.MIDDLE, name="Formula")
rows = [["", "b0", "b1", "b2", "b3", "b4", "b5", "b6"]]
for p in PCTS:
    parts = re.findall(r"(^|[+-] )\s*(-?[0-9.]+)(?=\*| |$)", formulas[p])
    co = [(sg.strip() if sg.strip() == "-" else "") + v for sg, v in parts]
    assert len(co) == 7, (formulas[p], co)
    rows.append(["P" + p] + [c.replace("-", "−") for c in co])
table(s, 0.6, 2.95, [1.0] + [1.59] * 7, rows, row_h=0.44, size=16, rtl=False)
p10_22 = next(num(r, "P10") for r in thr if float(r["week"]) == 22)
bottom_box(s, [("איך קוראים את הנוסחה:", "איבר עם הסימן ₊ שווה 0 עד השבוע שבסוגריים, ולכן קצב הגדילה יכול להשתנות "
                "בשבועות 21, 23 ו-26."),
               ("דוגמה:", f"בתחילת שבוע 22, סף P10 הוא {p10_22:.1f} מ\"מ.")], y=5.8, h=1.15)

# ---------- 9. בדיקה מול אימון ----------
s = content_slide("אימות המודל: קובץ הבדיקה מול קובץ האימון",
                  "האם היה חשוב לחלק את הנתונים? בכל השבועות יחד הקבצים דומים: מתחת ל-P10 נמצאים "
                  f"{f1(tt[10]['train_pct'])}% באימון ו-{f1(tt[10]['test_pct'])}% בבדיקה. לפי שבוע רואים הבדל.", 9,
                  "04_train_vs_test.csv, 04_penalty_vs_noise.csv")
ch = multi_bar_chart(s, 1.9, 2.0, 9.5, 3.9, ["קובץ האימון", "קובץ הבדיקה"],
                     [("המודל הסופי", [num(noise[f], "penalty") for f in ("train", "test")], ORANGE),
                      ("עקומה מושלמת, רעש בלבד", [num(noise[f], "perfect_curve_penalty") for f in ("train", "test")], "B9C3CA")],
                     fmt="0.000", gap=90, label_size=18)
chart_title(ch, "קנס האחוזונים לפי שבוע. נמוך = מדויק יותר")
style_axes(ch, ymin=0, ymax=0.08, yfmt="0.00")
no_axis(ch.value_axis)
font_cs(ch.category_axis.tick_labels.font, 16)
legend(ch)
font_cs(ch.legend.font, 15)
bottom_box(s, [("התשובה:", "כן, החלוקה הייתה חשובה. בבדיקה יש טעות מעבר לרעש, שלא רואים באימון."),
               ("ההסבר הסביר:", "שוני בין שנים, ולא התאמת יתר. על הריונות שהוסתרו מהמודל באותן שנים הקנס היה רק "
                f"{f3(PEN_TRAIN[FINAL])}.")], y=5.97, h=0.98, important=True)

# ---------- 10. לפי שבוע ----------
s = content_slide("אפיון המודל: לפי שבוע הריון",
                  "באילו שבועות הסף מוטה, ולאיזה כיוון? הטיה = האחוז בפועל רחוק מהיעד מעבר לרעש, "
                  "לאותו כיוון, בשני שבועות רצופים לפחות.", 10, "05_by_week.csv, 05_bias_runs.csv")
lab_w, cw = 1.11, 0.4235
gf = s.shapes.add_table(6, 27, Inches(0.6), Inches(2.2), Inches(lab_w + cw * 26), Inches(0.5 * 6))
t = gf.table
t._tbl.tblPr.set("rtl", "0")
t._tbl.tblPr.set("bandRow", "0")
for j in range(27):
    t.columns[j].width = Inches(lab_w if j == 0 else cw)
for i in range(6):
    t.rows[i].height = Inches(0.5)
    for j in range(27):
        c = t.cell(i, j)
        if i == 0:
            cell_fill(c, "שבוע" if j == 0 else str(13 + j), 14, True, "FFFFFF", NAVY)
        elif j == 0:
            cell_fill(c, PLABS[i - 1], 18, True, NAVY, "FFFFFF")
        else:
            r = wk[(str(13 + j), PCTS[i - 1])]
            if r["status"] == "bias":
                under = r["direction"] == "under"
                cell_fill(c, "▼" if under else "▲", 18, True, "FFFFFF" if under else ORANGE, ORANGE if under else "F6CDB5")
            elif r["status"] == "suspicion":
                cell_fill(c, "▽" if r["direction"] == "under" else "△", 14, False, MUTED, "FFFFFF")
            else:
                cell_fill(c, "", 14, False, TEXT, "FFFFFF")
        if i or j:
            c._tc.get_or_add_tcPr().set("marL", "0")
            c._tc.get_or_add_tcPr().set("marR", "0")
textbox(s, 0.6, 5.28, 12.13, 0.42, [{"runs": [
    T("▼", 18, True, ORANGE), T(" הסף נמוך מדי (בחסר)      ", 16),
    T("▲", 18, True, "E3A07A"), T(" הסף גבוה מדי (ביתר)      ", 16),
    T("▽ △", 16, False, MUTED), T(" חריגה של שבוע בודד, חשד בלבד      ריק: תקין", 16)],
    "align": "ctr", "after": 0}], name="Legend")
assert all(wk[("14", p)]["direction"] == "under" and wk[("14", p)]["status"] == "suspicion" for p in ("3", "5", "10"))
bottom_box(s, [("עובר קטן עלול להתפספס:", f"בשבועות 21-23 הספים P3, P5 ו-P10 נמוכים מדי (רק {f1(runs[('3', '21')]['observed_pct'])}% מתחת ל-P3)."),
               ("עובר תקין עלול להיות מסומן:", "P10 גבוה מדי בשבועות 29-30, ו-P5 ו-P10 בשבועות 38-39."),
               ("לא ברור:", f"בשבוע 14 יש רק {N_W14} מדידות, והספים הנמוכים נראים נמוכים מדי.")], y=5.78, h=1.22)

# ---------- 11. גיל האם ----------
s = content_slide("אפיון המודל: לפי גיל האם",
                  "המודל לא מכיר את גיל האם. האם הוא מתאים לכל הגילים? הקו האנכי הוא רווח סמך 95%. "
                  "כתום = הטיה: היעד מחוץ לרווח הסמך, והסטייה חוזרת באותו כיוון גם באימון.", 11, "06_by_mom_age.csv")
AGES = ["עד 24", "25-29", "30-34", "35-39", "40+"]
for k, (p, lim, u) in enumerate((("3", (0, 6), 1), ("5", (0, 10), 2), ("10", (0, 15), 3))):
    group_chart(s, 0.6 + k * 4.08, 3.97, p, age, AGES, lim, u, first=k == 0)
caption(s, 0.6, 5.55, 12.13, "ציר אופקי: גיל האם. ב-P95 וב-P97.5 לא נמצאה הטיה באף גיל.", h=0.34, align="ctr", size=15)
n40 = next(r["n_scans"] for r in age if r["group"] == "40+")
bottom_box(s, [("מסקנה:", "עד גיל 24 הסף הנמוך מעט גבוה מדי (ביתר), ובגיל 30-34 מעט נמוך מדי (בחסר), בכחצי מ\"מ."),
               ("מגבלה:", f"מגיל 40 יש רק {n40} מדידות, ולכן אי אפשר לקבוע.")])

# ---------- 12. מספר הריון ----------
s = content_slide("אפיון המודל: לפי מספר הריון",
                  "אותה בדיקה, הפעם לפי מספר ההריון של האם. כתום = הטיה, והקו האנכי הוא רווח סמך 95%.",
                  12, "07_by_preg_num.csv")
PREGS = ["ראשון", "שני", "שלישי", "רביעי ומעלה", "לא ידוע"]
for k, (p, lim, u) in enumerate((("95", (92, 100), 2), ("97.5", (95, 100), 1))):
    group_chart(s, 0.6 + k * 6.12, 6.0, p, preg, PREGS, lim, u, y=1.85, h=3.7, first=k == 0)
caption(s, 0.6, 5.55, 12.13, "ציר אופקי: מספר ההריון. ב-P3, ב-P5 וב-P10 לא נמצאה הטיה.", h=0.34, align="ctr", size=15)
bottom_box(s, [("מסקנה:", "בהריון שני ושלישי הסף הגבוה מעט גבוה מדי (ביתר), ועובר גדול עלול לא להיות מסומן."),
               ("הסתייגות:", "ההטיה חלשה, כי בקובץ האימון היא כמעט לא קיימת.")])

# ---------- 13. מול ה-AI ----------
s = content_slide("השוואה למודל ה-AI משבוע 1",
                  f"בשבוע 1 ה-AI קבע סף אחד לכל שבוע הריון. הקנס שלו {f3(ai['ai_published']['penalty'])}, לעומת {f3(pen[FINAL])} "
                  "במודל הסופי, אף שהוא ראה גם את שנות הבדיקה. בחישוב הוגן, משנות האימון בלבד, הקנס שלו "
                  f"{f3(ai['ai_train_years']['penalty'])}.",
                  13, "08_ai_vs_final.csv, 08_day_in_week.csv")
cd = CategoryChartData()
cd.categories = [str(d + 1) for d in range(7)]
cd.add_series("היעד", [10] * 7)
cd.add_series("ה-AI משבוע 1", [day[("ai_published", d)] for d in range(7)])
cd.add_series("המודל הסופי", [day[("final", d)] for d in range(7)])
ch = s.shapes.add_chart(XL_CHART_TYPE.LINE_MARKERS, Inches(0.6), Inches(2.0), Inches(12.13), Inches(3.72), cd).chart
for ser, col, w in zip(ch.plots[0].series, (TARGET, ALT, ORANGE), (1.75, 2.75, 2.75)):
    ser.smooth = False
    ser.format.line.color.rgb = RGBColor.from_string(col)
    ser.format.line.width = Pt(w)
    if col == TARGET:
        ser.format.line.dash_style = MSO_LINE_DASH_STYLE.DASH
        ser.marker.style = XL_MARKER_STYLE.NONE
        continue
    # סמן ברמת הסדרה, כדי שגם המקרא יציג עיגול בצבע הקו ולא סמן ברירת מחדל
    ser.marker.style = XL_MARKER_STYLE.CIRCLE
    ser.marker.size = 8
    ser.marker.format.fill.solid()
    ser.marker.format.fill.fore_color.rgb = RGBColor.from_string(col)
    ser.marker.format.line.color.rgb = RGBColor.from_string(col)
    vals = [day[("final" if col == ORANGE else "ai_published", d)] for d in range(7)]
    for i in range(7):
        point_marker(ser, i, col, True, 8)
    for i in (0, 6):
        dl = ser.points[i].data_label
        rich_text(dl.text_frame, f1(vals[i]) + "%", 16, col, True)
        dl.position = XL_LABEL_POSITION.ABOVE if (col == ALT or i == 6) else XL_LABEL_POSITION.BELOW
chart_title(ch, "אחוז המדידות מתחת ל-P10 בכל יום בשבוע ההריון")
style_axes(ch, "היום בתוך שבוע ההריון", "אחוז המדידות מתחת לסף", ymin=0, ymax=16, yunit=2)
latin_ticks(ch.value_axis)
legend(ch)
font_cs(ch.legend.font, 15)
assert num(ai["ai_published"], "penalty") < pen["hadlock"] / 1.5
bottom_box(s, [("האם ה-AI היה סביר?", f"כן, כהתחלה: הקנס שלו נמוך בהרבה מזה של Hadlock ({f3(pen['hadlock'])})."),
               ("מה הוא פספס:", "העובר גדל גם בתוך השבוע, ולכן הסף שלו גבוה מדי בתחילת השבוע ונמוך מדי בסופו. "
                "הוא גם לא שמר נתונים לבדיקה, ולא בדק כמה מדידות באמת נמצאות מתחת לכל סף.")], y=5.78, h=1.22)

# ---------- 14. סיכום ----------
s = content_slide("סיכום והמלצה לרופא", None, 14, "07_bias_summary.csv, 01_test_table.csv")
box(s, 0.6, 1.2, 12.13, 1.2, GOLD_BG, GOLD_LN, [
    [T("ההמלצה: ", 20, True, GOLD_TX), T("להשתמש ברגרסיית אחוזונים במקום ב-Hadlock, בשבועות 15-39. בשבוע 14 בזהירות.", 20, True, NAVY)],
    [T(f"מתחת ל-P3 נמצאים {f1(tab[FINAL]['P3'])}% מהמדידות, לעומת {f1(tab['hadlock']['P3'])}% ב-Hadlock (היעד 3%).", 18)]],
    anchor=MSO_ANCHOR.MIDDLE, inset=0.15, name="Decision")
textbox(s, 0.6, 2.6, 12.13, 0.45, [[T("מתי להיזהר כשהמדידה קרובה לסף? חוץ משבוע 14, ההטיות קטנות, עד 1 מ\"מ בערך:", 18)]], name="Context")
table(s, 0.6, 3.15, [3.5, 5.2, 3.43], [
    ["מה קורה לסף", "מתי", "המשמעות"],
    ["נמוך מדי (בחסר)", "P3, P5 ו-P10: שבועות 21-23, וגם אם בגיל 30-34", "עובר קטן עלול להתפספס"],
    ["גבוה מדי (ביתר)", "P10: שבועות 29-30. P5 ו-P10: שבועות 38-39. P5: אם עד גיל 24", "עובר תקין עלול להיות מסומן"],
    ["גבוה מדי (ביתר), הטיה חלשה", "P95: הריון שני ושלישי. P97.5: הריון שני", "עובר גדול עלול להתפספס"],
    ["לא אמין, כנראה נמוך מדי", f"P3, P5 ו-P10: שבוע 14, רק {N_W14} מדידות", "לא להסתמך על המודל לבדו"]], row_h=0.7, size=18, center=False)

# ---------- נספח (מוסתר) ----------
s = content_slide("נספח: הספים לכל שבוע", "הסף במ\"מ בתחילת כל שבוע הריון, לפי המודל הסופי.", 15,
                  "week 7/output/04_percentiles_by_week.csv", hidden=True)
full = [r for r in thr]
for k, part in enumerate((full[:14], full[14:])):
    table(s, 0.6 + (1 - k) * 6.2, 1.65, [1.2] + [0.94] * 5,
          [["שבוע"] + PLABS] + [[f"{float(r['week']):.0f}"] + [f1(r[p]) for p in PLABS] for r in part], row_h=0.345, size=13)
for title, png, ctx, h in (
        ("נספח: כל השיטות לפי שבוע", "01_test_coverage.png",
         "נקודה מלאה: היעד מחוץ לרווח הסמך. אפור: הטווח שרעש לבדו נותן.", 5.4),
        ("נספח: גיל האם, כל האחוזונים, בדיקה ואימון", "06_by_mom_age.png", None, 5.6),
        ("נספח: מספר הריון, כל האחוזונים, בדיקה ואימון", "07_by_preg_num.png", None, 5.6)):
    n = len(prs.slides) + 1
    s = content_slide(title, ctx, n, png, hidden=True)
    pic = s.shapes.add_picture(os.path.join(OUTD, png), Inches(0.6), Inches(1.6 if ctx else 1.25), height=Inches(h))
    if pic.width > Inches(12.13):
        pic.height = int(pic.height * Inches(12.13) / pic.width)
        pic.width = Inches(12.13)
    pic.left = int((prs.slide_width - pic.width) / 2)

prs.save(OUT)
print("saved", OUT, len(prs.slides), "slides")
