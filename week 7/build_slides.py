# -*- coding: utf-8 -*-
"""
בניית המצגת של שבוע 7 מתוך הפלטים של bpd_week7.R (README שבוע 7, החלטה 10).

התבנית: המצגת הסופית של שבוע 6, כולל העריכות הידניות שנעשו בה ב-PowerPoint
(אותן פריסות, גופן Assistant וצבעים). השקפים שלה נמחקים, ושקפים חדשים נבנים על
אותן פריסות, באותו סגנון: כותרת עם משפט מסקנה, פס התקדמות של ארבעה שלבים,
כרטיסים ומלבני החלטה בזהב. כלי העזר הועתקו מ-week 6/build_slides.py.
הגרפים: מה שאפשר בנוי כגרף של PowerPoint, כמו בשבוע 5 (אותו גופן, צבעים וכותרת
בתוך הגרף), מהנתונים שב-CSV. שלושה גרפים נשארים תמונה מ-R: הגרף המרכזי וגרף
הקצוות, שמציירים אלפי מדידות, והנספח עם חמשת האחוזונים (README, החלטה 10). כל מספר בשקפים נקרא מקובץ CSV ב-week 7/output (או משבוע 6), כך
שאחרי הרצה מחדש של קוד ה-R מספיק להריץ גם את הקובץ הזה.

הרצה מתיקיית השורש:  python3 "week 7/build_slides.py"
דרישות: python-pptx, lxml.
"""
import csv
import os

from lxml import etree
from pptx import Presentation
from pptx.chart.data import CategoryChartData, XyChartData
from pptx.dml.color import RGBColor
from pptx.enum.chart import (XL_AXIS_CROSSES, XL_CHART_TYPE, XL_LABEL_POSITION, XL_LEGEND_POSITION,
                             XL_MARKER_STYLE, XL_TICK_MARK)
from pptx.enum.dml import MSO_LINE_DASH_STYLE
from pptx.enum.shapes import MSO_SHAPE
from pptx.enum.text import MSO_ANCHOR, MSO_AUTO_SIZE
from pptx.oxml.ns import qn
from pptx.util import Inches, Pt

TEMPLATE = os.path.join("week 6", "BPD_week6_presentation.pptx")
OUT = os.path.join("week 7", "BPD_week7_presentation.pptx")
OUTD = os.path.join("week 7", "output")
W6D = os.path.join("week 6", "output")

# ---- צבעים: כמו בשבועות 3–6 ----
NAVY, TEXT, MUTED = "14303F", "4F606C", "7A8C99"
GOLD_BG, GOLD_LN, GOLD_TX = "FBF1DF", "B8862E", "7A5212"
CARD, BORDER, GRID, AXIS = "EEF3F6", "D5DDE3", "E3E8EC", "B9C3CA"
ROW_ALT, ROW_HI = "F5F8FA", "FBE8DD"
TRACK_OFF_TX = "5E707D"
# משמעות קבועה, כמו בגרפי ה-R של שבוע 7: כתום = רגרסיית הקוונטילים (המודל שנבחר),
# אפור-כחלחל = הספליין הנורמלי של שבוע 5, כחול = Hadlock, אפור = היעד.
ORANGE, ORANGE_LT = "C2510F", "E3A07A"
ALT, ALT_LT = "4F606C", "A9B5BE"
BLUE, TARGET = "0B6AA8", "8C969E"
HIGHLIGHT_BAR = NAVY

PCTS = [3, 5, 10, 95, 97.5]
TRACKER = ["1. השיטה", "2. הבחירה", "3. העקומות", "4. הבדיקה"]


# ======================== כלי עזר לטקסט ========================
def T(text, size=16, bold=False, color=TEXT):
    return (text, size, bold, color)


def style_run(r, size, bold=False, color=TEXT, font="Assistant"):
    f = r.font
    f.size = Pt(size)
    f.bold = bold
    f.color.rgb = RGBColor.from_string(color)
    rPr = r._r.get_or_add_rPr()
    rPr.set("lang", "he-IL")
    for tag in ("a:latin", "a:cs"):
        el = rPr.find(qn(tag))
        if el is None:
            el = etree.SubElement(rPr, qn(tag))
        el.set("typeface", font)


def has_hebrew(s):
    return any("֐" <= ch <= "׿" for ch in str(s))


def add_para(tf, runs, first, align="r", rtl=True, after=4):
    p = tf.paragraphs[0] if first else tf.add_paragraph()
    pPr = p._p.get_or_add_pPr()
    pPr.set("algn", align)
    pPr.set("rtl", "1" if rtl else "0")
    p.space_after = Pt(after)
    for text, size, bold, color in runs:
        r = p.add_run()
        r.text = text
        style_run(r, size, bold, color)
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


def decision(slide, x, y, w, h, question, items):
    """מלבן החלטה בגוון זהב, כמו בשבועות 4–5: השאלה, בחרנו, למה, המחיר."""
    paras = [[T(question, 18, True, GOLD_TX)]]
    paras += [[T(k + ": ", 16, True, NAVY), T(v, 16, False, TEXT)] for k, v in items]
    return box(slide, x, y, w, h, GOLD_BG, GOLD_LN, paras, after=5, name="Decision")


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


def set_title(slide, text, size=28):
    # בתבנית הכותרת היא placeholder מסוג title עם idx=100, ולכן shapes.title לא מוצא אותה
    ph = next(sh for sh in slide.placeholders if "TITLE" in str(sh.placeholder_format.type))
    tf = ph.text_frame
    tf.text = ""
    p = tf.paragraphs[0]
    p._p.get_or_add_pPr().set("rtl", "1")
    r = p.add_run()
    r.text = text
    r.font.size = Pt(size)
    rPr = r._r.get_or_add_rPr()
    rPr.set("lang", "he-IL")
    etree.SubElement(rPr, qn("a:latin")).set("typeface", "Assistant")
    etree.SubElement(rPr, qn("a:cs")).set("typeface", "Assistant")


def tracker(slide, active):
    xs = [4.51, 3.21, 1.90, 0.60]
    for i, (label, x) in enumerate(zip(TRACKER, xs)):
        on = (i + 1) == active
        shp = box(slide, x, 0.49, 1.22, 0.33, NAVY if on else CARD, None,
                  [{"runs": [T(label, 14, on, "FFFFFF" if on else TRACK_OFF_TX)], "align": "ctr", "after": 0}],
                  inset=0, anchor=MSO_ANCHOR.MIDDLE, name=f"Tracker {i + 1}")
        shp.adjustments[0] = 0.5


def content_slide(prs, title, subtitle, n, active=None, notes=None, hidden=False):
    s = prs.slides.add_slide(prs.slide_layouts[1])          # CONTENT
    set_title(s, title)
    if subtitle:
        textbox(s, 0.6, 1.06, 12.13, 0.36, [[T(subtitle, 16, False, TEXT)]], name="Conclusion")
    if active:
        tracker(s, active)
    page_number(s, n)
    if notes:
        s.notes_slide.notes_text_frame.text = notes
    if hidden:
        s._element.set("show", "0")
    return s


# ======================== טבלאות ========================
def _ln(parent, tag):
    ln = etree.SubElement(parent, qn(tag))
    ln.set("w", "6350")
    sf = etree.SubElement(ln, qn("a:solidFill"))
    etree.SubElement(sf, qn("a:srgbClr")).set("val", BORDER)


def table(slide, x, y, col_w, rows, row_h=0.36, size=13, highlight=(), first_col_bold=True):
    """rows[0] = כותרת. העמודה הראשונה היא הימנית (טבלה מימין לשמאל).
    תא בלי עברית נכתב משמאל לימין, כדי שסוגריים וסימנים לא יתהפכו."""
    nr, nc = len(rows), len(rows[0])
    gf = slide.shapes.add_table(nr, nc, Inches(x), Inches(y), Inches(sum(col_w)), Inches(row_h * nr))
    tbl = gf.table
    tblPr = tbl._tbl.tblPr
    tblPr.set("rtl", "1")
    tblPr.set("bandRow", "0")
    for j, w in enumerate(col_w):
        tbl.columns[j].width = Inches(w)
    for i in range(nr):
        tbl.rows[i].height = Inches(row_h)
    for i, row in enumerate(rows):
        for j, val in enumerate(row):
            cell = tbl.cell(i, j)
            head, hi = i == 0, i in highlight
            heb = has_hebrew(val)
            if head:
                color, bold, fill = "FFFFFF", True, NAVY
            else:
                fill = ROW_HI if hi else ("FFFFFF" if i % 2 else ROW_ALT)
                color = ORANGE if (hi and j == 0) else (NAVY if j == 0 else TEXT)
                bold = (j == 0 and first_col_bold) or hi
            align = "r" if (heb and j == 0 and not head) else "ctr"
            tf = cell.text_frame
            tf.word_wrap = True
            add_para(tf, [T(str(val), size, bold, color)], True, align=align, rtl=heb, after=0)
            tcPr = cell._tc.get_or_add_tcPr()
            for k in list(tcPr):
                tcPr.remove(k)
            for a, v in (("marL", "54864"), ("marR", "54864"), ("marT", "27432"), ("marB", "27432"), ("anchor", "ctr")):
                tcPr.set(a, v)
            for tag in ("a:lnL", "a:lnR", "a:lnT", "a:lnB"):
                _ln(tcPr, tag)
            sf = etree.SubElement(tcPr, qn("a:solidFill"))
            etree.SubElement(sf, qn("a:srgbClr")).set("val", fill)
    return gf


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


def manual_legend(slide, y, items, right):
    """מקרא מצורות, מימין לשמאל: קו או נקודה בצבע, ולידם התווית."""
    from pptx.enum.shapes import MSO_CONNECTOR
    x = right
    for kind, color, label in items:
        x -= 0.45
        if kind == "line":
            ln = slide.shapes.add_connector(MSO_CONNECTOR.STRAIGHT, Inches(x), Inches(y + 0.15),
                                            Inches(x + 0.35), Inches(y + 0.15))
            ln.line.color.rgb = RGBColor.from_string(color)
            ln.line.width = Pt(2.25)
        else:
            box(slide, x + 0.11, y + 0.08, 0.14, 0.14, color, None, shape=MSO_SHAPE.OVAL)
        x -= 1.1
        textbox(slide, x, y, 1.05, 0.3, [{"runs": [T(label, 13.5, False, TEXT)], "align": "r", "after": 0}])
        x -= 0.25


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


# ======================== נתונים ========================
def rd(name, d=OUTD):
    with open(os.path.join(d, name), encoding="utf-8") as f:
        return list(csv.DictReader(f))


def num(r, k):
    return float(r[k])


def plab(p):
    return "P" + ("%g" % p)


def pct(v, d=2):
    return f"{float(v):.{d}f}%"


def f4(v):
    return f"{float(v):.4f}"


def knots(spec):
    """'spline | knots: 21, 23, 26' -> '21, 23, 26'"""
    return spec.split("knots: ")[1]


def short_name(cand, spec_of):
    s = spec_of[cand]
    return f"פולינום {s.split()[-1]}" if s.startswith("poly") else knots(s)


data_check = {r["check"]: r["value"] for r in rd("00_data_check.csv")}
cands = rd("02_candidates.csv")
choice = rd("03_choice.csv")
preview = {r["method"]: r for r in rd("03_penalty_preview.csv")}
stability = rd("03_stability.csv")
final_models = rd("04_final_models.csv")
formulas = rd("04_formulas.csv")
pbw = {int(float(r["week"])): r for r in rd("04_percentiles_by_week.csv")}
sanity = {r["check"]: r for r in rd("05_sanity_checks.csv")}
asym = rd("05_asymmetry.csv")
asym_all = {r["quantity"]: num(r, "value") for r in rd("05_asymmetry_overall.csv")}
edge_data = {r["age_range"]: r for r in rd("05_edge_data.csv")}
gaps = {int(float(r["week"])): r for r in rd("05_gaps_by_week.csv")}
cov = rd("07_coverage.csv")
cs = {(r["model"], r["evaluation"], r["percentile"]): r for r in rd("07_coverage_summary.csv")}
pen = {(r["model"], r["evaluation"]): r for r in rd("07_penalty.csv")}
overfit = {r["model"]: r for r in rd("07_overfit_check.csv")}
day = {(r["model"], float(r["percentile"])): r for r in rd("07_day_in_week_summary.csv")}
edge = {(r["model"], r["age_range"], float(r["percentile"])): r for r in rd("07_edge_check.csv")}
first_look = {float(r["percentile"]): r for r in rd("01_first_look_coverage.csv")}
first_week = rd("01_first_look_by_week.csv")
timing = rd("01_timing.csv")
summary = {r["model"]: r for r in rd("08_summary.csv")}
w6_day = {(r["method"], r["evaluation"], float(r["percentile"])): r for r in rd("08_day_in_week_summary.csv", W6D)}

QR, W5, HAD, KUR = "quantile regression", "week 5 normal spline", "hadlock", "kurmanavicius"


def below(model, p, ev="hidden"):
    return num(cs[(model, ev, "%g" % p)], "all_observed_pct")


def outside(model, p="total of 130", ev="hidden"):
    key = p if isinstance(p, str) else "%g" % p
    return int(float(cs[(model, ev, key)]["weeks_outside_ci"]))


def penalty(model, ev="hidden"):
    return num(pen[(model, ev)], "penalty")


def cov_week(model, p, week, ev="hidden"):
    r = next(r for r in cov if r["model"] == model and r["evaluation"] == ev and r["week"] == str(week)
             and float(r["percentile"]) == p)
    return num(r, "observed_pct")


# מספרים שחוזרים בכמה שקפים
N_MEAS = int(data_check["measurements"])
N_PREG = int(data_check["pregnancies"])
CHOSEN = choice[0]["final_choice"]
spec_of = {r["candidate"]: r["spec"] for r in cands}
CHOSEN_KNOTS = knots(spec_of[CHOSEN])                                   # "21, 23, 26"
PRESET = choice[0]["preset_final_choice"]
PRESET_KNOTS = knots(spec_of[PRESET])                                   # "23, 31"
assert all(r["final_choice"] == CHOSEN for r in choice)                 # אותו מבנה לכל האחוזונים
N_CAND = len({r["candidate"] for r in cands if r["kind"] == "candidate"})
N_POLY = len({r["candidate"] for r in cands if r["family"] == "poly"})
N_COEF = len([r for r in final_models if float(r["percentile"]) == 3])
N_COEF_PRESET = int(next(r["coefs"] for r in cands if r["candidate"] == PRESET))
PEN_QR, PEN_W5, PEN_HAD = penalty(QR), penalty(W5), penalty(HAD)
SE_QR = num(pen[(QR, "hidden")], "penalty_se")
OUT_QR, OUT_W5, OUT_HAD, OUT_KUR = outside(QR), outside(W5), outside(HAD), outside(KUR)
EXPECTED_OUT = 0.05 * 26                                               # 5% מתוך 26 שבועות, במקרה
P3_QR, P3_W5, P5_QR, P5_W5 = below(QR, 3), below(W5, 3), below(QR, 5), below(W5, 5)
RATIO_LOSS = 0.97 / 0.03
# ב-P3: כמה פעמים טעות התקן הרגילה גדולה מהמזווגת, ובכמה טעויות תקן מזווגות 23, 31 גרוע
pre_rows = {float(r["percentile"]): r for r in cands if r["candidate"] == PRESET}
best_rows = {float(r["percentile"]): min((x for x in cands if x["kind"] == "candidate" and x["percentile"] == r["percentile"]),
                                         key=lambda x: num(x, "pinball")) for r in cands if r["candidate"] == PRESET}
SE_RATIO = [num(best_rows[p], "pinball_se") / num(pre_rows[p], "paired_se") for p in (3, 5, 10)]
EXCESS = [num(pre_rows[p], "excess_paired_se") for p in (3, 5, 10)]
# מקום הספליין שנבחר בדירוג ה-pinball בכל אחוזון
RANKS = {}
for p in PCTS:
    rows = sorted((r for r in cands if r["kind"] == "candidate" and float(r["percentile"]) == p), key=lambda r: num(r, "pinball"))
    RANKS[p] = [r["candidate"] for r in rows].index(CHOSEN) + 1
N_FIRST = sum(1 for p in PCTS if RANKS[p] == 1)
SECOND_P = [p for p in PCTS if RANKS[p] != 1]
# הגרף של שקף 4: פולינום מדרגה 3, P10 לפי שבוע
fw = [(int(float(r["week"])), num(r, "cv_below_P10")) for r in first_week]
FW_MAX, FW_MIN = max(fw, key=lambda t: t[1]), min(fw, key=lambda t: t[1])
P10_POLY_ALL = num(first_look[10.0], "cv_all_pct")
P10_QR_ALL = below(QR, 10)
# Hadlock מול האחוזון 3 החדש
had_gap = {w: num(r, "hadlock_P3") - num(r, "P3") for w, r in pbw.items()}
HAD_GAP_W = max(had_gap, key=had_gap.get)
HAD_P3_W23 = cov_week(HAD, 3, 23)
# שבועות באמצע ההריון (חלון ההגדלה בגרף, 21-27) שבהם הפער מעל 1 מ"מ
HAD_BIG = sorted(w for w, g in had_gap.items() if g > 1 and 21 <= w <= 27)
assert HAD_BIG == list(range(HAD_BIG[0], HAD_BIG[-1] + 1))             # רצף אחד
# אסימטריה
asym_w = {int(float(r["week"])): r for r in asym}
MAX_RATIO_W = max(asym_w, key=lambda w: num(asym_w[w], "ratio"))
DIFF_P3 = {w: num(r, "diff_vs_week5_P3") for w, r in pbw.items()}
MIN_DIFF_W = min(DIFF_P3, key=DIFF_P3.get)
# בדיקות תקינות
GRID_POINTS = int(round((40 - 14) / 0.001)) + 1                      # הרשת של סעיף 5א בקוד
GAP_9597 = sanity["gap P97.5 minus P95"]
W5_GAP14 = num(gaps[14], "week5_P97.5_minus_P95")
DAY_MAX_QR = max(abs(num(day[(QR, p)], "first_minus_last_pp")) for p in PCTS)
DAY_MAX_QR_P = max(PCTS, key=lambda p: abs(num(day[(QR, p)], "first_minus_last_pp")))
W6_WEEKLY_BIAS = num(w6_day[("week_normal", "cv", 10.0)], "first_minus_last_pp")
E14 = edge_data["14.0-14.5"]
EDGE_P95 = edge[(QR, "14.5-15.0", 95.0)]
EDGE_P95_W5 = edge[(W5, "14.5-15.0", 95.0)]
ABOVE_P95_EDGE = 100 - num(EDGE_P95, "observed_pct")
assert abs(num(EDGE_P95, "observed_pct") - num(EDGE_P95_W5, "observed_pct")) < 1e-9   # "אותו מספר בדיוק"
EDGE_BAD_QR = sum(1 for k, r in edge.items() if k[0] == QR and r["nominal_in_ci"] == "FALSE")
EDGE_CELLS = sum(1 for k in edge if k[0] == QR)
MAX_DEV = max(num(r, "max_dev_5digits_mm") for r in formulas)
SECONDS = max(num(r, "seconds_br") for r in timing)
# ציר משותף ל-P3 בשקף הבעיה ובשקף הפתרון: כל הערכים ורווחי הסמך של שני המודלים, ומקום למקרא
_p3 = [v for r in cov if r["evaluation"] == "hidden" and r["model"] in (QR, W5) and r["week"] != "All"
       and float(r["percentile"]) == 3 for v in (num(r, "ci_low_pct"), num(r, "ci_high_pct"))]
P3_YLIM = (int(min(_p3)) - 1, int(max(_p3)) + 1)
_p5 = [v for r in cov if r["evaluation"] == "hidden" and r["model"] in (QR, W5) and r["week"] != "All"
       and float(r["percentile"]) == 5 for v in (num(r, "ci_low_pct"), num(r, "ci_high_pct"))]
P5_YLIM = (int(min(_p5)) - 1, int(max(_p5)) + 1)


# ======================== כלי עזר נוספים ========================
def picture(slide, name, x, y, w):
    """גרף מ-R. הקובץ נשמר בגודל שבו הוא נכנס לשקף, ולכן הרוחב כאן זהה לרוחב בקוד."""
    return slide.shapes.add_picture(os.path.join(OUTD, name), Inches(x), Inches(y), width=Inches(w))


def stat(slide, x, y, w, h, big, lab, color=NAVY, size=30, lab_size=14):
    return box(slide, x, y, w, h, "FFFFFF", BORDER,
               [{"runs": [T(big, size, True, color)], "align": "ctr", "after": 2},
                {"runs": [T(lab, lab_size, False, TEXT)], "align": "ctr", "after": 0}],
               anchor=MSO_ANCHOR.MIDDLE, inset=0.08, name="Stat")


def subtitle2(slide, text):
    """כותרת משנה בשתי שורות, כמו בעריכה הידנית של שבוע 6"""
    for sh in slide.shapes:
        if sh.name == "Conclusion":
            sh.height = Inches(0.66)


# ======================== כלי עזר לגרפים מקוריים ========================
# תוספות לגרפים של שבוע 6, לדברים שאין להם פקודה ב-python-pptx: ציר שבועות,
# רווחי סמך, עיצוב נפרד לכל נקודה, תווית טקסט על נקודה, ועמודות מקובצות.
WEEK_FMT = '[<13]"";[>39]"";0'          # ציר 12-40, אבל בלי התוויות 12 ו-40: רק שבועות עם נתונים


def week_axis(ch, title="שבוע הריון", size=13.5):
    """ציר שבועות: תווית כל שבועיים ושנתה קטנה בכל שבוע, עם מרווח בקצוות."""
    xa = ch.category_axis
    xa.minimum_scale, xa.maximum_scale = 12, 40
    xa.major_unit, xa.minor_unit = 2, 1
    xa.major_tick_mark, xa.minor_tick_mark = XL_TICK_MARK.OUTSIDE, XL_TICK_MARK.OUTSIDE
    xa.tick_labels.number_format = WEEK_FMT
    xa.tick_labels.number_format_is_linked = False
    font_cs(xa.tick_labels.font, size)
    xa.has_title = True
    rich_text(xa.axis_title.text_frame, title, size, TEXT)


def bottom_x_axis(ch):
    """הציר האופקי בתחתית, גם כשיש ערכים שליליים"""
    ch.value_axis.crosses = XL_AXIS_CROSSES.MINIMUM


def error_bars(ser, plus, minus, color, width=1.0, xy=True):
    """רווח סמך לכל נקודה: אורך הקו מעל ומתחת לנקודה (ערכים מוחלטים)."""
    eb = etree.Element(qn("c:errBars"))
    if xy:
        etree.SubElement(eb, qn("c:errDir")).set("val", "y")
    etree.SubElement(eb, qn("c:errBarType")).set("val", "both")
    etree.SubElement(eb, qn("c:errValType")).set("val", "cust")
    etree.SubElement(eb, qn("c:noEndCap")).set("val", "0")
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


def point_label(ser, i, text, position, color=NAVY, size=12, bold=True, values_fmt=None, values_size=11.5):
    """תווית טקסט על נקודה אחת.
    זהירות: תווית לנקודה יוצרת הגדרת תוויות לכל הסדרה, וזו מכבה את תוויות הערכים
    שהוגדרו לכל הגרף. בגרף עמודות עם ערכים (values_fmt) מדליקים אותן מחדש לסדרה."""
    dl = ser.points[i].data_label
    rich_text(dl.text_frame, text, size, color, bold)
    dl.position = position
    if values_fmt:
        sdl = ser.data_labels
        sdl.show_value = True
        sdl.number_format = values_fmt
        sdl.number_format_is_linked = False
        sdl.position = XL_LABEL_POSITION.OUTSIDE_END
        font_cs(sdl.font, values_size, NAVY)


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


def cov_rows(model, p, ev="hidden"):
    """אחוז מתחת לעקומה בכל שבוע, עם רווח סמך, מ-07_coverage.csv"""
    rows = sorted((r for r in cov if r["model"] == model and r["evaluation"] == ev and r["week"] != "All"
                   and float(r["percentile"]) == p), key=lambda r: int(r["week"]))
    return dict(week=[int(r["week"]) for r in rows], obs=[num(r, "observed_pct") for r in rows],
                lo=[num(r, "ci_low_pct") for r in rows], hi=[num(r, "ci_high_pct") for r in rows],
                inside=[r["nominal_in_ci"] == "TRUE" for r in rows])


def coverage_chart(slide, x, y, w, h, p, main, color, title, ylim, second=None, tick_size=13.5):
    """אחוז מתחת לעקומה לפי שבוע: המודל הראשי עם רווחי סמך, ונקודה מלאה בשבוע שבו
    היעד מחוץ לרווח הסמך. second: מודל להשוואה, קו מקווקו בלי רווחי סמך."""
    d = cov_rows(main, p)
    names = {QR: "רגרסיית קוונטילים", W5: "שבוע 5 נורמלי"}
    series = [dict(name=f"היעד {p:g}%", xs=[12, 40], ys=[p, p], color=TARGET, width=1.25, dash=True)]
    if second:
        z = cov_rows(second, p)
        series.append(dict(name=names[second], xs=z["week"], ys=z["obs"], color=ALT, width=1.5, dash=True,
                           marker=True, marker_size=4))
    series.append(dict(name=names[main], xs=d["week"], ys=d["obs"], color=color, width=2.25))
    ch = xy_chart(slide, x, y, w, h, series)
    ser = ch.plots[0].series[-1]
    for i, inside in enumerate(d["inside"]):
        point_marker(ser, i, color, filled=not inside)
    error_bars(ser, [b - a for a, b in zip(d["obs"], d["hi"])], [a - b for a, b in zip(d["obs"], d["lo"])],
               ORANGE_LT if color == ORANGE else ALT_LT)
    chart_title(ch, title)
    style_axes(ch, None, "אחוז מתחת לעקומה", ymin=ylim[0], ymax=ylim[1], yunit=1)
    week_axis(ch, size=tick_size)
    font_cs(ch.value_axis.tick_labels.font, tick_size)
    legend(ch)
    font_cs(ch.legend.font, 12.5)
    return ch, d


# ======================== בניית המצגת ========================
prs = Presentation(TEMPLATE)
# מוחקים את שקפי שבוע 6, וגם את רשימת המקטעים שמפנה אליהם
sld_ids = prs.slides._sldIdLst
for sld in list(sld_ids):
    prs.part.drop_rel(sld.rId)
    sld_ids.remove(sld)
for ext in prs.part._element.findall(".//" + qn("p:extLst") + "/" + qn("p:ext")):
    if ext.find("{http://schemas.microsoft.com/office/powerpoint/2010/main}sectionLst") is not None:
        ext.getparent().remove(ext)
prs.core_properties.title = "BPD week 7"

# ---------- 1. פתיחה ----------
s = prs.slides.add_slide(prs.slide_layouts[2])               # DARK
set_title(s, "עקומות אחוזונים ל-BPD ברגרסיית קוונטילים", size=44)
textbox(s, 0.6, 4.0, 12.13, 0.5,
        [[T("התאמה ישירה של כל אחוזון, בלי הנחת נורמליות: האם היא מתקנת את הזנב התחתון של שבוע 5?", 22, False, "C9DCE8")]])
textbox(s, 0.6, 6.3, 12.13, 0.3,
        [[T("קבוצת BPD5  |  מעבדה סטטיסטית  |  שבוע 7  |  דצמבר 2026", 14, False, "9FB6C6")]])

# ---------- 2. השאלה ----------
s = content_slide(prs, "השאלה: האם התאמה ישירה מתקנת את הזנב התחתון?",
                  f"בשבוע 5 כל אחוזון נבנה מתוחלת וסטיית תקן, בהנחה שההתפלגות נורמלית. מתחת ל-P3 נשארו {pct(P3_W5)} מהעוברים במקום 3%, "
                  f"וב-{outside(W5, 3)} מתוך 26 שבועות 3% מחוץ לרווח הסמך.", 2)
subtitle2(s, None)
steps = ["1. רגרסיית קוונטילים", "2. בחירת המודל", "3. העקומות", "4. הבדיקה"]
xs = [9.88, 6.79, 3.70, 0.61]
for i, (label, x) in enumerate(zip(steps, xs)):
    box(s, x, 1.95, 2.85, 0.55, CARD, None, [{"runs": [T(label, 16, True, NAVY)], "align": "ctr", "after": 0}],
        anchor=MSO_ANCHOR.MIDDLE, inset=0.05, name=f"Step {i + 1}")
    if i < 3:
        textbox(s, x - 0.24, 1.95, 0.24, 0.55, [{"runs": [T("←", 16, True, MUTED)], "align": "ctr", "after": 0}],
                anchor=MSO_ANCHOR.MIDDLE)
coverage_chart(s, 0.6, 2.68, 6.95, 3.9, 3, W5, ALT, "המודל של שבוע 5: אחוז העוברים מתחת ל-P3 בכל שבוע", P3_YLIM)
w5_out3 = outside(W5, 3)
stat(s, 11.08, 2.68, 1.65, 1.45, pct(P3_W5), "מתחת ל-P3\nהיעד 3%", ALT, size=26, lab_size=13)
stat(s, 9.42, 2.68, 1.55, 1.45, pct(P5_W5), "מתחת ל-P5\nהיעד 5%", ALT, size=26, lab_size=13)
stat(s, 7.75, 2.68, 1.55, 1.45, f"{w5_out3}", "שבועות חריגים\nב-P3, מתוך 26", ALT, size=26, lab_size=13)
card(s, 7.75, 4.28, 4.98, 1.4, "החשד: הזנב התחתון ארוך",
     "יש יותר ראשים קטנים מאוד ממה שהתפלגות נורמלית צופה. ההנחה מכריחה את המרחק למטה להיות שווה למרחק למעלה.")
card(s, 7.75, 5.83, 4.98, 1.07, "השבוע",
     "מתאימים עקומה נפרדת לכל אחוזון, ישירות מהנתונים, בלי הנחה על צורת ההתפלגות.")
caption(s, 0.6, 6.6, 6.95, "על הריונות מוסתרים: כל מדידה מול מודל שלא ראה את ההריון שלה. קווים אנכיים: רווח סמך 95%. "
        "נקודה מלאה: שבוע שבו 3% מחוץ לרווח הסמך.", h=0.45, size=11.5)

# ---------- 3. השיטה ----------
s = content_slide(prs, "רגרסיית קוונטילים: קנס לא סימטרי",
                  f"לכל אחוזון מתאימים עקומה משלו. ב-P3 מדידה מתחת לעקומה נקנסת פי {RATIO_LOSS:.0f} ממדידה מעליה, "
                  "ולכן העקומה יורדת עד שרק כ-3% מהמדידות מתחתיה.", 3, active=1)
subtitle2(s, None)
# ציור של הנוסחה, לא של נתונים: הקנס = המרחק כפול 0.97 מתחת לעקומה, וכפול 0.03 מעליה
xs = [-3, -1.5, 0, 1.5, 3]
loss = lambda u, q: u * (q - (u < 0))
ch = xy_chart(s, 0.6, 1.95, 6.2, 4.95, [
    dict(name="חציון, לייחוס: 0.5 לכל צד", xs=xs, ys=[loss(u, 0.5) for u in xs], color=TARGET, width=1.5, dash=True),
    dict(name="אחוזון 3", xs=xs, ys=[loss(u, 0.03) for u in xs], color=ORANGE, width=3)])
p3ser = ch.plots[0].series[1]
point_label(p3ser, 1, "מתחת לעקומה: 0.97 לכל מ\"מ", XL_LABEL_POSITION.RIGHT, ORANGE, 13)
point_label(p3ser, 3, "מעל העקומה: 0.03 לכל מ\"מ", XL_LABEL_POSITION.ABOVE, ORANGE, 13)
chart_title(ch, "הקנס של מדידה אחת ב-P3, לפי המרחק שלה מהעקומה")
style_axes(ch, "המדידה פחות העקומה, במ\"מ. שלילי = מתחת לעקומה", "הקנס של המדידה",
           -3, 3, 1, 0, 3, 1, xfmt="0;-0", yfmt="0.0")
ch.category_axis.crosses = XL_AXIS_CROSSES.MINIMUM          # הציר האנכי בצד, לא באמצע
legend(ch)
card(s, 7.05, 1.95, 5.68, 1.5, "שבוע 5: שתי נוסחאות לכל האחוזונים",
     "תוחלת וסטיית תקן. האחוזון הוא התוחלת ועוד z סטיות תקן, ולכן המרחק למטה שווה תמיד למרחק למעלה.")
card(s, 7.05, 3.6, 5.68, 1.5, "השבוע: נוסחה לכל אחוזון",
     "חמש עקומות נפרדות. כל אחת ממזערת את הקנס של האחוזון שלה, ואין הנחה על צורת ההתפלגות.")
decision(s, 7.05, 5.25, 5.68, 1.65, "באיזה כלי מחשבים?", [
    ("בחרנו", "החבילה quantreg, בפתרון המדויק"),
    ("למה", f"המטלה מציעה אותה. התאמה אחת: פחות מ-{max(1, round(SECONDS + 0.5))} שנייה"),
    ("המחיר", "חבילה אחת מחוץ ל-R בסיסי")])

# ---------- 4. איך בודקים ----------
# מיקומי הכרטיסים וכותרת "בדיקות נוספות": מהעריכה הידנית ב-PowerPoint
s = content_slide(prs, "בכלל הנתונים כל מודל נראה מושלם",
                  "ברגרסיית קוונטילים, אחוז המדידות מתחת לעקומה בכלל הנתונים יוצא כמעט בדיוק p בכל מודל, מעצם השיטה. "
                  "לכן בודקים לפי שבוע, על הריונות שהמודל לא ראה.", 4, active=1)
subtitle2(s, None)
qr10 = cov_rows(QR, 10)
ch = xy_chart(s, 0.6, 1.95, 7.4, 4.5, [
    dict(name="היעד 10%", xs=[12, 40], ys=[10, 10], color=TARGET, width=1.25, dash=True),
    dict(name="פולינום מדרגה 3", xs=[w for w, _ in fw], ys=[v for _, v in fw], color=ALT, width=2, marker=True, marker_size=5),
    dict(name=f"spline {CHOSEN_KNOTS}", xs=qr10["week"], ys=qr10["obs"], color=ORANGE, width=2.5, marker=True, marker_size=5)])
poly = ch.plots[0].series[1]
point_label(poly, fw.index(FW_MAX), f"{FW_MAX[1]:.2f}% בשבוע {FW_MAX[0]}", XL_LABEL_POSITION.ABOVE, ALT, 12.5)
point_label(poly, fw.index(FW_MIN), f"{FW_MIN[1]:.2f}% בשבוע {FW_MIN[0]}", XL_LABEL_POSITION.BELOW, ALT, 12.5)
chart_title(ch, "אחוז העוברים מתחת ל-P10 בכל שבוע, שני מודלים")
style_axes(ch, None, "אחוז מתחת ל-P10", ymin=4, ymax=20, yunit=2)
week_axis(ch)
legend(ch)
caption(s, 0.6, 6.55, 7.4, f"שתי העקומות הן רגרסיית קוונטילים ל-P10, על הריונות מוסתרים. בכלל הנתונים: spline {pct(P10_QR_ALL)}, "
        f"פולינום {pct(P10_POLY_ALL)}. היעד 10%.", h=0.45, size=11.5)
decision(s, 8.25, 1.95, 4.48, 2.18, "איך בודקים הצלחה בלי קובץ הבדיקה?", [
    ("בחרנו", "אחוז העוברים מתחת לכל עקומה בכל שבוע, על הריונות מוסתרים, עם רווח סמך"),
    ("למה", "בכלל הנתונים התשובה ידועה מראש"),
    ("המחיר", "130 בדיקות: 26 שבועות כפול 5 אחוזונים")])
card(s, 8.25, 4.35, 4.48, 1.25, "הריונות מוסתרים",
     "Cross-Validation לפי הריון: 5 קבוצות, אותן כמו בשבועות 4–6.")
card(s, 8.25, 5.75, 4.48, 0.8, "בדיקות נוספות", "קנס האחוזונים, היום בשבוע, חציות וקצוות (בהמשך).", size=15)

# ---------- 5. המועמדים ----------
# מיקומי הכרטיסים ומלבן ההחלטה: מהעריכה הידנית ב-PowerPoint
s = content_slide(prs, "אותו spline לכל חמשת האחוזונים",
                  f"הפולינומים טועים בשבועות 21–25, שבהם קצב הגדילה משתנה. ה-spline עם הקשרים של שבוע 5, {CHOSEN_KNOTS}, "
                  f"הטוב ביותר בקנס האחוזונים מכל {N_CAND} המועמדים, ואפילו מהמודל של שבוע 5.", 5, active=2)
subtitle2(s, None)
# קנס האחוזונים של כל מועמד = ממוצע חמשת האחוזונים. שבוע 5 נכנס כעמודה לייחוס.
# העמודה העליונה היא הטובה ביותר (בגרף עמודות אופקי הקטגוריה הראשונה למטה).
CAND_MAX = 0.12
cand_pen = {c: sum(num(r, "penalty") for r in cands if r["candidate"] == c) / 5
            for c in {r["candidate"] for r in cands if r["kind"] == "candidate"}}
cand_coef = {r["candidate"]: r["coefs"] for r in cands}
items = [(c, v) for c, v in cand_pen.items()] + [("__w5", PEN_W5)]
items.sort(key=lambda t: -t[1])
cats, vals, cols = [], [], []
for c, v in items:
    if c == "__w5":
        cats.append("שבוע 5 נורמלי, לייחוס"); cols.append(ALT)
    else:
        sp = spec_of[c]
        name = f"פולינום מדרגה {sp.split()[-1]}" if sp.startswith("poly") else f"spline {knots(sp)}"
        cats.append(f"{name} · {cand_coef[c]} מקדמים")
        cols.append(ORANGE if c == CHOSEN else ("D5DDE3" if sp.startswith("poly") else ALT_LT))
    vals.append(min(v, CAND_MAX))
ch = bar_chart(s, 0.6, 1.95, 7.5, 4.95, cats, vals, cols, horizontal=True, fmt="0.0000", gap=35, label_size=11.5)
ser = ch.plots[0].series[0]
for i, (c, v) in enumerate(items):
    if v > CAND_MAX:                                           # עמודה קטועה: הערך האמיתי בתוכה
        point_label(ser, i, f"{v:.4f}", XL_LABEL_POSITION.INSIDE_END, "FFFFFF", 11.5)
# מהעריכה הידנית: ערך רק בעמודה של המודל שנבחר, בלבן בתוך העמודה. בשאר העמודות
# אין תוויות (הציר מספיק), כדי שהמודל שנבחר יבלוט.
point_label(ser, [c for c, _ in items].index(CHOSEN), f4(cand_pen[CHOSEN]), XL_LABEL_POSITION.INSIDE_END, "FFFFFF", 11.5)
chart_title(ch, "קנס האחוזונים, ממוצע חמשת האחוזונים. נמוך יותר = טוב יותר")
style_axes(ch, None, None, ymin=0, ymax=CAND_MAX, yunit=0.02, xfmt=None, yfmt="0.00")
font_cs(ch.category_axis.tick_labels.font, 12)
card(s, 8.35, 1.82, 4.38, 1.45, "המועמדים",
     f"{N_POLY} פולינומים, מדרגה 1 עד 4, ו-{N_CAND - N_POLY} cubic splines, על הריונות מוסתרים. "
     f"הפולינום מדרגה 1 חורג מהציר, והערך שלו כתוב בעמודה.", size=15)
second = ", ".join(plab(p) for p in SECOND_P)
card(s, 8.35, 3.42, 4.38, 1.45, "כלל הבחירה",
     f"pinball על הריונות מוסתרים, והמודל הפשוט ביותר בטווח טעות תקן אחת מהטוב ביותר. "
     f"ה-spline הנבחר ראשון ב-{N_FIRST} אחוזונים, ושני ב-{second}.", size=15)
decision(s, 8.35, 5.03, 4.38, 1.88, "מודל שונה לכל אחוזון?", [
    ("בחרנו", "אותו מבנה, מקדמים שונים"),
    ("למה", "עומד בכלל בכל חמשת האחוזונים, ופשוט ליישום"),
    ("המחיר", f"{N_COEF} מקדמים לכל עקומה")])

# ---------- 6. תיקון הכלל ----------
s = content_slide(prs, "הכלל שקבענו מראש בחר מודל פחות טוב",
                  f"הכלל בחר spline {PRESET_KNOTS}, עם מקדם אחד פחות. לפי שבוע הוא מכויל הרבה פחות טוב, "
                  "ובחלוקות אחרות של ההריונות אותו כלל בחר פולינום מדרגה 3.", 6, active=2)
subtitle2(s, None)
ch = multi_bar_chart(s, 0.6, 1.95, 6.9, 3.3, [plab(p) for p in PCTS] + ["סך הכול"], [
    (f"הכלל המקורי: spline {PRESET_KNOTS}", [num(r, "penalty_preset") for r in choice] + [num(preview["pre-set rule"], "penalty_cv")], ALT_LT),
    (f"הכלל המתוקן: spline {CHOSEN_KNOTS}", [num(r, "penalty_final") for r in choice] + [num(preview["chosen (paired SE)"], "penalty_cv")], ORANGE)],
    fmt="0.0000", gap=70, label_size=10.5)
chart_title(ch, "קנס האחוזונים של שתי הבחירות, על הריונות מוסתרים")
style_axes(ch, None, None, ymin=0, ymax=0.06, yunit=0.01, xfmt=None, yfmt="0.00")
legend(ch)
textbox(s, 0.6, 5.35, 6.9, 0.33, [[T("מה כל כלל בוחר ב-6 חלוקות שונות של ההריונות ל-5 קבוצות", 16, True, NAVY)]])


def seed_choice(seed, col):
    if seed == 2026:
        picks = {r[col] for r in choice}
    else:
        picks = {r[col] for r in stability if r["seed"] == str(seed)}
    return short_name(picks.pop(), spec_of) if len(picks) == 1 else "מעורב"


seeds = [2026] + sorted({int(r["seed"]) for r in stability})
rows = [["הכלל"] + [("המקורית" if sd == 2026 else str(sd)) for sd in seeds]]
rows.append(["המקורי"] + [seed_choice(sd, "preset_final_choice") for sd in seeds])
rows.append(["המתוקן"] + [seed_choice(sd, "final_choice") for sd in seeds])
table(s, 0.6, 5.72, [1.0] + [0.98] * len(seeds), rows, row_h=0.36, size=12.5, highlight=(2,))
decision(s, 7.75, 1.95, 4.98, 3.35, "לתקן כלל שנקבע מראש?", [
    ("בחרנו", "אותו כלל, עם טעות תקן מזווגת"),
    ("למה", "כל המודלים נבדקים על אותן הריונות. טעות התקן הרגילה כוללת גם את ההבדלים בין קבוצות ההריונות, "
            "שמשפיעים על כל המודלים יחד, ולכן מנפחת את הסף"),
    ("המחיר", f"התיקון נעשה אחרי שראינו את התוצאות, ומוצג כאן בגלוי. {N_COEF} מקדמים במקום {N_COEF_PRESET}")])
card(s, 7.75, 5.45, 4.98, 1.45, "במספרים",
     f"ב-P3, P5 ו-P10 טעות התקן המזווגת קטנה פי {min(SE_RATIO):.0f} עד {max(SE_RATIO):.0f}. במונחיה ה-spline {PRESET_KNOTS} "
     f"גרוע ב-{min(EXCESS):.1f} עד {max(EXCESS):.1f} טעויות תקן: הבדל אמיתי.", size=15)

# ---------- 7. הגרף המרכזי ----------
r24 = pbw[24]
s = content_slide(prs, "העקומות עוברות דרך האחוזון של כל שבוע",
                  f"חמש העקומות על גבי {N_MEAS:,} המדידות. בזנב התחתון בשבועות {HAD_BIG[0]}–{HAD_BIG[-1]} P3 נמוך משל Hadlock ביותר ממילימטר, "
                  f"עד {had_gap[HAD_GAP_W]:.2f} מ\"מ ב-P3 בשבוע {HAD_GAP_W}.", 7, active=3)
subtitle2(s, None)
picture(s, "06_quantile_curves.png", 0.6, 1.95, 8.3)
caption(s, 0.6, 6.7, 8.3, "משמאל: כל ההריון. מימין: הגדלה של P3, P5 ו-P10 בשבועות 21 עד 27. "
        "נקודה לבנה: האחוזון של השבוע, בגיל הממוצע של השבוע.", h=0.3, size=11.5)
card(s, 9.1, 1.95, 3.63, 1.6, "איך לקרוא",
     "כתום: רגרסיית הקוונטילים. כחול מקווקו: Hadlock. אם העקומה טובה, היא עוברת דרך הנקודות הלבנות.", size=15)
card(s, 9.1, 3.7, 3.63, 1.75, "מול Hadlock",
     f"בשבוע 23 נמצאים מתחת ל-P3 של Hadlock {pct(HAD_P3_W23, 1)} מהעוברים. Hadlock מסמן שם כקטנים פי {HAD_P3_W23 / 3:.1f} עוברים מהצפוי.", size=15)
box(s, 9.1, 5.6, 3.63, 1.3, CARD, None,
    [[T("שבוע 24, במ\"מ", 18, True, NAVY)],
     {"runs": [T(f"P3 {num(r24, 'P3'):.1f}   P10 {num(r24, 'P10'):.1f}   P97.5 {num(r24, 'P97.5'):.1f}", 16, False, TEXT)],
      "align": "r", "rtl": False}],
    name="Card")

# ---------- 8. אסימטריה ----------
s = content_slide(prs, "הזנב התחתון ארוך מהעליון",
                  f"המרחק מהחציון למטה עד P5 גדול מהמרחק למעלה עד P95 ב-{int(asym_all['weeks with ratio > 1'])} מתוך "
                  f"{int(asym_all['weeks'])} שבועות. השיטה הנורמלית שיקפה את הזנב העליון הקצר גם למטה, ולכן P3 שלה גבוה מדי. השיטה החדשה מורידה אותו.",
                  8, active=3)
subtitle2(s, None)
wk = sorted(asym_w)
w5_half = [(num(pbw[w], "week5_P95") - num(pbw[w], "week5_P5")) / 2 for w in wk]   # בשבוע 5 שני הצדדים שווים
ch = xy_chart(s, 0.6, 1.95, 3.95, 4.4, [
    dict(name="שבוע 5: שווה לשני הצדדים", xs=wk, ys=w5_half, color=ALT, width=1.75, dash=True),
    dict(name="למעלה: מהחציון עד P95", xs=wk, ys=[num(asym_w[w], "upper_mm") for w in wk], color=ORANGE_LT, width=2),
    dict(name="למטה: מהחציון עד P5", xs=wk, ys=[num(asym_w[w], "lower_mm") for w in wk], color=ORANGE, width=3)])
chart_title(ch, "המרחק מהחציון, במ\"מ")
style_axes(ch, "שבוע הריון", None, 14, 40, 4, 2, 8, 1)
font_cs(ch.category_axis.tick_labels.font, 12); font_cs(ch.value_axis.tick_labels.font, 12)
legend(ch); font_cs(ch.legend.font, 12)
d3 = [DIFF_P3[w] for w in wk]
d5 = [num(pbw[w], "diff_vs_week5_P5") for w in wk]
ch = xy_chart(s, 4.65, 1.95, 3.95, 4.4, [
    dict(name="שבוע 5", xs=[14, 40], ys=[0, 0], color=ALT, width=1.75, dash=True),
    dict(name="P5", xs=wk, ys=d5, color=ORANGE_LT, width=2, marker=True, marker_size=4),
    dict(name="P3", xs=wk, ys=d3, color=ORANGE, width=3, marker=True, marker_size=5)])
point_label(ch.plots[0].series[2], wk.index(MIN_DIFF_W), f"נמוך ב-{abs(DIFF_P3[MIN_DIFF_W]):.2f}",
            XL_LABEL_POSITION.BELOW, ORANGE, 12)
chart_title(ch, "כמה נמוכה העקומה החדשה משל שבוע 5, במ\"מ")
style_axes(ch, "שבוע הריון", None, 14, 40, 4, -1.2, 0.6, 0.2, yfmt="0.0")
bottom_x_axis(ch)
font_cs(ch.category_axis.tick_labels.font, 12); font_cs(ch.value_axis.tick_labels.font, 12)
legend(ch); font_cs(ch.legend.font, 12)
caption(s, 0.6, 6.38, 8.0, f"החציון הותאם ברגרסיית קוונטילים עם אותו spline, לבדיקה הזו בלבד. {int(asym_all['weeks'])} שבועות: 14 עד 40, "
        "כל שבועות העקומה. היוצא דופן היחיד הוא שבוע 14, שבו יש מעט נתונים. בגרף הימני: ערך מתחת לאפס אומר שהעקומה החדשה נמוכה משל שבוע 5.", h=0.65, size=11.5)
decision(s, 8.85, 1.95, 3.88, 2.55, "איך מודדים אסימטריה?", [
    ("בחרנו", "P5 ו-P95 מול החציון"),
    ("למה", "זה הזוג הסימטרי היחיד. P3 ו-P97.5 הם 3% מול 2.5%"),
    ("המחיר", "P3 ו-P97.5 לא במדד")])
ra = asym_w[MAX_RATIO_W]
card(s, 8.85, 4.65, 3.88, 2.25, "מה רואים",
     [f"בשבוע {MAX_RATIO_W} הזנב התחתון ארוך פי {num(ra, 'ratio'):.2f}: {num(ra, 'lower_mm'):.2f} מול {num(ra, 'upper_mm'):.2f} מ\"מ.",
      f"P3 החדש נמוך עד {abs(DIFF_P3[MIN_DIFF_W]):.2f} מ\"מ, בעיקר בשבועות 16–18 ו-23–25, שבהם הזנב התחתון הכי ארוך."], size=15)

# ---------- 9. הזנב התחתון תוקן ----------
s = content_slide(prs, "הזנב התחתון תוקן",
                  f"מתחת ל-P3 נמצאים {pct(P3_QR)} מהעוברים, לעומת {pct(P3_W5)} בשבוע 5. "
                  f"3% מחוץ לרווח הסמך רק ב-{outside(QR, 3)} שבועות, לעומת {outside(W5, 3)} בשבוע 5.", 9, active=4)
coverage_chart(s, 0.6, 1.95, 4.05, 4.6, 3, QR, ORANGE, "אחוזון 3", P3_YLIM, second=W5, tick_size=12)
coverage_chart(s, 4.75, 1.95, 4.05, 4.6, 5, QR, ORANGE, "אחוזון 5", P5_YLIM, second=W5, tick_size=12)
caption(s, 0.6, 6.58, 8.2, "על הריונות מוסתרים. קווים אנכיים: רווח סמך 95% ב-bootstrap לפי הריון. "
        "נקודה מלאה: שבוע שבו היעד מחוץ לרווח הסמך. ציר P3 זהה לשקף 2.", h=0.4, size=11.5)
stat(s, 10.98, 1.95, 1.75, 1.5, pct(P3_QR), f"מתחת ל-P3\nבשבוע 5 היו {pct(P3_W5)}", ORANGE, size=26, lab_size=13)
stat(s, 9.08, 1.95, 1.75, 1.5, pct(P5_QR), f"מתחת ל-P5\nבשבוע 5 היו {pct(P5_W5)}", ORANGE, size=26, lab_size=13)
stat(s, 10.98, 3.6, 1.75, 1.5, f"{outside(QR, 3)}", f"שבועות חריגים ב-P3\nבשבוע 5 היו {outside(W5, 3)}", ORANGE, size=26, lab_size=13)
stat(s, 9.08, 3.6, 1.75, 1.5, f"{outside(QR, 5)}", f"שבועות חריגים ב-P5\nבשבוע 5 היו {outside(W5, 5)}", ORANGE, size=26, lab_size=13)
card(s, 9.08, 5.25, 3.65, 1.65, "בלי לקלקל את השאר",
     f"ב-P10, P95 ו-P97.5: {outside(QR, 10)}, {outside(QR, 95)} ו-{outside(QR, 97.5)} שבועות חריגים, "
     f"מול {outside(W5, 10)}, {outside(W5, 95)} ו-{outside(W5, 97.5)} בשבוע 5.", size=15)

# ---------- 10. כל האחוזונים והקנס ----------
s = content_slide(prs, "מכויל בכל האחוזונים, הקנס הנמוך בקורס",
                  f"היעד מחוץ לרווח הסמך ב-{OUT_QR} מתוך 130 צירופים של שבוע ואחוזון, לעומת {OUT_W5} בשבוע 5 ו-{OUT_HAD} ב-Hadlock. "
                  f"אין התאמת יתר: הקנס על הריונות מוסתרים {f4(overfit[QR]['penalty_hidden'])}, ועל הנתונים שעליהם הותאם "
                  f"{f4(overfit[QR]['penalty_fitted'])}.", 10, active=4)
subtitle2(s, None)
ch = multi_bar_chart(s, 0.6, 1.95, 6.0, 4.25, [plab(p) for p in PCTS], [
    (f"רגרסיית קוונטילים: {OUT_QR} מתוך 130", [outside(QR, p) for p in PCTS], ORANGE),
    (f"שבוע 5 נורמלי: {OUT_W5}", [outside(W5, p) for p in PCTS], ALT),
    (f"Hadlock: {OUT_HAD}", [outside(HAD, p) for p in PCTS], BLUE)], fmt="0", gap=60, label_size=11.5)
chart_title(ch, "בכמה מתוך 26 השבועות היעד מחוץ לרווח הסמך")
style_axes(ch, None, None, ymin=0, ymax=24, yunit=4, xfmt=None)
legend(ch); font_cs(ch.legend.font, 12)
# הקנס: הטוב ביותר למעלה. Hadlock קטוע (הערך בתוך העמודה), Kurmanavicius בכיתוב בלבד.
PEN_MAX = 0.07
pen_names = {QR: "רגרסיית קוונטילים", W5: "spline נורמלי, שבוע 5", HAD: "Hadlock",
             "week 6: day_normal": "חלון יומי נורמלי, שבוע 6", "week 6: week_normal": "שבועי נורמלי, שבוע 6",
             "week 6: day_empirical": "חלון יומי אמפירי, שבוע 6", "week 6: week_empirical": "שבועי אמפירי, שבוע 6"}
pm = sorted(pen_names, key=lambda m: -penalty(m))
pcol = {QR: ORANGE, W5: ALT, HAD: BLUE}
ch = bar_chart(s, 6.73, 1.95, 6.0, 4.25, [pen_names[m] for m in pm], [min(penalty(m), PEN_MAX) for m in pm],
               [pcol.get(m, ALT_LT) for m in pm], horizontal=True, fmt="0.0000", gap=45, label_size=11.5)
ser = ch.plots[0].series[0]
se = [0 if penalty(m) > PEN_MAX else num(pen[(m, "hidden")], "penalty_se") for m in pm]
error_bars(ser, se, se, NAVY, width=1.0, xy=False)
for i, m in enumerate(pm):
    if penalty(m) > PEN_MAX:
        point_label(ser, i, f4(penalty(m)), XL_LABEL_POSITION.INSIDE_END, "FFFFFF", 11.5, values_fmt="0.0000")
chart_title(ch, "קנס האחוזונים של כל השיטות בקורס. נמוך יותר = טוב יותר")
style_axes(ch, None, None, ymin=0, ymax=PEN_MAX, yunit=0.01, xfmt=None, yfmt="0.00")
font_cs(ch.category_axis.tick_labels.font, 12)
caption(s, 0.6, 6.25, 6.0, f"מתוך 26 שבועות לכל אחוזון, על הריונות מוסתרים. Kurmanavicius: {OUT_KUR} מתוך 130. "
        f"במודל מושלם צפויים במקרה כ-5% מהשבועות, כלומר כ-{EXPECTED_OUT:.1f} לכל אחוזון.", h=0.6, size=11.5)
SE_W6D = num(pen[("week 6: day_normal", "hidden")], "penalty_se")
caption(s, 6.73, 6.25, 6.0, f"על הריונות מוסתרים. קו כהה: טעות תקן אחת לכל צד. Hadlock חורג מהציר. הפער מהשיטה השנייה "
        f"{penalty('week 6: day_normal') - PEN_QR:.4f}, וטעויות התקן שלהן {SE_QR:.4f} ו-{SE_W6D:.4f}. "
        f"Kurmanavicius: {f4(penalty(KUR))}, מחוץ לציר.",
        h=0.6, size=11.5)

# ---------- 11. בדיקות תקינות ----------
s = content_slide(prs, "העקומות תקינות, שבוע 14 נקודת התורפה",
                  f"אף עקומה לא חוצה את שכנתה ואף עקומה לא יורדת, ב-{GRID_POINTS:,} נקודות בין שבוע 14 ל-40. "
                  f"בשבוע 14 העקומות הקיצוניות נשענות על קומץ מדידות בזנב.", 11, active=4)
subtitle2(s, None)
textbox(s, 0.6, 1.95, 6.9, 0.33, [[T("תחילת הטווח: שבועות 14 עד 17", 16, True, NAVY)]])
picture(s, "06_edges_zoom.png", 0.6, 2.3, 6.9)
caption(s, 0.6, 6.62, 6.9, "כל העקומות החדשות מול שבוע 5. בשבוע 5 המרחקים בין העקומות נקבעים מאותה סטיית תקן, ולכן משתנים יחד.",
        h=0.3, size=11.5)
textbox(s, 7.75, 1.95, 4.98, 0.33, [[T("המרחק הקטן ביותר בין עקומות שכנות", 16, True, NAVY)]])
rows = [["זוג", "מ\"מ", "שבוע"]]
for lo, hi in zip(PCTS[:-1], PCTS[1:]):
    r = sanity[f"gap {plab(hi)} minus {plab(lo)}"]
    rows.append([f"{plab(lo)}, {plab(hi)}", f"{num(r, 'min_value_mm'):.2f}", f"{num(r, 'at_week'):g}"])
table(s, 7.75, 2.32, [2.0, 1.49, 1.49], rows, row_h=0.33, size=13, highlight=(4,))
card(s, 7.75, 4.15, 4.98, 1.25, "היום בתוך השבוע",
     f"ההפרש בין היום הראשון לאחרון: עד {DAY_MAX_QR:.2f} נקודות אחוז, לעומת {W6_WEEKLY_BIAS:.1f} בטבלה השבועית של שבוע 6.", size=15)
card(s, 7.75, 5.55, 4.98, 1.35, "שבוע 14",
     f"בין 14 ל-14.5 יש {int(E14['n'])} מדידות, ורק {int(E14['tail_n_P97.5'])} מעל P97.5. בחצי השני של השבוע "
     f"{pct(ABOVE_P95_EDGE, 1)} מעל P95, וזה אותו מספר בדיוק גם בשבוע 5.", size=15)

# ---------- 12. המודל הסופי ומסקנות ----------
s = content_slide(prs, "המודל הסופי ומסקנות",
                  "חמש עקומות באותו מבנה, במקדמים שונים. הן מתקנות את הזנב התחתון, ומכוילות טוב יותר משבוע 5 ומ-Hadlock.", 12)
kn = [int(k) for k in CHOSEN_KNOTS.split(", ")]
formula = "P(w) = b0 + b1·w + b2·w² + b3·w³ + " + " + ".join(f"b{4 + i}·(w−{k})³₊" for i, k in enumerate(kn))
textbox(s, 0.6, 1.62, 12.13, 0.4, [{"runs": [T(formula, 18, True, NAVY)], "align": "ctr", "rtl": False}])
textbox(s, 0.6, 2.0, 12.13, 0.3, [{"runs": [T(f"w הוא שבוע ההריון עם שברים. כל איבר עם קשר שווה 0 לפני הקשר, ואחריו המרחק מהקשר בחזקה שלישית. "
                                              f"5 ספרות משמעותיות: סטייה של עד {MAX_DEV:.3f} מ\"מ מהעקומה.", 13, False, MUTED)],
                                   "align": "ctr"}])
terms = [r["term"] for r in final_models if float(r["percentile"]) == 3]
head_map = {"1": "b0: 1", "w": "b1: w", "w^2": "b2: w²", "w^3": "b3: w³"}
heads = [head_map[t] if t in head_map else f"b{4 + kn.index(int(t[3:5]))}: (w−{t[3:5]})³₊" for t in terms]


def coef(v):
    v = float(v)
    txt = f"{abs(v):.5g}"
    return ("−" if v < 0 else "") + txt


rows = [["אחוזון"] + heads]
for p in PCTS:
    rows.append([plab(p)] + [coef(r["coef"]) for r in final_models if float(r["percentile"]) == p])
table(s, 0.6, 2.42, [1.25] + [1.55] * len(heads), rows, row_h=0.34, size=13)
cards = [
    ("הזנב התחתון תוקן", f"{pct(P3_QR)} מתחת ל-P3, לעומת {pct(P3_W5)} בשבוע 5. רק {outside(QR, 3)} שבועות חריגים, לעומת {outside(W5, 3)}."),
    ("מכויל לאורך כל ההריון", f"{OUT_QR} מתוך 130 מחוץ לרווח הסמך, לעומת {OUT_W5} בשבוע 5 ו-{OUT_HAD} ב-Hadlock. "
                               f"קנס {f4(PEN_QR)}, הנמוך מכל השיטות בקורס."),
    ("המחיר", f"5 נוסחאות של {N_COEF} מקדמים במקום 2. בשבוע 14 העקומות נשענות על מעט נתונים. "
              "כלל הבחירה תוקן אחרי שראינו את התוצאות."),
]
for i, (head, body) in enumerate(cards):
    card(s, 8.77 - i * 4.085, 4.7, 3.96, 2.0, head, body, size=15)

# ======================== נספח מוסתר ========================
s = content_slide(prs, "נספח: כל ההחלטות", "כל החלטה מתועדת במלואה ב-README של שבוע 7, סעיף 7.", 13, hidden=True)
rows = [["ההחלטה", "בחרנו", "למה"],
        ["1. כלי החישוב", "quantreg, הפתרון המדויק", "המטלה מציעה אותה. מימוש עצמי מוסיף סיכון לטעות"],
        ["2. פולינום או spline", f"spline {CHOSEN_KNOTS}, אותו מבנה לכולם", "פשוט ליישום, ועומד בכלל בכל האחוזונים"],
        ["3. המועמדים", f"{N_POLY} פולינומים ו-{N_CAND - N_POLY} splines", "חיפוש גדול בזנב דליל בוחר מודל שניצח במקרה"],
        ["4. אמת המידה", "pinball על הריונות מוסתרים, טעות תקן אחת", "הקנס של השיטה עצמה, ופחות רועש"],
        ["4א. טעות התקן", "מזווגת, אחרי שראינו את התוצאות", "כל המודלים נבדקים על אותן הריונות"],
        ["5. בדיקת ההצלחה", "לפי שבוע, על הריונות מוסתרים", "בכלל הנתונים התשובה ידועה מראש"],
        ["6. מול מה משווים", "שבוע 5, Hadlock, Kurmanavicius ושבוע 6", "שבוע 6 בקנס בלבד, כי הוא טבלה"],
        ["7. חציות", "לא נדרש: אין חציות", "אילו היו, מפשטים את המודל"],
        ["8. רווחי סמך", "bootstrap לפי הריון", "טעויות התקן של quantreg מניחות אי-תלות"],
        ["9. \"מתחת לעקומה\"", "קטן ממש. שווה לא נספר", "כמו בשבוע 6"],
        ["10. המצגת", "נבנית מקוד, מהפלטים", "כל מספר תואם לפלטים"],
        ["11. אסימטריה", "P5 ו-P95 מול החציון", "הזוג הסימטרי היחיד"]]
table(s, 0.6, 1.62, [2.6, 4.4, 5.13], rows, row_h=0.405, size=13)

s = content_slide(prs, "נספח: האחוזונים לכל שבוע", "חמשת האחוזונים של רגרסיית הקוונטילים, במ\"מ, לכל שבוע שלם מ-14 עד 40.", 14, hidden=True)
weeks = sorted(pbw)
half = (len(weeks) + 1) // 2
for k, ws in enumerate([weeks[:half], weeks[half:]]):
    rows = [["שבוע"] + [plab(p) for p in PCTS]]
    for w in ws:
        rows.append([str(w)] + [f"{num(pbw[w], plab(p)):.1f}" for p in PCTS])
    table(s, 6.73 - k * 6.13, 1.62, [0.9] + [1.0] * 5, rows, row_h=0.355, size=12.5)

s = content_slide(prs, "נספח: אחוז העוברים מתחת לעקומה בכל שבוע, כל האחוזונים",
                  "על הריונות מוסתרים. קווים אנכיים: רווח סמך 95% לרגרסיית הקוונטילים.", 15, hidden=True)
s.shapes.add_picture(os.path.join(OUTD, "07_percentile_coverage.png"), Inches((13.333 - 5.3 * 13 / 8) / 2), Inches(1.6),
                     height=Inches(5.3))                                 # 13x8 אינץ' בקוד, ממורכז

s = content_slide(prs, "נספח: כל המועמדים", "קנס האחוזונים על הריונות מוסתרים לכל אחוזון, והטעות הגדולה ביותר בשבוע אחד. נמוך יותר = טוב יותר.",
                  16, hidden=True)
names = sorted({r["candidate"] for r in cands if r["kind"] == "candidate"},
               key=lambda c: sum(num(r, "penalty") for r in cands if r["candidate"] == c))
rows = [["מועמד", "מקדמים"] + [plab(p) for p in PCTS] + ["ממוצע", "הטעות הגדולה"]]
hi_row = ()
for i, c in enumerate(names):
    rs = {float(r["percentile"]): r for r in cands if r["candidate"] == c}
    sp = spec_of[c]
    label = f"פולינום מדרגה {sp.split()[-1]}" if sp.startswith("poly") else f"spline {knots(sp)}"
    rows.append([label, rs[3.0]["coefs"]] + [f4(rs[p]["penalty"]) for p in PCTS] +
                [f4(sum(num(rs[p], "penalty") for p in PCTS) / 5), f"{max(num(rs[p], 'max_weekly_gap_pp') for p in PCTS):.2f}"])
    if c == CHOSEN:
        hi_row = (i + 1,)
table(s, 0.6, 1.62, [2.6, 1.0] + [1.04] * 5 + [1.1, 1.23], rows, row_h=0.35, size=12, highlight=hi_row)
caption(s, 0.6, 6.6, 12.13, "הטעות הגדולה: השבוע והאחוזון שבהם אחוז העוברים מתחת לעקומה הכי רחוק מהיעד, בנקודות אחוז.", size=12)

s = content_slide(prs, "נספח: היום בתוך השבוע והקצוות", "על הריונות מוסתרים, עם רווח סמך 95% ב-bootstrap לפי הריון.", 17, hidden=True)
textbox(s, 0.6, 1.62, 12.13, 0.33, [[T("אחוז העוברים מתחת לעקומה ביום הראשון וביום האחרון של השבוע", 16, True, NAVY)]])
rows = [["אחוזון", "קוונטילים: ראשון", "קוונטילים: אחרון", "שבוע 5: ראשון", "שבוע 5: אחרון", "Hadlock: ראשון", "Hadlock: אחרון"]]
for p in PCTS:
    rows.append([plab(p)] + [pct(day[(m, float(p))][k]) for m in (QR, W5, HAD) for k in ("first_day_pct", "last_day_pct")])
table(s, 0.6, 1.98, [1.15] + [1.83] * 6, rows, row_h=0.34, size=12.5)
textbox(s, 0.6, 4.2, 12.13, 0.33, [[T("רגרסיית הקוונטילים בחצאי השבועות שבקצוות: אחוז העוברים מתחת לעקומה", 16, True, NAVY)]])
ranges = ["14.0-14.5", "14.5-15.0", "39.0-39.5", "39.5-40.0"]
rows = [["אחוזון"] + [f"{a.split('-')[0]} עד {a.split('-')[1]}" for a in ranges]]
for p in PCTS:
    rows.append([plab(p)] + [pct(edge[(QR, a, float(p))]["observed_pct"]) +
                             ("" if edge[(QR, a, float(p))]["nominal_in_ci"] == "TRUE" else " *") for a in ranges])
table(s, 0.6, 4.56, [1.15] + [2.745] * 4, rows, row_h=0.32, size=12.5)
caption(s, 0.6, 6.55, 12.13, f"כוכבית: היעד מחוץ לרווח הסמך. {EDGE_BAD_QR} מתוך {EDGE_CELLS} תאים. אותו תא חורג גם בשבוע 5, עם אותו אחוז.", size=12)

prs.save(OUT)
print("Saved", OUT, "|", len(prs.slides), "slides")
