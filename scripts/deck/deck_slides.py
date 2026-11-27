"""Google Slides batchUpdate helpers for the framing deck (Rice deck format: Arial, blue takeaway
titles, blue topical boxes, gray callouts, 8pt source lines). Sizes in inches on a 10 x 5.625 in page."""
import json
import sys
from pathlib import Path

EMU = 914400
BLUE, GRAY, LGRAY, RED = "#0B5394", "#595959", "#999999", "#F44A53"


def rgb(h):
    h = h.lstrip("#")
    return {"red": round(int(h[0:2], 16) / 255, 3), "green": round(int(h[2:4], 16) / 255, 3), "blue": round(int(h[4:6], 16) / 255, 3)}


def emu(v):
    return int(round(v * EMU))


def props(page, x, y, w, h):
    return {"pageObjectId": page, "size": {"width": {"magnitude": emu(w), "unit": "EMU"},
                                           "height": {"magnitude": emu(h), "unit": "EMU"}},
            "transform": {"scaleX": 1, "scaleY": 1, "translateX": emu(x), "translateY": emu(y), "unit": "EMU"}}


def style(oid, size, color="#000000", bold=False, rng=None):
    r = {"updateTextStyle": {"objectId": oid, "style": {
        "fontFamily": "Arial", "fontSize": {"magnitude": size, "unit": "PT"}, "bold": bold,
        "foregroundColor": {"opaqueColor": {"rgbColor": rgb(color)}}},
        "fields": "fontFamily,fontSize,bold,foregroundColor"}}
    r["updateTextStyle"]["textRange"] = rng or {"type": "ALL"}
    return r


def para(oid, align="START", spacing=100):
    return {"updateParagraphStyle": {"objectId": oid, "style": {"alignment": align, "lineSpacing": spacing},
                                     "textRange": {"type": "ALL"}, "fields": "alignment,lineSpacing"}}


def textbox(page, oid, x, y, w, h, text, size, color="#000000", bold=False, fill=None, align="START",
            spacing=100, valign="TOP"):
    reqs = [{"createShape": {"objectId": oid, "shapeType": "TEXT_BOX" if not fill else "RECTANGLE",
                             "elementProperties": props(page, x, y, w, h)}},
            {"insertText": {"objectId": oid, "text": text}},
            style(oid, size, color, bold)] + ([para(oid, align, spacing)] if spacing != 100 or align != "START" else [])
    sp = {"contentAlignment": valign}
    fields = "contentAlignment"
    if fill:
        sp["shapeBackgroundFill"] = {"solidFill": {"color": {"rgbColor": rgb(fill)}}}
        sp["outline"] = {"propertyState": "NOT_RENDERED"}
        fields += ",shapeBackgroundFill.solidFill.color,outline.propertyState"
    if fill or valign != "TOP":
        reqs.append({"updateShapeProperties": {"objectId": oid, "shapeProperties": sp, "fields": fields}})
    return reqs


def title(page, text):
    return textbox(page, f"{page}_t", 0.34, 0.14, 9.32, 0.85, text, 24, BLUE, valign="TOP")


def topic(page, oid, x, y, w, text, h=0.42):
    return textbox(page, oid, x, y, w, h, text, 18, "#FFFFFF", True, fill=BLUE, valign="MIDDLE")


def bullets(page, oid, x, y, w, h, items, size=14, spacing=120):
    reqs = textbox(page, oid, x, y, w, h, "\n".join(items), size, GRAY, spacing=spacing)
    reqs.append({"createParagraphBullets": {"objectId": oid, "textRange": {"type": "ALL"},
                                            "bulletPreset": "BULLET_DISC_CIRCLE_SQUARE"}})
    return reqs


def callout(page, oid, x, y, w, h, text, size=14):
    return textbox(page, oid, x, y, w, h, text, size, "#000000", True, fill=LGRAY, valign="MIDDLE")


def source(page, text):
    return textbox(page, f"{page}_src", 0.07, 5.22, 9.0, 0.3, text, 8)


