"""Google Slides batchUpdate requests for results slides 6-12 (two sources of pitcher framing:
stuff + latent talent, with Valdez 2026 as the case study). Prints the JSON request list, sent to
the Slides API presentations.batchUpdate for the deck.

Image IDs were temporary Drive uploads (since trashed) of output/deck/figures/*.png (shared by link only long
enough for Slides to copy them, then trashed); replace them to rebuild.
Run from the project root: python3 scripts/deck/deck_08_slides_results.py > requests.json"""
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from deck_slides import BLUE, GRAY, bullets, callout, props, style, topic  # noqa: E402

IMG = {  # name: (Drive file id, pixel width, pixel height)
    "eq": ("1acYGP-pLo0OoXtVARNKKfCtdrULIjoge", 1329, 379),
    "lb": ("115EXRZ7rEN60N15pGyXgn6SFUUjuu5eN", 1325, 957),
    "waterfall": ("1-nSh1mGHYcWwZdjdEXWOVBw9mG2C6hIL", 1491, 778),
    "edges": ("19S3vo5498ra2jen6F5Pqotog9Y8gFLU7", 1627, 750),
    "scatter": ("1pxi7C5aUuJ-SfxW87OuDcdXuzAF-fT2O", 1094, 788),
}


def img(page, oid, key, x, y, w=None, h=None):
    fid, pw, ph = IMG[key]
    if w is None:
        w = h * pw / ph
    else:
        h = w * ph / pw
    return [{"createImage": {"objectId": oid, "url": f"https://drive.google.com/uc?export=download&id={fid}",
                             "elementProperties": props(page, x, y, w, h)}}]


def retext(oid, text, size, color="#000000", bold=False):
    return [{"deleteText": {"objectId": oid, "textRange": {"type": "ALL"}}},
            {"insertText": {"objectId": oid, "text": text}}, style(oid, size, color, bold)]


def relist(oid, items, size=12):
    return retext(oid, "\n".join(items), size, GRAY)


def retitle(oid, text):
    return retext(oid, text, 24, BLUE)


def delete(*oids):
    return [{"deleteObject": {"objectId": o}} for o in oids]


R = []
# 6. Two sources of pitcher framing.
R += retitle("sl_m5_t", "Pitcher framing comes from two sources: his stuff and his latent talent, each valued at the count")
R += delete("sl_m5_eq") + img("sl_m5", "sl_m5_eq2", "eq", 0.35, 1.1, w=5.9)
R += retext("sl_m5_b", "How Each Is Computed", 15, "#FFFFFF", True)
R += relist("sl_m5_l", [
    "Stuff: re-predict each pitch with its 7 traits set to its pitch type's average, centered on the 2026 average pitch",
    "Talent: remove a_P + b_P,t from the full prediction",
    "Both: change in strike prob. x strike-vs-ball run value (2026 counts)",
    "Sum over a pitcher's border pitches in a season",
], 12)
R += retext("sl_m5_c", "Stuff asks: does his pitch look like a strike? Talent asks: does he get more strikes than "
            "that pitch deserves? Together they are the pitcher's framing.", 13, "#000000", True)
R += [{"updatePageElementTransform": {"objectId": "sl_m5_c", "applyMode": "ABSOLUTE", "transform": {
    "scaleX": 1.8288, "scaleY": 0.3, "translateX": 365760, "translateY": 3017520, "unit": "EMU"}}}]

# 7. 2026 leaderboard, both sources.
R += retitle("res02_t", "In 2026, Valdez ranked last of 305 pitchers in latent talent but 2nd in stuff, netting about average")
R += delete("res02_lb") + img("res02", "res02_lb2", "lb", 0.35, 1.05, h=3.95)
R += retext("res02_b", "Two Sources, 2026", 16, "#FFFFFF", True)
R += relist("res02_l", [
    "Valdez: talent -2.0, stuff +2.0, total 0.0",
    "Similar spread: talent SD 0.7 runs, stuff SD 0.6",
    "They rarely stack: deGrom and Cease pair top talent with below-average stuff",
], 12)
R += retext("res02_c", "Ranking on either source alone misreads Valdez", 12, "#000000", True)
R += retext("res02_src", "Source: 2026 season fit (talent) and stage-1 GAM counterfactual (stuff); 305 pitchers with "
            "150+ border pitches; top and bottom 8 by talent shown.", 8)

# 8. Validation.
R += retitle("res07_t", "The model holds up, and Savant, which blends both sources, tracks our stuff + talent best")
R += relist("res07_l", [
    "2026 holdout AUC: about 0.90",
    "Catchers vs Savant: r = 0.95",
    "2026 pitchers vs Savant: talent alone r = 0.74, stuff + talent r = 0.78",
    "Valdez: Savant -0.4; our total 0.0",
], 13)

# 9. Valdez: stuff decomposed by trait.
R += retitle("sl_cs_t", "Valdez 2026: his stuff adds +2.0 framing runs, mostly from a tight, high release, before talent takes -2.0")
R += delete("sl_cs_img") + img("sl_cs", "sl_cs_img2", "waterfall", 0.3, 1.15, w=5.55)
R += retext("sl_cs_b2", "Stuff vs Talent", 16, "#FFFFFF", True)
R += relist("sl_cs_l2", [
    "Release side +1.28: sinker leaves 0.8 ft to his arm side vs 2.0 ft for the average sinker (3rd pct; 43 vs 33 deg arm angle)",
    "Extension +0.32, release height +0.21, sink +0.19",
    "Arm-side run only +0.10; velocity -0.21",
], 11)
R += retext("sl_cs_c2", "His movement is not the problem: his release helps. The loss is latent talent.", 12, "#000000", True)
R += retext("sl_cs_src", "2026 border pitches (n = 522). All 7 traits set to the 2021-25 average for the pitch type, split by each trait's share of the log-odds change; the 2026 baseline bar "
            "re-centers on the average 2026 pitch of each type; release side and arm angle confirmed against raw Statcast release_pos_x and arm_angle.", 8)

# 10. Valdez: where talent costs him.
R += retitle("sl_h2_t", "Where talent costs him: 15 points fewer arm-side strikes than expected, though his stuff helps on every edge")
R += delete("sl_h2_img") + img("sl_h2", "sl_h2_img2", "edges", 0.3, 1.3, w=5.75)
R += retext("sl_h2_b2", "Valdez by Edge, 2026", 15, "#FFFFFF", True)
R += relist("sl_h2_l2", [
    "Stuff helps on every edge (+0.38 to +0.56 runs)",
    "Arm side: 35% strikes vs 58% expected, 15 pts worse than the league gap",
    "Top -7 pts; glove side +4; bottom +1",
    "Same arm-side pattern in 2021-26 on his sinker and curve",
], 11)
R += retext("sl_h2_c2", "The talent loss sits on one edge", 12, "#000000", True)
R += retext("sl_h2_src", "2026 border pitches. Right panel: Valdez's strike rate minus the stage-1 expectation on each edge, "
            "minus the 2026 league value on that edge (the 2026 zone ran 9-13 pts tighter than the 2021-25 model).", 8)

# 11. League-wide: two separate sources.
R += retitle("sl_h3_t", "League-wide, stuff and latent talent are separate sources of framing, and they partly offset (r = -0.30)")
R += delete("sl_h3_img") + img("sl_h3", "sl_h3_img2", "scatter", 0.35, 1.1, h=3.9)
R += relist("sl_h3_l2", [
    "Similar-size sources: stuff SD 0.6 runs, talent SD 0.7",
    "r = -0.30: strike-earning stuff tends to come with weaker talent",
    "Model check: part of that may be credit shifting between the stuff smooths and pitcher effects",
], 11)
R += retext("sl_h3_c2", "A team needs both numbers", 12, "#000000", True)
R += retext("sl_h3_src", "2026 border pitches; 305 pitchers with 150+.", 8)

# 12. Takeaway.
R += retitle("sl_n1_t", "Takeaway: pitcher framing = stuff + latent talent, and Valdez shows why teams must measure both")
R += relist("sl_n1_l2", [
    "Stuff is readable now: release, extension and movement, priced by the model",
    "Talent is real per pitch (0.22 vs 0.21 log-odds for catchers) but needs far more than one season of pitches",
    "Valdez: elite stuff, last in talent; arm-side receiving is the target",
], 11)

print(json.dumps(R, separators=(",", ":")))
