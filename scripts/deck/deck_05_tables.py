"""Join 2026 latent-talent framing runs (season leaderboard) with 2026 stuff runs into
output/deck/lb2026.csv, ranked by latent talent; print the Savant check (Savant's pitcher
framing runs do not strip stuff, so they should track stuff + talent better than talent alone).
Run from the project root after deck_03_stuff_runs.R."""
import sys
from pathlib import Path
import pandas as pd

D = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("output/deck")
stuff = pd.read_csv(D / "stuff_runs_2026.csv").drop(columns="player_id")
board = pd.read_csv("output/tables/leaderboard_pitcher.csv")
l = board[board.season == 2026].merge(stuff, left_on="player_id", right_on="pitcher")
l["rank"] = l.framing_runs.rank(ascending=False).astype(int)
l["stuff_rank"] = l.stuff_runs.rank(ascending=False).astype(int)
l.to_csv(D / "lb2026.csv", index=False)

sav = pd.read_csv("output/tables/savant_comparison_pitcher.csv")
m = sav[sav.season == 2026].merge(l[["player_id", "stuff_runs"]], on="player_id")
m["total"] = m.framing_runs + m.stuff_runs
print(f"2026 pitchers: {len(l)}; stuff vs talent r = {l.stuff_runs.corr(l.framing_runs):.2f}")
print(f"Savant 2026 (n = {len(m)}): r with talent = {m.framing_runs.corr(m.savant_runs):.3f}, "
      f"with stuff + talent = {m.total.corr(m.savant_runs):.3f}")
print(l[l.name == "Framber Valdez"][["framing_runs", "rank", "stuff_runs", "stuff_rank"]].to_string(index=False))
