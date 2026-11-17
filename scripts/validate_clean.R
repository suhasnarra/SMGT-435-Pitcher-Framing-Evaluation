# Sanity-check the cleaned called-pitch table on real data. Run from the project root
# after the acquire and clean stages: Rscript scripts/validate_clean.R
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)

raw <- fetch_statcast_seasons(SEASONS)
called <- clean_pitches(raw)

check <- function(ok, msg) {
  cat(if (ok) "PASS" else "FAIL", "-", msg, "\n")
  if (!ok) quit(status = 1)
}

cat("Raw pitches:", nrow(raw), " Called pitches kept:", nrow(called), "\n")
check(!anyDuplicated(raw[c("game_id", "event_index", "pitch_number")]), "no duplicate raw pitches")
check(all(raw$game_type == "R"), "raw data is regular season only")
check(all(called$description %in% CALLED_PITCH_DESCRIPTIONS), "only called pitches")
check(!anyNA(called[c(CALLED_PITCH_FEATURES, "plate_z_norm", "count", "pitch_type")]),
      "no missing features, zone height, count, or pitch type")
check(all(levels(called$count) == COUNT_LEVELS) && !anyNA(called$count), "12 valid counts")

# Trajectory re-anchoring: the derived release point and release velocity should agree with
# Statcast's own release_pos_x / release_pos_z and release_speed (mph).
release_gap <- with(called, pmax(abs(x0 - release_pos_x), abs(z0 - release_pos_z)))
speed_gap <- with(called, sqrt(vx0^2 + vy0^2 + vz0^2) * 3600 / 5280 - release_speed)
cat("Release point gap (ft), 99th pct:", quantile(release_gap, 0.99),
    " Release speed gap (mph), 1st/99th pct:", quantile(speed_gap, c(0.01, 0.99)), "\n")
check(quantile(release_gap, 0.99) < 0.05, "derived x0/z0 match Statcast release point")
check(all(abs(quantile(speed_gap, c(0.01, 0.99))) < 0.5), "derived release velocity matches release_speed")
check(abs(cor(called$ind_vert_break, called$pfx_z)) > 0.95 && abs(cor(called$horiz_break, called$pfx_x)) > 0.95,
      "derived break tracks Statcast pfx_x / pfx_z")

# Zone normalization: called-strike rate should peak inside [0, 1] and be low well outside.
zone <- called |>
  dplyr::mutate(z_bin = cut(plate_z_norm, c(-Inf, -0.25, 0, 0.25, 0.5, 0.75, 1, 1.25, Inf))) |>
  dplyr::filter(abs(plate_x) < 0.7) |>
  dplyr::summarise(n = dplyr::n(), strike_rate = mean(is_strike), .by = z_bin) |>
  dplyr::arrange(z_bin)
print(zone)
mid <- zone$strike_rate[zone$z_bin %in% c("(0.25,0.5]", "(0.5,0.75]")]
out <- zone$strike_rate[zone$z_bin %in% c("(-Inf,-0.25]", "(1.25, Inf]")]
check(all(mid > 0.9) && all(out < 0.1), "strike rate ~1 mid-zone, ~0 well outside (normalized height)")

# Count: called-strike rate should be higher in hitter's counts (3-0) than pitcher's (0-2).
by_count <- dplyr::summarise(called, n = dplyr::n(), strike_rate = mean(is_strike), .by = count) |>
  dplyr::arrange(count)
print(by_count)
check(by_count$strike_rate[by_count$count == "3-0"] > by_count$strike_rate[by_count$count == "0-2"],
      "3-0 strike rate exceeds 0-2 (known count effect)")

# Pitch type: every family has enough pitches; report what was dropped.
by_type <- dplyr::count(called, pitch_type, sort = TRUE)
print(by_type)
dropped <- raw |>
  dplyr::filter(description %in% CALLED_PITCH_DESCRIPTIONS,
                is.na(pitch_type) | !pitch_type %in% names(PITCH_TYPE_FAMILIES)) |>
  dplyr::count(pitch_type, sort = TRUE)
cat("Called pitches dropped for unmapped pitch type:\n"); print(dropped)
check(min(by_type$n) >= 5000, "every pitch family has at least 5,000 called pitches")

# Whitepaper open question: how many catchers does each pitcher throw to, per pitch type?
pairs <- called |>
  dplyr::distinct(pitcher, catcher, pitch_type) |>
  dplyr::count(pitcher, pitch_type, name = "n_catchers")
cat("Catchers per pitcher x pitch type:\n"); print(table(pmin(pairs$n_catchers, 5)))
