# Generates the small exercise datasets of the "Analiza ryzyka" course
# (hand-crafted values, no RNG). Run from data-raw/. One ready-made example
# per kind of input; further variants students build by editing the values.
# (Raw Bananpol data come from bananpol*.R; aggregated 2x2 tables students
# build themselves from counts read off bananpol_alarmy.)
#   - uklad_hamowania: small structure for relsystem (data mode),
#   - dwie_bariery: fault tree for fta with a repeated event (needs repeated
#     labels treated as one event),
#   - drzewo_pozaru: three-level fault tree for fta in node-table mode,
#   - drzewo_rozdzielnica: node table with a shared basic event (one
#     switchboard feeds the detector and the pump).
out <- function(d, name)
  write.csv(d, file.path("..", "data", paste(name, ".csv", sep = "")),
            row.names = FALSE, quote = TRUE, na = "")

# braking: common element C in series with two parallel lines A, B
out(data.frame(
  element = c("C", "A", "B"),
  podsystem = c("C", "AB", "AB"),
  niezawodnosc = c(0.95, 0.90, 0.90)), "uklad_hamowania")

# two independent barriers B1, B2 with common cause C:
# TOP = I AND (C OR (B1 AND B2)) written through its minimal cut sets
# {I, C} OR {I, B1, B2}; I is repeated, so it must be one event
out(data.frame(
  zdarzenie = c("I", "C", "I", "B1", "B2"),
  p = c(0.005, 0.01, 0.005, 0.05, 0.08),
  galaz = c("przekroj_IC", "przekroj_IC", "przekroj_IB", "przekroj_IB", "przekroj_IB")),
  "dwie_bariery")

# Bananpol warehouse fire as a node table (one row per node, parent empty for
# the top event, gate empty for basic events): TOP = Z AND (D OR (S AND O)),
# Z = I1 OR I2 -- three gate levels, beyond the two-level branch model
out(data.frame(
  wezel = c("Nieopanowany pożar", "Zapłon", "Zwarcie w instalacji",
            "Iskra przy ładowaniu", "Zabezpieczenia zawiodły", "Czujka milczy",
            "Gaszenie zawiodło", "Instalacja nie gasi", "Obsługa nie ugasi"),
  rodzic = c("", "Nieopanowany pożar", "Zapłon", "Zapłon", "Nieopanowany pożar",
             "Zabezpieczenia zawiodły", "Zabezpieczenia zawiodły",
             "Gaszenie zawiodło", "Gaszenie zawiodło"),
  bramka = c("AND", "OR", "", "", "OR", "", "AND", "", ""),
  p = c(NA, NA, 0.003, 0.002, NA, 0.05, NA, 0.08, 0.3)),
  "drzewo_pozaru")

# lecture 09, expert review of a draft: the detector and the sprinkler pump
# take power from one switchboard, so "Brak zasilania" is one basic event
# under two gates (needs repeated labels treated as one event)
out(data.frame(
  wezel = c("Nieopanowany pożar hali B", "Zapłon", "Zabezpieczenia zawiodły",
            "Czujka milczy", "Brak zasilania", "Czujka uszkodzona",
            "Instalacja nie gasi", "Brak zasilania", "Instalacja uszkodzona",
            "Zawór zamknięty"),
  rodzic = c("", "Nieopanowany pożar hali B", "Nieopanowany pożar hali B",
             "Zabezpieczenia zawiodły", "Czujka milczy", "Czujka milczy",
             "Zabezpieczenia zawiodły", "Instalacja nie gasi",
             "Instalacja nie gasi", "Instalacja nie gasi"),
  bramka = c("AND", "", "OR", "OR", "", "", "OR", "", "", ""),
  p = c(NA, 0.005, NA, NA, 0.01, 0.05, NA, 0.01, 0.08, 0.02)),
  "drzewo_rozdzielnica")

# two fans and one switchboard (lecture 09, example 9.6; data of lecture 08):
# TOP = (Z OR A) AND (Z OR B) with Z under both tracks; one event, so the
# cut sets are {Z} and {A, B} and P(TOP) = 0.01396 (naive 0.00531)
out(data.frame(
  wezel = c("Chłodzenie komory zawodzi", "Tor A zawodzi", "Rozdzielnica Z",
            "Wentylator A", "Tor B zawodzi", "Rozdzielnica Z", "Wentylator B"),
  rodzic = c("", "Chłodzenie komory zawodzi", "Tor A zawodzi", "Tor A zawodzi",
             "Chłodzenie komory zawodzi", "Tor B zawodzi", "Tor B zawodzi"),
  bramka = c("AND", "OR", "", "", "OR", "", ""),
  p = c(NA, NA, 0.01, 0.08, NA, 0.01, 0.05)),
  "dwa_wentylatory")
