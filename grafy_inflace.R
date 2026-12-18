# =============================================================================
# Grafy ke komentáři „Ropa zlevňuje, domácí inflace ne“
# Autor: Filip Čermák, prosinec 2026 · uzávěrka dat 17. 12. 2026
#
# Výstup: graf1.png a graf2.png (300 dpi). Rozměry odpovídají obrázkům ve Wordu,
# takže je stačí vyměnit (pravé tlačítko na obrázek → Změnit obrázek → Ze souboru).
#
# Data jsou převzata z veřejných zdrojů, u každé hodnoty je uveden původ:
#   CPI:        ČSÚ, měsíční zprávy „Indexy spotřebitelských cen – inflace“
#               https://csu.gov.cz/inflace-spotrebitelske-ceny
#   Repo sazba: ČNB, rozhodnutí bankovní rady (18. 6. 2026 a 5. 11. 2026)
#               https://www.cnb.cz/cs/menova-politika/br-zapisy-z-jednani/
#   Příspěvky:  ČSÚ, rozklad meziročního přírůstku CPI podle oddílů, listopad 2026
#               https://csu.gov.cz/docs/107508/bdbbcd06-ffe4-af5e-ebf1-0d648108892b/012018261103.pdf
# Ruční přepis lze nahradit stažením řad přímo z ČSÚ (balíček czso) a ČNB (ARAD).
# =============================================================================

library(ggplot2)
library(dplyr)
library(tibble)

# ---- Styl --------------------------------------------------------------------
ink <- "#191919"; ink2 <- "#666666"; grid_col <- "#e7e7e7"; axis_col <- "#c2c2c2"
blue <- "#1e1e1e"; grey <- "#a3a39e"   # hlavní řada téměř černá, repo teplá šedá
good <- "#5a5a57"; bad <- "#c9c8c2"; total_col <- "#ffed00"   # nahoru tmavě šedá, dolů světle šedá, celkem žlutá
pismo <- "Arial"
vel <- 8.5 / .pt  # velikost textu v annotate() odpovídající 8,5 pt

cz <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")

theme_note <- theme_minimal(base_family = pismo, base_size = 8.5) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = grid_col, linewidth = 0.3),
    axis.title = element_blank(),
    axis.text = element_text(colour = ink2),
    axis.line.x = element_line(colour = axis_col, linewidth = 0.4),
    plot.margin = margin(8, 28, 4, 4)   # vpravo místo pro popisky na konci čar
  )

# ---- Graf 1: inflace a repo sazba ---------------------------------------------
d1 <- tribble(
  ~mesic,       ~cpi, ~repo,
  "2025-12-01", 2.1,  3.50,  # ČSÚ, prosinec 2025
  "2026-01-01", 1.6,  3.50,  # ČSÚ, leden 2026 (přesun POZE na stát)
  "2026-02-01", 1.4,  3.50,  # ČSÚ, únor 2026
  "2026-03-01", 1.9,  3.50,  # ČSÚ, březen 2026
  "2026-04-01", 2.5,  3.50,  # ČSÚ, duben 2026
  "2026-05-01", 2.1,  3.50,  # ČSÚ, květen 2026
  "2026-06-01", 1.5,  3.75,  # ČSÚ, červen 2026; ČNB zvýšila repo 18. 6.
  "2026-07-01", 1.7,  3.75,  # ČSÚ, červenec 2026
  "2026-08-01", 1.9,  3.75,  # ČSÚ, srpen 2026
  "2026-09-01", 2.5,  3.75,  # ČSÚ, září 2026
  "2026-10-01", 2.4,  3.75,  # ČSÚ, říjen 2026
  "2026-11-01", 2.4,  4.00   # ČSÚ, listopad 2026; ČNB zvýšila repo 5. 11.
) |>
  mutate(
    mesic = as.Date(mesic),
    x = row_number() - 1,
    popisek = paste0(as.integer(format(mesic, "%m")), "/", format(mesic, "%y"))
  )

posledni <- slice_tail(d1, n = 1)
vrchol <- d1[which.max(d1$cpi), ]   # první maximum = duben 2026
dno <- d1[which.min(d1$cpi), ]      # únor 2026
x_konec <- max(d1$x) + 0.25

p1 <- ggplot(d1, aes(x = x)) +
  annotate("segment", x = -0.4, xend = max(d1$x) + 0.1, y = 2, yend = 2,
           colour = "#9b9b9b", linewidth = 0.4, linetype = "22") +
  geom_vline(xintercept = 2.5, colour = "#b0b0b0", linewidth = 0.35, linetype = "13") +
  geom_step(aes(y = repo), direction = "hv", colour = grey, linewidth = 0.9) +
  geom_line(aes(y = cpi), colour = blue, linewidth = 0.9) +
  geom_point(aes(y = cpi), shape = 21, fill = blue, colour = "white", size = 1.9, stroke = 0.4) +
  annotate("text", x = 2.6, y = 4.72, hjust = 0, size = vel, family = pismo, colour = ink2,
           label = "28. 2.: útok na Írán, výpadek dodávek přes Hormuz") +
  annotate("text", x = x_konec, y = posledni$repo + 0.2, hjust = 0, size = vel, family = pismo, colour = ink,
           label = paste0("repo sazba ", cz(posledni$repo, 2), " %")) +
  annotate("text", x = x_konec, y = posledni$cpi + 0.12, hjust = 0, size = vel, family = pismo,
           colour = ink, fontface = "bold", label = paste0("inflace ", cz(posledni$cpi), " %")) +
  annotate("text", x = x_konec, y = 2, hjust = 0, size = vel, family = pismo, colour = ink2,
           label = "cíl ČNB 2 %") +
  annotate("text", x = vrchol$x, y = vrchol$cpi + 0.28, size = vel, family = pismo, colour = ink,
           label = paste0(cz(vrchol$cpi), " %")) +
  annotate("text", x = dno$x, y = dno$cpi - 0.32, size = vel, family = pismo, colour = ink,
           label = paste0(cz(dno$cpi), " %")) +
  scale_x_continuous(breaks = d1$x, labels = d1$popisek, limits = c(-0.4, max(d1$x) + 2.2), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 5), breaks = 0:5, expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  theme_note

# ---- Graf 2: příspěvky oddílů k listopadové inflaci (vodopád) ----------------
d2 <- tribble(
  ~oddil,                          ~prispevek,
  "Doprava (vč. pohonných hmot)",   0.8,  # oddíl 07
  "Bydlení a energie",              0.6,  # oddíl 04
  "Alkohol a tabák",                0.4,  # oddíl 02
  "Rekreace a kultura",             0.3,  # oddíl 09
  "Restaurace a ubytování",         0.3,  # oddíl 11
  "Ostatní oddíly",                 0.5,  # 03 (−0,1), 05, 06, 08, 10, 12, 13
  "Potraviny a nealk. nápoje",     -0.5   # oddíl 01
) |>
  mutate(
    konec = cumsum(prispevek),
    zacatek = lag(konec, default = 0),
    lo = pmin(zacatek, konec),
    hi = pmax(zacatek, konec),
    y = rev(seq_len(n())) + 1,          # první řádek nahoře, celková inflace dole (y = 1)
    smer = if_else(prispevek >= 0, "nahoru", "dolu"),
    popisek = paste0(if_else(prispevek > 0, "+", "\u2212"), cz(abs(prispevek)), " p. b.")
  )

celkem <- last(d2$konec)
stopifnot(abs(celkem - 2.4) < 1e-9)  # součet musí sedět s celkovou inflací podle ČSÚ

p2 <- ggplot(d2) +
  geom_rect(aes(xmin = lo, xmax = hi, ymin = y - 0.31, ymax = y + 0.31, fill = smer)) +
  geom_segment(aes(x = konec, xend = konec, y = y - 0.31, yend = y - 0.69),
               colour = "#b0b0b0", linewidth = 0.3, linetype = "13") +
  geom_text(aes(x = hi + 0.04, y = y, label = popisek), hjust = 0, size = vel, family = pismo, colour = ink) +
  annotate("rect", xmin = 0, xmax = celkem, ymin = 1 - 0.31, ymax = 1 + 0.31, fill = total_col, colour = "#1e1e1e", linewidth = 0.3) +
  annotate("text", x = celkem + 0.04, y = 1, hjust = 0, size = vel, family = pismo, colour = ink,
           fontface = "bold", label = paste0(cz(celkem), " %")) +
  geom_vline(xintercept = 0, colour = axis_col, linewidth = 0.4) +
  scale_fill_manual(values = c(nahoru = good, dolu = bad), guide = "none") +
  scale_y_continuous(breaks = c(1, d2$y), labels = c("Celková inflace", d2$oddil), expand = c(0.02, 0.02)) +
  scale_x_continuous(limits = c(0, 3.35), expand = c(0, 0)) +
  theme_note +
  theme(
    panel.grid.major.y = element_blank(),
    axis.line.x = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(colour = ink, hjust = 1)
  )

# ---- Export ------------------------------------------------------------------
# Pokud máte balíček ragg, použijte device = ragg::agg_png (spolehlivější písma).
ggsave("graf1.png", p1, width = 6.6, height = 2.85, dpi = 300, bg = "white")
ggsave("graf2.png", p2, width = 6.6, height = 2.75, dpi = 300, bg = "white")
