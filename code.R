
# ---- 1. Setup et def des éres ----
suppressPackageStartupMessages({
  library(rvest); library(httr); library(xml2)
  library(dplyr); library(stringr); library(purrr)
  library(tibble); library(tidyr); library(ggplot2)
})
options(stringsAsFactors = FALSE, scipen = 999, digits = 7)
set.seed(2026)
# Scraping
# ---- 1. Constants & Logic ----------------------------------------------------
BASE <- "https://www.formula1.com"
RESULTS_PATH <- "en/results"
DELAY <- c(1.5, 3.5)
YEARS_ALL  <- 1995:2025
YEARS_TEST <- c(1995, 2005, 2006, 2013, 2014, 2025)
ERA_LEVELS <- c("Era 1 - V10", "Era 2 - V8", "Era 3 - V6 hybrid")
ERA_COLORS <- setNames(c("#6B6B76", "#15151E", "#E10600"), ERA_LEVELS)
era_table <- tribble(
  ~era,                ~start, ~end, ~engine,
  "Era 1 - V10",       1995,   2005, "V10 naturally aspirated",
  "Era 2 - V8",        2006,   2013, "V8 naturally aspirated",
  "Era 3 - V6 hybrid", 2014,   2025, "V6 turbo-hybrid"
) |>
  mutate(era = factor(era, levels = ERA_LEVELS))

era_of <- function(y) {
  y <- as.numeric(y)
  out <- case_when(
    y >= 1995 & y <= 2005 ~ "Era 1 - V10",
    y >= 2006 & y <= 2013 ~ "Era 2 - V8",
    y >= 2014 & y <= 2025 ~ "Era 3 - V6 hybrid",
    TRUE ~ NA_character_
  )
  factor(out, levels = ERA_LEVELS)
}
# circuit de reference
circuits <- tribble(
  ~circuit,            ~pattern,
  "Monza",             "monza|italy",
  "Silverstone",       "silverstone|great britain",
  "Spa-Francorchamps", "spa|belgium",
  "Suzuka",            "suzuka|japan",
  "Monaco",            "monaco"
)
CIRCUIT_RE <- paste(circuits$pattern, collapse = "|")
circuit_of <- function(x) {
  x <- str_to_lower(coalesce(as.character(x), ""))
  out <- vapply(x, function(s) {
    idx <- which(str_detect(s, circuits$pattern))
    if (length(idx)) circuits$circuit[idx[1]] else NA_character_
  }, character(1))
  factor(out, levels = circuits$circuit)
}
season_results_url <- function(year) {
  paste(BASE, RESULTS_PATH, year, "races", sep = "/")
}

race_subpage_url <- function(race_base_url, page = "race-result") {
  paste0(sub("/+$", "", race_base_url), "/", page)
}

theme_f1 <- function(base_size = 18) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", colour = "#15151E"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

stopifnot(!any(is.na(era_of(YEARS_ALL))), is.na(era_of(1994)), is.na(era_of(2026)))
print(table(era_of(YEARS_ALL)))
# -- 2. scraping ----------------------------------------------------
.cache <- new.env(parent = emptyenv())
RESULTS_PREFIX <- if (exists("RESULTS_PATH", inherits = TRUE)) RESULTS_PATH else "en/results"

f1_season_url <- function(year) {
  if (exists("season_results_url", mode = "function", inherits = TRUE)) {
    season_results_url(year)
  } else {
    paste(BASE, RESULTS_PREFIX, year, "races", sep = "/")
  }
}

f1_sub_url <- function(gp_url, page) {
  if (exists("race_subpage_url", mode = "function", inherits = TRUE)) {
    race_subpage_url(gp_url, page)
  } else {
    paste0(sub("/+$", "", gp_url), "/", page)
  }
}

fetch_html <- function(url, use_cache = TRUE, tries = 3) {
  if (use_cache && exists(url, envir = .cache, inherits = FALSE)) {
    return(get(url, envir = .cache))
  }
  for (i in seq_len(tries)) {
    Sys.sleep(runif(1, DELAY[1], DELAY[2]))
    resp <- tryCatch(
      GET(
        url,
        user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"),
        add_headers(
          Accept = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
          `Accept-Language` = "en-US,en;q=0.9,fr;q=0.8"
        ),
        timeout(30)
      ),
      error = function(e) NULL
    )
    if (is.null(resp)) next
    sc <- status_code(resp)
    if (sc == 200) {
      doc <- read_html(content(resp, "text", encoding = "UTF-8"))
      assign(url, doc, envir = .cache)
      return(doc)
    }
    if (sc == 404) break
    if (sc %in% c(403, 429, 503)) Sys.sleep(10 * i)
  }
  warning("Failed: ", url, call. = FALSE)
  NULL
}

clear_cache <- function() rm(list = ls(.cache), envir = .cache)

discover_gps <- function(year) {
  doc <- fetch_html(f1_season_url(year))
  if (is.null(doc)) return(tibble())

  pat <- paste0("^/", RESULTS_PREFIX, "/", year, "/races/[0-9]+/[a-z0-9-]+")
  a <- html_elements(doc, "a")
  href <- html_attr(a, "href")
  keep_idx <- !is.na(href) & str_detect(href, pat)
  a <- a[keep_idx]
  href <- href[keep_idx]

  if (!length(a)) return(tibble())

  clean_href <- str_remove(href, "/(race-result|fastest-laps|qualifying|starting-grid|pit-stop-summary).*$")
  row_txt <- map_chr(a, function(x) {
    anc <- xml_find_first(x, "ancestor::*[self::tr or self::li or self::article][1]")
    txt <- if (inherits(anc, "xml_missing")) html_text2(x) else html_text2(anc)
    if (!nzchar(str_squish(txt))) {
      par <- xml_find_first(x, "ancestor::div[string-length(normalize-space(.)) > 0][1]")
      if (!inherits(par, "xml_missing")) txt <- html_text2(par)
    }
    txt
  })

  tibble(
    year    = year,
    era     = era_of(year),
    gp      = basename(clean_href),
    gp_url  = paste0(BASE, clean_href),
    row_txt = str_squish(str_remove_all(row_txt, "Flag of [^\\n]+"))
  ) |>
    distinct(gp_url, .keep_all = TRUE) |>
    mutate(
      circuit = coalesce(circuit_of(row_txt), circuit_of(str_replace_all(gp, "-", " "))),
      is_ref  = !is.na(circuit)
    )
}

read_table <- function(url, must_have = "^pos|^rank|^no\\.?$|^#") {
  doc <- fetch_html(url)
  if (is.null(doc)) return(tibble())
  tabs <- tryCatch(html_table(doc, fill = TRUE), error = function(e) list())
  tabs <- purrr::keep(tabs, function(t) any(str_detect(str_to_lower(names(t)), must_have)))
  if (!length(tabs)) return(tibble())
  tabs[[1]] |>
    as_tibble(.name_repair = "unique_quiet") |>
    rename_with(function(n) str_squish(str_to_lower(n))) |>
    mutate(across(everything(), as.character))
}

safe_read <- possibly(function(url, gp_url, year, gp, page = NULL) {
  target <- if (is.null(page)) gp_url else f1_sub_url(gp_url, page)
  read_table(target) |> mutate(year = year, gp = gp, .before = 1)
}, otherwise = tibble())

scrape_length <- function(gp_url, year, gp) {
  doc <- fetch_html(gp_url)
  txt <- if (is.null(doc)) "" else html_text2(doc)
  km  <- str_match(txt, "(\\d[.,]\\d{2,3})\\s*km")[, 2]         # [VERIFY]
  m   <- str_match(txt, "(\\d[\\d\\s]{3,5})\\s*m\\b")[, 2]
  len <- coalesce(
    as.numeric(str_replace(km, ",", ".")),
    as.numeric(str_remove_all(m, "\\s")) / 1000
  )
  tibble(year = year, gp = gp, length_km = len)
}

scrape_season <- function(year, results = TRUE, ref = TRUE) {
  gps <- discover_gps(year)
  if (!nrow(gps)) return(list(gps = gps))
  out <- list(gps = gps)

  if (results) {
    out$results <- pmap(
      list(gps$gp_url, gps$year, gps$gp),
      function(u, y, g) safe_read(u, u, y, g, "race-result")   # [VERIFY] slug
    ) |> bind_rows()
  }
  if (ref) {
    r <- filter(gps, is_ref)
    a <- list(r$gp_url, r$year, r$gp)
    out$qualif  <- pmap(a, function(u, y, g) safe_read(u, u, y, g, "qualifying")) |> bind_rows()    # [VERIFY]
    out$fastest <- pmap(a, function(u, y, g) safe_read(u, u, y, g, "fastest-laps")) |> bind_rows()  # [VERIFY]
    out$length  <- pmap(a, function(u, y, g) possibly(scrape_length, tibble())(u, y, g)) |> bind_rows()
  }
  out
}

scrape_years <- function(years, ...) {
  seasons <- set_names(map(years, function(y) {
    message("Season ", y)
    scrape_season(y, ...)
  }), years)
  nms <- unique(unlist(map(seasons, names)))
  set_names(map(nms, function(n) bind_rows(map(seasons, n))), nms)
}
inspect_raw <- function(raw, n = 3) {
  iwalk(raw, function(df, nm) {
    cat("\n==", nm, "== rows:", nrow(df), "cols:", ncol(df), "\n")
    if (nrow(df)) {
      cat("cols:", paste(names(df), collapse = " | "), "\n")
      print(head(df, n), width = 120)
    }
  })
  invisible(raw)
}
raw_test <- scrape_years(YEARS_TEST)
inspect_raw(raw_test)
# -- 3- fiabilite-------------------------
# 1. tableau dnf vs non dnf
is_dnf_status <- function(x) {
  s <- str_to_lower(str_squish(coalesce(as.character(x), "")))
  str_detect(s, "ret|dnf|nc|dsq|dq|dns|wd|excl|retired|accident|engine|gearbox|hydraul")
}

# Trouver la colonne du statut (le nom réel contient des espaces)
status_col <- if ("time / retired" %in% names(raw_test$results)) {
  "time / retired"
} else if ("time/retired" %in% names(raw_test$results)) {
  "time/retired"
} else if ("status" %in% names(raw_test$results)) {
  "status"
} else {
  stop("Colonne de statut introuvable")
}

reliability_by_era <- raw_test$results |>
  mutate(
    year = as.integer(year),
    era = era_of(year),
    is_dnf = is_dnf_status(.data[[status_col]])
  ) |>
  filter(!is.na(era)) |>
  group_by(era, .drop = FALSE) |>
  summarise(
    starts = n(),
    dnfs = sum(is_dnf, na.rm = TRUE),
    dnf_rate = if_else(starts > 0, dnfs / starts, NA_real_),
    .groups = "drop"
  )

tab_dnf <- reliability_by_era |>
  mutate(non_dnf = starts - dnfs) |>
  select(dnfs, non_dnf) |>
  as.matrix()
rownames(tab_dnf) <- reliability_by_era$era

print(names(raw_test$results))
print(tab_dnf)

chi_res <- chisq.test(tab_dnf, correct = FALSE)
n_total <- sum(tab_dnf)
k_min   <- min(nrow(tab_dnf) - 1, ncol(tab_dnf) - 1)
xi_v    <- sqrt(as.numeric(chi_res$statistic) / (n_total * k_min))

# 2. Format labels (French decimal comma to match your poster)
chi_val <- sub("\\.", ",", sprintf("%.1f", as.numeric(chi_res$statistic)))
p_val   <- if (chi_res$p.value < 0.001) {
  "p < 0,001"
} else {
  paste0("p = ", sub("\\.", ",", sprintf("%.3f", chi_res$p.value)))
}
xi_val  <- sub("\\.", ",", sprintf("%.2f", xi_v))

stat_label <- sprintf("Test d'indépendance : χ² = %s (ddl = %d), %s, ξ = %s",
                      chi_val, chi_res$parameter, p_val, xi_val)

# 3. Plot with stats attached
plot_era_df <- tibble(era = factor(ERA_LEVELS, levels = ERA_LEVELS)) |>
  left_join(reliability_by_era, by = "era")

p_reliability <- ggplot(plot_era_df, aes(x = era, y = dnf_rate, fill = era)) +
  geom_col(width = 0.55, na.rm = TRUE, show.legend = FALSE) +
  geom_text(
    aes(label = ifelse(is.na(dnf_rate), "Pas de données",
                       scales::percent(dnf_rate, accuracy = 0.1))),
    vjust = -0.4,
    size = 4.5
  ) +
  scale_fill_manual(values = ERA_COLORS, drop = FALSE) +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Taux d'abandon (DNF / NC) par ère moteur",
    subtitle = stat_label,
    x = NULL,
    y = "Taux de DNF (% des départs)"
  ) +
  theme_f1()

print(p_reliability)
# ---- 4. Speed Evolution on Reference Circuits (In-Memory) -------------------
parse_lap_sec <- function(t_str) {
  s <- str_squish(coalesce(as.character(t_str), ""))
  ifelse(
    str_detect(s, "^[0-9]+:[0-9]{2}(\\.[0-9]+)?$"),
    {
      parts <- str_split_fixed(s, ":", 2)
      as.numeric(parts[, 1]) * 60 + as.numeric(parts[, 2])
    },
    suppressWarnings(as.numeric(s))
  )
}

map_ref_circuit <- function(gp_slug) {
  g <- str_to_lower(str_squish(coalesce(as.character(gp_slug), "")))
  case_when(
    str_detect(g, "italy|monza") ~ "Monza",
    str_detect(g, "great-britain|silverstone") ~ "Silverstone",
    str_detect(g, "belgium|spa") ~ "Spa-Francorchamps",
    str_detect(g, "japan|suzuka") ~ "Suzuka",
    str_detect(g, "monaco") ~ "Monaco",
    TRUE ~ NA_character_
  )
}

# 1. Pole position times (P1 / fastest qualifying time) on reference circuits
pole_speeds <- raw_test$qualif |>
  mutate(
    year = as.integer(year),
    era = era_of(year),
    circuit = map_ref_circuit(gp),
    raw_q_time = coalesce(
      na_if(str_squish(time), ""),
      na_if(str_squish(q3), ""),
      na_if(str_squish(q2), ""),
      na_if(str_squish(q1), "")
    ),
    lap_sec = parse_lap_sec(raw_q_time)
  ) |>
  filter(!is.na(circuit), !is.na(lap_sec)) |>
  group_by(year, era, circuit) |>
  summarise(
    pole_sec = min(lap_sec, na.rm = TRUE),
    pole_driver = driver[which.min(lap_sec)],
    pole_team = team[which.min(lap_sec)],
    .groups = "drop"
  )

# 2. Race fastest lap time and average speed (km/h) on reference circuits
fl_speeds <- raw_test$fastest |>
  mutate(
    year = as.integer(year),
    era = era_of(year),
    circuit = map_ref_circuit(gp),
    fl_sec = parse_lap_sec(time),
    avg_kmh = suppressWarnings(as.numeric(.data[["avg. speed"]]))
  ) |>
  filter(!is.na(circuit), !is.na(fl_sec)) |>
  group_by(year, era, circuit) |>
  summarise(
    fastest_lap_sec = min(fl_sec, na.rm = TRUE),
    max_avg_kmh = if (all(is.na(avg_kmh))) NA_real_ else max(avg_kmh, na.rm = TRUE),
    fl_driver = driver[which.min(fl_sec)],
    .groups = "drop"
  )

speed_summary <- full_join(pole_speeds, fl_speeds, by = c("year", "era", "circuit")) |>
  arrange(circuit, year)
# ---- 4c. Courbes Qualification vs Course + Écarts entre ères + Print vmoy ----
fmt_fr <- function(x, d = 1) {
  ifelse(is.na(x), "NA", sub("\\.", ",", sprintf(paste0("%.", d, "f"), x)))
}

fmt_fr_signed <- function(x, d = 1) {
  ifelse(is.na(x), "NA", sub("\\.", ",", sprintf(paste0("%+.", d, "f"), x)))
}

circuit_len_ref <- tibble::tribble(
  ~circuit,            ~len_km,
  "Monza",             5.793,
  "Silverstone",       5.891,
  "Spa-Francorchamps", 7.004,
  "Suzuka",            5.807,
  "Monaco",            3.337
)

ref_circuits <- c("Monza", "Silverstone", "Spa-Francorchamps", "Suzuka", "Monaco")

# 1. Table de vitesse par saison / circuit / ère (priorité à max_avg_kmh, repli longueur / temps)
speed_era_df <- speed_summary |>
  dplyr::left_join(circuit_len_ref, by = "circuit") |>
  dplyr::mutate(
    era = dplyr::coalesce(era, era_of(year)),
    v_calc_kmh = dplyr::if_else(
      !is.na(fastest_lap_sec) & fastest_lap_sec > 0,
      3.6 * (len_km * 1000) / fastest_lap_sec,
      NA_real_
    ),
    speed_metric = dplyr::coalesce(max_avg_kmh, v_calc_kmh)
  ) |>
  dplyr::filter(!is.na(era), circuit %in% ref_circuits, is.finite(speed_metric))

# 2. Grille complète des 15 couples (5 circuits x 3 ères)
vm_15 <- speed_era_df |>
  dplyr::group_by(circuit, era) |>
  dplyr::summarise(vmoy = mean(speed_metric), .groups = "drop") |>
  tidyr::complete(
    circuit = factor(ref_circuits, levels = ref_circuits),
    era = factor(ERA_LEVELS, levels = ERA_LEVELS),
    fill = list(vmoy = NA_real_)
  ) |>
  dplyr::arrange(era, circuit)

# 3. Moyenne par ère = somme des 5 vmoy de circuits / 5
vm_era_5 <- vm_15 |>
  dplyr::group_by(era) |>
  dplyr::summarise(
    nb_circuits_ok = sum(!is.na(vmoy)),
    vmoy_era = sum(vmoy, na.rm = TRUE) / 5,
    vmoy_era_strict = if (all(!is.na(vmoy))) mean(vmoy) else NA_real_,
    .groups = "drop"
  )

# 4. Écarts moyens entre ères (sur la base des circuits disponibles)
ecart_wide <- vm_15 |>
  dplyr::select(circuit, era, vmoy) |>
  tidyr::pivot_wider(names_from = era, values_from = vmoy)

era1 <- ERA_LEVELS[1]
era2 <- ERA_LEVELS[2]
era3 <- ERA_LEVELS[3]

ecart_1_2 <- if (all(c(era1, era2) %in% names(ecart_wide))) {
  mean(ecart_wide[[era2]] - ecart_wide[[era1]], na.rm = TRUE)
} else NA_real_

ecart_2_3 <- if (all(c(era2, era3) %in% names(ecart_wide))) {
  mean(ecart_wide[[era3]] - ecart_wide[[era2]], na.rm = TRUE)
} else NA_real_

gain_1_3 <- if (all(c(era1, era3) %in% names(ecart_wide))) {
  mean(ecart_wide[[era3]] - ecart_wide[[era1]], na.rm = TRUE)
} else NA_real_

subtitle_ecarts <- paste(
  c(
    "Comparaison pole vs meilleur tour",
    paste0("Écart Ère 1→2 : ", fmt_fr_signed(ecart_1_2, 1), " km/h"),
    paste0("Écart Ère 2→3 : ", fmt_fr_signed(ecart_2_3, 1), " km/h"),
    paste0("Écart moyen Ère 1→3 : ", fmt_fr_signed(gain_1_3, 1), " km/h")
  ),
  collapse = " | "
)

# 5. Graphique en courbes 
speed_long <- speed_summary |>
  dplyr::select(
    year, era, circuit,
    `Pole (Qualif)` = pole_sec,
    `Meilleur tour (Course)` = fastest_lap_sec
  ) |>
  tidyr::pivot_longer(
    cols = c(`Pole (Qualif)`, `Meilleur tour (Course)`),
    names_to = "session",
    values_to = "seconds"
  ) |>
  dplyr::filter(!is.na(seconds)) |>
  dplyr::mutate(year_f = factor(year, levels = sort(unique(year))))

p_pace_compare <- ggplot(speed_long, aes(x = year_f, y = seconds, color = session, group = session)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.4) +
  facet_wrap(~ circuit, scales = "free_y") +
  labs(
    title = "Rythme Qualification vs Course sur les circuits de référence",
    subtitle = subtitle_ecarts,
    x = "Saison",
    y = "Temps au tour (secondes)",
    color = "Session"
  ) +
  theme_f1() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.margin = margin(10, 15, 20, 10)
  )

print(p_pace_compare)

# 6. Affichage console en phrases : 15 vmoy (5 circuits x 3 ères) + 3 vmoy d'ère (/ 5)
cat("\n--- Vitesses moyennes par circuit et par ère (15 valeurs) ---\n")
for (i in seq_len(nrow(vm_15))) {
  cat(sprintf(
    "Sur %s, pour %s, la vitesse moyenne (vmoy) est de %s km/h.\n",
    as.character(vm_15$circuit[i]),
    as.character(vm_15$era[i]),
    fmt_fr(vm_15$vmoy[i], 1)
  ))
}

cat("\n--- Vitesse moyenne globale par ère (somme des 5 circuits / 5) ---\n")
for (i in seq_len(nrow(vm_era_5))) {
  cat(sprintf(
    "Pour %s, la vitesse moyenne globale (somme des 5 circuits divisée par 5) est de %s km/h (%d/5 circuits renseignés).\n",
    as.character(vm_era_5$era[i]),
    fmt_fr(vm_era_5$vmoy_era[i], 1),
    vm_era_5$nb_circuits_ok[i]
  ))
}

# ---- 5. Constructor / Engine Dominance Analysis (In-Memory) -----------------
extract_engine <- function(team_str) {
  t <- str_to_lower(str_squish(coalesce(as.character(team_str), "")))
  case_when(
    str_detect(t, "mercedes") ~ "Mercedes",
    str_detect(t, "ferrari") ~ "Ferrari",
    str_detect(t, "renault") ~ "Renault",
    str_detect(t, "honda|rbpt") ~ "Honda / RBPT",
    str_detect(t, "bmw") ~ "BMW",
    str_detect(t, "ford|cosworth") ~ "Ford / Cosworth",
    str_detect(t, "toyota") ~ "Toyota",
    str_detect(t, "peugeot") ~ "Peugeot",
    str_detect(t, "mugen") ~ "Mugen-Honda",
    str_detect(t, "audi") ~ "Audi",
    TRUE ~ team_str
  )
}

dominance_clean <- raw_test$results |>
  mutate(
    year = as.integer(year),
    era = era_of(year),
    engine = extract_engine(team),
    pos_num = suppressWarnings(as.integer(str_squish(as.character(.data[["pos."]])))),
    pts_num = coalesce(suppressWarnings(as.numeric(str_squish(as.character(.data[["pts."]])))), 0),
    is_win = !is.na(pos_num) & pos_num == 1L,
    is_podium = !is.na(pos_num) & pos_num <= 3L
  ) |>
  filter(!is.na(era))

# 1. Part des victoires (s_k) par motoriste et par saison
engine_season_dom <- dominance_clean |>
  group_by(year, era, engine) |>
  summarise(
    races = n_distinct(gp),
    wins = sum(is_win),
    podiums = sum(is_podium),
    points = sum(pts_num, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(year, era) |>
  mutate(
    season_wins = sum(wins),
    s_k = if_else(season_wins > 0, wins / season_wins, 0)
  ) |>
  ungroup()

# Résumé par saison : top motoriste + % victoires + HHI (0..10000)
season_dominance_summary <- engine_season_dom |>
  group_by(year, era) |>
  summarise(
    dominant_engine = engine[which.max(wins)],
    top_engine_wins = max(wins),
    total_races = max(season_wins),
    top_engine_win_share = max(s_k),
    hhi_10000 = round(sum(s_k^2) * 10000),
    .groups = "drop"
  ) |>
  arrange(year)

# 2. Graphique : Top motoriste (% victoires) + HHI sur chaque barre
p_dominance <- ggplot(season_dominance_summary, aes(x = factor(year), y = top_engine_win_share, fill = era)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(
      label = paste0(
        dominant_engine, "\n(",
        scales::percent(top_engine_win_share, accuracy = 1),
        ") • HHI ", hhi_10000
      )
    ),
    vjust = -0.22,
    size = 3.0,
    lineheight = 0.95
  ) +
  scale_fill_manual(values = ERA_COLORS, drop = FALSE) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1.15),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "Dominance motoriste : part des victoires du n°1 et indice HHI",
    subtitle = "HHI = Σ s_k² × 10 000 (0 = ouverte, 10 000 = monopole) | Bornes : 1995, 2005, 2006, 2013, 2014, 2025",
    x = "Saison",
    y = "Part des victoires de la saison (%)",
    fill = "Ère moteur"
  ) +
  theme_f1() +
  theme(plot.margin = margin(10, 15, 20, 10))

print(p_dominance)

# Fenêtre 1 : Fiabilité
windows(width = 10, height = 6, title = "1 - Fiabilité")
print(p_reliability)

# Fenêtre 2 : Vitesse
windows(width = 12, height = 7, title = "2 - Vitesse")
print(p_pace_compare)

# Fenêtre 3 : Dominance constructeur
windows(width = 10, height = 6, title = "3 - Dominance")
print(p_dominance)

# ---- Export Ready-to-Paste Summaries for Datawrapper -----------------------
setwd("c:/f1")

# 1. Reliability summary by era (adjust column names if your era summary uses slightly different names)
dw_fiabilite <- plot_era_df |>
  transmute(
    Era = as.character(era),
    Taux_Abandon_Pct = round(dnf_rate * 100, 1)
  )
write.csv(dw_fiabilite, "datawrapper_fiabilite.csv", row.names = FALSE)

# 2. Speed summary: Pole vs Fastest Lap (seconds) by circuit and season
dw_vitesse <- speed_summary |>
  transmute(
    Saison = year,
    Circuit = circuit,
    Pole_Sec = round(pole_sec, 2),
    Meilleur_Tour_Sec = round(fastest_lap_sec, 2)
  ) |>
  arrange(Circuit, Saison)
write.csv(dw_vitesse, "datawrapper_vitesse.csv", row.names = FALSE)

# 3. Dominance summary: Top engine win share (%) and HHI by season
dw_dominance <- season_dominance_summary |>
  mutate(
    Motoriste_Dominant = if_else(
      year == 2025L & dominant_engine == "McLaren",
      "Mercedes", # à ajuster si tu as la vraie PU 2025 dans tes données
      dominant_engine
    )
  ) |>
  transmute(
    Saison = as.character(year),
    Ere = as.character(era),
    Motoriste_Dominant = Motoriste_Dominant,
    Part_Victoires_Pct = round(top_engine_win_share * 100, 1),
    HHI = round(hhi_10000, 0)
  ) |>
  arrange(Saison)

write.csv(dw_dominance, "datawrapper_dominance.csv", row.names = FALSE)