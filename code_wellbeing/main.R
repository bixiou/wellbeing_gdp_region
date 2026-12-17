# =====================================================================================================
# main.R — Reproducible pipeline for:
#   (i)  "GDP per capita is a poor predictor of national well-being" (region vs. income), and
#   (ii) "Gallup vs. WVS: wording or sampling?" (decomposition using the Fabre 2025 survey experiment).
#   Versions: Journal of Economic Psychology (tables *_joep.tex) and Journal of Happiness Studies (tables *_jhs.tex, Sections 3.5-3.6).
# Author: Adrien Fabre (CNRS, CIRED). Run from the folder code_wellbeing/:  Rscript main.R
# Inputs: ../data/ (see README.md). Outputs: ../tables/main/ and ../figures/main/ (overwritten at each run).
# =====================================================================================================
#
# SUMMARY OF THE LOGIC
# 0. Setup: packages, options, seed, paths, small helpers (weighted means, LaTeX export, number macros).
# 1. Data
#    1.1 Country codes and world regions: the 5-region classification of old_data.R (UN regional groups,
#        with the Middle East and Central Asia in "Asia", Turkey in "Western"), extended by rule to all
#        countries; plus alternative classifications (6 regions of old_data.R, World Bank regions,
#        continents) for robustness.
#    1.2 GDP p.c. and population from the World Bank API (vintage of 2026-09-27, frozen in ../data/). Missing
#        values are filled automatically (replacing old manual imputations): PPP series are back-casted with
#        the growth of constant-$ GDP; countries absent from the World Bank (Taiwan, recent Venezuela...)
#        use IMF WEO data converted to constant $ with the U.S. deflator. Flags keep track of imputations.
#    1.3 WVS (waves 1-7, 1981-2022) completed with the Joint EVS/WVS 2017-2022 dataset (EVS 2017 wave and recent WVS-7 surveys):
#        country-year well-being indicators from the microdata (survey weights).
#    1.4 Gallup World Poll: country-year indicators from the ladder distributions (gallup.xlsx, where
#        wave w = year w + 2005; sub-waves of a year are pooled), and World Happiness Report (WHR) 3-year
#        ladder means up to 2023-2025.
#    1.5 Fabre (2025): individual data from 10 countries with 4 randomized question variants
#        (Gallup ladder vs. WVS satisfaction wording x 0-10 vs. 1-10 scale).
# 2. Region vs. income as predictors of national well-being (update of old_data.R)
#    2.1 For each specification x well-being indicator x income variable: R² of income alone, region alone,
#        both; Shapley/LMG share of explained variance due to income (analytical with two regressors);
#        adjusted R²; leave-one-country-out cross-validated R² (out-of-sample predictive capacity).
#    2.2 Specifications: WVS pooled, by wave, population-weighted, last observation per country, without
#        pandemic years, without GDP imputations, old GDP vintage, without Latin America & Eastern Europe,
#        alternative region classifications, Gallup (all years / latest), WHR 2023-2025.
#    2.3 Descriptives: correlation between indicators, slopes and significance, happiest countries,
#        first split of a regression tree, within-country relation, cultural variables, non-response.
#    2.4 Figures.
# 3. The Gallup/WVS discrepancy: wording or sampling?
#    3.1 Experimental effects of wording and scale in Fabre (2025): individual-level regressions with
#        country fixed effects, heterogeneity by country and by income.
#    3.2 Country-level decomposition, for the 10 countries: observed gap D = WVS - Gallup (same year)
#        = question effect Q (Fabre: satisfaction 1-10 minus ladder 0-10, same sample)
#        + residual R (sample frame, mode, context, translation, timing). Covariance decomposition across
#        countries, relation with GDP, bootstrap confidence intervals.
#    3.3 Global discrepancy: Gallup vs. WVS in all common country-years; how much of the difference in
#        the GDP gradient/R² could the (experimentally estimated) wording effect account for?
#    3.4 Representativeness of WVS/EVS samples.
#    3.5 Revision (after the review at the Journal of Economic Psychology): country-level inference for the ten-country comparison (country and
#        two-stage bootstrap, leave-one-country-out, exact swap test, HC3), Gallup weights (WHR check), samples (all years vs. last observation),
#        bootstrap standard errors of the R² tables, generalized additive models, exact sample counts.
#    3.6 Global Flourishing Study (waves 1-2, 23 countries): ladder and life satisfaction asked to the same respondents; their relation with GDP,
#        the satisfaction - ladder gap across countries, and comparison with Gallup and the WVS in the same countries.
#    3.7 Pooled model of country means (Gallup, WVS, GFS, survey experiment): question, scale and survey effects on the income gradient; happiest
#        countries in Gallup; other correlates for all indicators.
# 4. Export of numbers used in the papers as LaTeX macros (../tables/main/numbers.tex).
# =====================================================================================================


##### 0. Setup #####
packages <- c("dplyr", "tidyr", "readxl", "openxlsx", "haven", "ggplot2", "ggrepel", "sandwich", "lmtest", "fixest", "jsonlite", "countrycode", "rpart", "mgcv")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages)) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))

set.seed(20250415) # Used for k-means and bootstrap
data_vintage <- "2026-09-27" # Date of the World Bank / IMF downloads used in the papers (files ../data/*_2026-09-27.json), frozen for reproducibility
refresh_downloads <- FALSE # TRUE to download a new vintage (saved with today's date, without overwriting the frozen one); results may then change
n_bootstrap <- as.numeric(Sys.getenv("N_BOOTSTRAP", 1000)) # number of bootstrap replications (env. variable N_BOOTSTRAP for quick tests)
data_folder <- "../data/"
tables_folder <- "../tables/main/"
figures_folder <- "../figures/main/"
dir.create(tables_folder, showWarnings = FALSE, recursive = TRUE)
dir.create(figures_folder, showWarnings = FALSE, recursive = TRUE)
options(dplyr.summarise.inform = FALSE, width = 200, timeout = 900) # large downloads from the World Bank API can be slow

#' Weighted mean ignoring NA
#' @param x Numeric (or logical) vector.
#' @param w Weights (default: equal weights).
#' @return The weighted mean of the non-missing values.
wmean <- function(x, w = rep(1, length(x))) { keep <- !is.na(x) & !is.na(w); sum(x[keep] * w[keep]) / sum(w[keep]) }

#' Store a number to be exported as a LaTeX macro (e.g. \NshareRegionBetter) for the papers
#' @param name Macro name (letters only).
#' @param value Number or string.
#' @param digits Number of digits for rounding.
#' @param percent If TRUE, value is multiplied by 100 and rounded (without the % sign).
add_number <- function(name, value, digits = 2, percent = FALSE) {
  # Shares and R² between -1.5 and 1.5 are also exported in percent, as \<name>Percent (e.g. \gfsRLadderPercent), for the text
  if (is.numeric(value) && !percent && length(value) == 1 && !is.na(value) && abs(value) <= 1.5) numbers[[paste0(name, "Percent")]] <<- latex_minus(format(round(100 * value)))
  if (is.numeric(value)) value <- if (percent) format(round(100 * value, max(0, digits - 2)), nsmall = max(0, digits - 2)) else format(round(value, digits), nsmall = digits, big.mark = ",")
  numbers[[name]] <<- latex_minus(trimws(as.character(value)))
}

#' Store a p-value as a LaTeX macro including the relation sign, following the Journal of Economic Psychology style
#' (three decimals without leading zero, e.g. "= .023", or "< .001"); to be used in math mode as $p \macro$
#' @param name Macro name (letters only).
#' @param p p-value.
add_p <- function(name, p) numbers[[name]] <<- if (p < 0.001) "< .001" else paste0("= ", sub("^0", "", formatC(p, format = "f", digits = 3)))

#' Typeset a leading minus sign as a proper minus in LaTeX (works in text and math mode)
#' @param x Character vector of formatted numbers.
#' @return x with "-" at the start replaced by "\\ensuremath{-}".
latex_minus <- function(x) sub("^-", "\\\\ensuremath{-}", x)
numbers <- list()

#' Write a data frame as a booktabs LaTeX table (tabular only, to be \input in a table environment)
#' @param df Data frame (first column is used as row labels).
#' @param file File name (without folder).
#' @param digits Rounding of numeric columns.
#' @param align Column alignment string (default: l then c).
#' @param header Optional custom header line (LaTeX, without trailing \\).
#' @param midrule_before Row indices before which a \midrule is inserted.
#' @param bold Optional logical matrix (same dimensions as df) of cells to print in bold. When given, a copy without bold
#'   is also written with the suffix _joep (the Journal of Economic Psychology bans boldface in tables).
write_latex_table <- function(df, file, digits = 2, align = NULL, header = NULL, midrule_before = c(), bold = NULL) {
  if (!is.null(bold)) write_latex_table(df, sub("\\.tex$", "_joep.tex", file), digits, align, header, midrule_before)
  df <- as.data.frame(df)
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- ifelse(is.na(df[[j]]), "", latex_minus(formatC(df[[j]], format = "f", digits = digits)))
  if (!is.null(bold)) for (j in seq_along(df)) df[[j]] <- ifelse(!is.na(bold[, j]) & bold[, j] & df[[j]] != "", paste0("\\textbf{", df[[j]], "}"), df[[j]])
  if (is.null(align)) align <- paste0("l", strrep("c", ncol(df) - 1))
  if (is.null(header)) header <- paste(names(df), collapse = " & ")
  rows <- apply(df, 1, function(r) paste(r, collapse = " & "))
  body <- unlist(lapply(seq_along(rows), function(i) c(if (i %in% midrule_before) "\\midrule", paste(rows[i], "\\\\"))))
  writeLines(c(paste0("\\begin{tabular}{", align, "}"), "\\toprule", paste(header, "\\\\"), "\\midrule", body, "\\bottomrule", "\\end{tabular}"), paste0(tables_folder, file))
}

#' Format coefficients with significance stars, following the Journal of Economic Psychology convention (* p<.05, ** p<.01, *** p<.001)
#' @param coef Coefficients.
#' @param p p-values.
#' @param digits Number of decimals.
#' @return Character vector, e.g. "0.109$^{***}$".
with_stars <- function(coef, p, digits = 3) paste0(latex_minus(formatC(coef, format = "f", digits = digits)), ifelse(p < 0.001, "$^{***}$", ifelse(p < 0.01, "$^{**}$", ifelse(p < 0.05, "$^{*}$", ""))))

#' Break a column header over several lines (before parentheses, after " -- " and " + ") with \makecell
#' @param x Character vector of headers.
#' @return Character vector of \makecell{} headers.
break_header <- function(x) paste0("\\makecell{", gsub(" \\(", "\\\\\\\\(", gsub(" (--|\\+) ", " \\1\\\\\\\\", x)), "}")

#' Write a regression table in the Journal of Economic Psychology format (one regression per column, coefficient with
#' significance stars, standard error in parentheses below, then number of observations and R²)
#' @param panels List of data frames (one per panel), with one row per regression and columns label (dependent variable), coef, se, p, r2, n.
#' @param file File name (without folder).
#' @param regressor Label of the regressor.
#' @param panel_titles Optional titles of the panels.
#' @param r2_label Label of the R² row.
#' @param digits Number of decimals of coefficients and standard errors.
write_regression_table <- function(panels, file, regressor, panel_titles = NULL, r2_label = "$R^2$", digits = 3) {
  n_col <- max(sapply(panels, nrow))
  row <- function(...) paste(paste(c(...), collapse = " & "), "\\\\")
  pad <- function(x) c(x, rep("", n_col - length(x)))
  lines <- c(); first_column <- 0
  for (k in seq_along(panels)) {
    d <- panels[[k]]
    if (k > 1) lines <- c(lines, "\\midrule")
    if (!is.null(panel_titles)) lines <- c(lines, paste0("\\multicolumn{", n_col + 1, "}{l}{\\textit{", panel_titles[k], "}} \\\\"))
    lines <- c(lines, row("Dependent variable:", pad(break_header(d$label))), row("", pad(paste0("(", first_column + seq_len(nrow(d)), ")"))), "\\midrule",
               row(regressor, pad(with_stars(d$coef, d$p, digits))), row("", pad(paste0("(", formatC(d$se, format = "f", digits = digits), ")"))),
               row("Observations", pad(format(d$n, big.mark = ","))), row(r2_label, pad(formatC(d$r2, format = "f", digits = 3))))
    first_column <- first_column + nrow(d)
  }
  writeLines(c(paste0("\\begin{tabular}{l", strrep("c", n_col), "}"), "\\toprule", lines, "\\bottomrule", "\\end{tabular}"), paste0(tables_folder, file))
}

#' Use a frozen download (vintage data_vintage), or download a new vintage if refresh_downloads is TRUE
#' @param url URL.
#' @param name File name without extension; the vintage date and ".json" are appended.
#' @param vintage Date of the frozen download (default: data_vintage).
#' @return The local path.
cached_download <- function(url, name, vintage = data_vintage) {
  if (refresh_downloads) vintage <- as.character(Sys.Date())
  file <- paste0(data_folder, name, "_", vintage, ".json")
  if (!file.exists(file)) {
    if (!refresh_downloads) stop("Frozen download ", file, " is missing: restore it from the repository, or set refresh_downloads <- TRUE to download a new vintage.")
    download.file(url, file, quiet = TRUE, mode = "wb")
  }
  return(file)
}


#' Save a ggplot as PDF (and PNG), with reproducible PDF files
#'
#' R writes the creation time into each PDF, so that re-running the script changes all figure files even when their
#' content is unchanged. The dates are replaced by a fixed date of the same length (byte offsets remain valid).
#' @param plot ggplot object. @param name File name without extension (in figures_folder).
#' @param width,height Size in inches. @param png If TRUE, also saves a PNG version (200 dpi).
save_figure <- function(plot, name, width = 7, height = 4.5, png = TRUE) {
  file <- paste0(figures_folder, name, ".pdf")
  ggsave(file, plot, width = width, height = height)
  bytes <- readBin(file, "raw", file.info(file)$size)
  for (key in c("/CreationDate (D:", "/ModDate (D:")) {
    pattern <- charToRaw(key); k <- length(pattern)
    for (i in which(bytes == pattern[1])) if (i + k + 13 <= length(bytes) && identical(bytes[i:(i + k - 1)], pattern)) bytes[(i + k):(i + k + 13)] <- charToRaw("20000101000000")
  }
  writeBin(bytes, file)
  if (png) ggsave(paste0(figures_folder, name, ".png"), plot, width = width, height = height, dpi = 200)
}

##### 1.1 Country codes and regions #####
country_mapping <- read.csv(paste0(data_folder, "country_code_mapping.csv"))
iso3_of_iso2 <- setNames(country_mapping$code, country_mapping$alpha.2)
country_of_iso3 <- setNames(country_mapping$country, country_mapping$code)

# 6-region classification of old_data.R (UN regional groups, WVS countries), and its 5-region version (main).
region6_list <- list(
  "Africa" = c("BFA", "DZA", "ETH", "GHA", "KEN", "LBY", "MAR", "MLI", "NGA", "RWA", "TUN", "TZA", "UGA", "ZAF", "ZMB", "ZWE", "XXS"),
  "Latin America" = c("ARG", "BOL", "BRA", "CHL", "COL", "DOM", "ECU", "GTM", "HTI", "MEX", "NIC", "PER", "PRI", "SLV", "TTO", "URY", "VEN"),
  "Ex-Eastern Block" = c("ALB", "ARM", "AZE", "BIH", "BGR", "BLR", "CZE", "EST", "GEO", "HRV", "HUN", "KAZ", "KGZ", "LTU", "LVA", "MDA", "MKD", "MNE", "POL", "ROU", "RUS", "SRB", "SVK", "SVN", "TJK", "UKR", "UZB", "XXN", "XXK", "XKX"),
  "Middle East" = c("EGY", "IRN", "IRQ", "ISR", "JOR", "KWT", "LBN", "PSE", "QAT", "SAU", "TUR", "YEM"),
  "Western" = c("AND", "AUS", "CAN", "CHE", "CYP", "DEU", "ESP", "FIN", "FRA", "GBR", "GRC", "ITA", "NIR", "NLD", "NOR", "NZL", "SWE", "USA", "XXY"),
  "Asia" = c("BGD", "CHN", "HKG", "IDN", "IND", "JPN", "KOR", "MAC", "MDV", "MMR", "MNG", "MYS", "PAK", "PHL", "SGP", "THA", "TWN", "VNM"))
ex_communist_europe <- c(region6_list$`Ex-Eastern Block`[!region6_list$`Ex-Eastern Block` %in% c("KAZ", "KGZ", "TJK", "UZB")])
central_asia <- c("KAZ", "KGZ", "TJK", "UZB", "TKM")

#' Main 5-region classification (Africa, Asia, Eastern Europe, Latin America, Western)
#'
#' Follows old_data.R for WVS countries (UN regional groups; Middle East and Central Asia in Asia; Egypt in
#' Africa; Turkey in Western) and extends it by rule to other countries (e.g. Gallup-only countries).
#' @param code ISO3 codes (vector).
#' @return Character vector of regions.
region5_of <- function(code) {
  continent <- suppressWarnings(countrycode(code, "iso3c", "continent", warn = FALSE))
  sapply(seq_along(code), function(i) {
    c <- code[i]; k <- continent[i]
    if (c %in% c("EGY", region6_list$Africa)) "Africa"
    else if (c %in% c(region6_list$Western, "TUR")) "Western"
    else if (c %in% ex_communist_europe) "Eastern Europe"
    else if (c %in% c(region6_list$`Latin America`)) "Latin America"
    else if (c %in% c(region6_list$Asia, region6_list$`Middle East`, central_asia)) "Asia"
    else if (is.na(k)) NA_character_
    else if (k == "Africa") "Africa"
    else if (k == "Americas") { if (c %in% c("USA", "CAN")) "Western" else "Latin America" }
    else if (k == "Europe") "Western" # remaining European countries are non ex-communist
    else if (k == "Oceania") { if (c %in% c("AUS", "NZL")) "Western" else "Asia" }
    else "Asia" })
}

#' Alternative region classifications, for robustness
#' @param code ISO3 codes.
#' @param classification One of "region6" (old_data.R, extended by rule), "un" (exact UN regional groups), "wb" (World Bank regions), "continent" (six continents:
#'   Africa, North America including Central America and the Caribbean, South America, Asia, Europe, Oceania), "continent5" (Americas together),
#'   "continent6old" (North America = USA and Canada; Latin America and the Caribbean).
#' @return Character vector of regions.
region_alt_of <- function(code, classification) {
  proxy <- c("NIR" = "GBR", "XXK" = "XKX", "XXN" = "ARM", "XXS" = "SOM", "XXY" = "CYP") # territories not in countrycode
  code_proxied <- ifelse(code %in% names(proxy), proxy[code], code)
  if (classification == "un") { # exact UN regional groups: Israel is in the Western European and Others group, Cyprus in the Asia-Pacific group
    r5 <- region5_of(code)
    return(ifelse(code == "ISR", "Western", ifelse(code %in% c("CYP", "XXY"), "Asia", r5)))
  }
  if (classification == "region6") {
    r5 <- region5_of(code)
    middle_east <- c(region6_list$`Middle East`, "ARE", "BHR", "OMN", "SYR")
    return(ifelse(code %in% middle_east, "Middle East", ifelse(code %in% central_asia, "Ex-Eastern Block", ifelse(r5 == "Eastern Europe", "Ex-Eastern Block", r5))))
  }
  destination <- c("wb" = "region", "continent" = "continent", "continent5" = "continent", "continent6old" = "continent")[classification]
  out <- suppressWarnings(countrycode(code_proxied, "iso3c", destination, warn = FALSE))
  out[code_proxied == "TWN"] <- if (classification == "wb") "East Asia & Pacific" else "Asia"
  out[code_proxied == "XKX"] <- if (classification == "wb") "Europe & Central Asia" else "Europe"
  americas <- !is.na(out) & out == "Americas"
  if (classification == "continent") { # six continents: North America (including Central America and the Caribbean) and South America
    intermediate <- suppressWarnings(countrycode(code_proxied[americas], "iso3c", "un.regionintermediate.name", warn = FALSE))
    out[americas] <- ifelse(!is.na(intermediate) & intermediate == "South America", "South America", "North America") }
  if (classification == "continent6old") out[americas] <- ifelse(code_proxied[americas] %in% c("USA", "CAN"), "North America", "Latin America") # six continents, old definition
  # "continent5": the five continents of countrycode (Africa, Americas, Asia, Europe, Oceania)
  return(out)
}


##### 1.2 GDP per capita and population #####
#' World Bank WDI indicator for all countries (frozen download, see cached_download)
#' @param indicator WDI code, e.g. "NY.GDP.PCAP.PP.KD".
#' @param source Optional World Bank database number (e.g. 12 for EdStats, which hosts the Barro-Lee data).
#' @param vintage Date of the frozen download.
#' @return Data frame with columns code, year, value.
get_wdi <- function(indicator, source = NULL, vintage = data_vintage) {
  file <- cached_download(paste0("https://api.worldbank.org/v2/country/all/indicator/", indicator, "?format=json&date=1960:2025&per_page=20000", if (!is.null(source)) paste0("&source=", source)), paste0("wdi_", indicator), vintage)
  raw <- fromJSON(file)[[2]]
  data.frame(code = raw$countryiso3code, year = as.integer(raw$date), value = raw$value) |> filter(code != "", !is.na(value))
}

#' IMF World Economic Outlook indicator from the IMF DataMapper API (frozen download, see cached_download)
#' @param indicator IMF code, e.g. "PPPPC" (GDP p.c. PPP, current international $) or "NGDPDPC" (GDP p.c., current $).
#' @return Data frame with columns code, year, value.
get_imf <- function(indicator) {
  file <- cached_download(paste0("https://www.imf.org/external/datamapper/api/v1/", indicator), paste0("imf_", indicator))
  raw <- fromJSON(file)$values[[indicator]]
  bind_rows(lapply(names(raw), function(c) data.frame(code = c, year = as.integer(names(raw[[c]])), value = as.numeric(unlist(raw[[c]]))))) |> filter(!is.na(value), year <= 2025)
}

#' Fill a WDI series: back-/forward-cast with the growth of a reference series, then IMF converted with the U.S. deflator, then closest year
#' @param main Data frame (code, year, value) of the target series (e.g. GDP p.c. PPP constant 2021 $).
#' @param growth Data frame of a series used for its growth rates (e.g. GDP p.c. constant 2015 $).
#' @param imf Data frame of the IMF series in current $ (converted to the constant $ of `main` via the U.S. ratio).
#' @param grid Data frame (code, year) of the observations needed.
#' @return grid with columns value, source ("wb", "growth", "imf", "nearest" or NA).
fill_series <- function(main, growth, imf, grid) {
  out <- grid |> left_join(main, by = c("code", "year")) |> mutate(source = ifelse(is.na(value), NA, "wb"))
  for (i in which(is.na(out$value))) { # (1) growth of reference series from the closest year with both series
    c <- out$code[i]; y <- out$year[i]
    anchors <- main$year[main$code == c]
    anchors <- anchors[anchors %in% growth$year[growth$code == c]]
    g_y <- growth$value[growth$code == c & growth$year == y]
    if (length(anchors) && length(g_y)) {
      a <- anchors[which.min(abs(anchors - y))]
      out$value[i] <- main$value[main$code == c & main$year == a] * g_y / growth$value[growth$code == c & growth$year == a]
      out$source[i] <- "growth"
  } }
  us_main <- fill_series_us(main, growth)
  for (i in which(is.na(out$value))) { # (2) IMF current $ converted to constant $ with the U.S. ratio main/IMF
    c <- out$code[i]; y <- out$year[i]
    v <- imf$value[imf$code == c & imf$year == y]; us_imf <- imf$value[imf$code == "USA" & imf$year == y]; us <- us_main$value[us_main$year == y]
    if (length(v) && length(us_imf) && length(us)) { out$value[i] <- v * us / us_imf; out$source[i] <- "imf" }
  }
  for (i in which(is.na(out$value))) { # (3) closest year available (at most 3 years apart), e.g. Montenegro 1996
    c <- out$code[i]; y <- out$year[i]; available <- main[main$code == c & abs(main$year - y) <= 3, ]
    if (nrow(available)) { out$value[i] <- available$value[which.min(abs(available$year - y))]; out$source[i] <- "nearest" }
  }
  return(out)
}

#' U.S. series of `main`, back-casted with the growth of `growth` (used to convert IMF current $ into constant $)
#' @inheritParams fill_series
#' @return Data frame (year, value) for the U.S.
fill_series_us <- function(main, growth) {
  us <- main |> filter(code == "USA"); first <- min(us$year)
  g <- growth |> filter(code == "USA")
  back <- g |> filter(year < first) |> mutate(value = us$value[us$year == first] * value / g$value[g$year == first])
  bind_rows(back, us) |> select(year, value)
}

gdp_ppp_wb <- get_wdi("NY.GDP.PCAP.PP.KD") # GDP p.c. PPP, constant 2021 international $ (1990-2025)
gdp_wb <- get_wdi("NY.GDP.PCAP.KD") # GDP p.c., constant 2015 US$ (1960-2025)
pop_wb <- get_wdi("SP.POP.TOTL")
imf_ppp <- get_imf("PPPPC") # GDP p.c. PPP, current international $
imf_gdp <- get_imf("NGDPDPC") # GDP p.c., current US$
imf_pop <- get_imf("LP") |> mutate(value = value * 1e6) # Population (millions)
gdp_proxy <- c("NIR" = "GBR", "XXK" = "XKX", "XXN" = "ARM", "XXS" = "SOM", "XXY" = "CYP") # Territories: GDP of the closest entity

#' Attach GDP p.c. (PPP and nominal), imputation flags, growth and population to country-year data
#' @param df Data frame with columns code and year.
#' @return df with gdp_ppp, gdp (nominal), gdp_ppp_na / gdp_na (NA when not original WB data), gdp_ppp17 (old vintage), growth, pop.
add_gdp <- function(df) {
  keys <- df |> distinct(code, year) |> mutate(code_gdp = ifelse(code %in% names(gdp_proxy), gdp_proxy[code], code))
  grid <- keys |> transmute(code = code_gdp, year) |> distinct()
  grid_growth <- grid |> mutate(year = year - 5) |> bind_rows(grid) |> distinct()
  ppp <- fill_series(gdp_ppp_wb, gdp_wb, imf_ppp, grid) |> rename(gdp_ppp = value, source_ppp = source)
  nominal <- fill_series(gdp_wb, gdp_ppp_wb, imf_gdp, grid_growth) |> rename(gdp = value, source_nominal = source)
  nominal_lag <- nominal |> transmute(code, year = year + 5, gdp_lag5 = gdp)
  pop <- grid |> left_join(pop_wb, by = c("code", "year")) |> left_join(imf_pop |> rename(value_imf = value), by = c("code", "year")) |> transmute(code, year, pop = ifelse(is.na(value), value_imf, value))
  gdp <- keys |> left_join(ppp, by = c("code_gdp" = "code", "year")) |> left_join(nominal, by = c("code_gdp" = "code", "year")) |>
    left_join(nominal_lag, by = c("code_gdp" = "code", "year")) |> left_join(pop, by = c("code_gdp" = "code", "year")) |>
    mutate(gdp_ppp_na = ifelse(source_ppp == "wb" & code == code_gdp, gdp_ppp, NA), gdp_na = ifelse(source_nominal == "wb" & code == code_gdp, gdp, NA),
           growth = (log(gdp) - log(gdp_lag5)) / 5, pop = ifelse(code == "NIR", 1.9e6, pop)) |> # NIR: ~1.9 million inhabitants (ONS)
    select(-code_gdp, -gdp_lag5)
  old <- read.csv(paste0(data_folder, "GDPpcPPP17.csv"), fileEncoding = "UTF-8-BOM") |> pivot_longer(matches("^X[0-9]{4}$"), names_to = "year", values_to = "gdp_ppp17") |>
    transmute(code = Country.Code, year = as.integer(sub("X", "", year)), gdp_ppp17 = as.numeric(gdp_ppp17))
  df |> left_join(gdp, by = c("code", "year")) |> left_join(old, by = c("code", "year"))
}


##### 1.3 WVS and EVS (Integrated Values Surveys) #####
mode_labels_trend <- c("1" = "CAPI", "2" = "PAPI", "3" = "Web", "4" = "Mail", "5" = "Phone", "6" = "Face-to-face", "7" = "Web") # WVS time-series coding
mode_labels_joint <- c("1" = "CAPI", "2" = "PAPI", "3" = "Web", "4" = "Mail", "5" = "Phone", "6" = "Web") # Joint EVS/WVS coding
wvs_trend <- readRDS(paste0(data_folder, "WVS.rds")) |>
  transmute(wave = as.integer(s002), year = as.integer(s020), code = unname(iso3_of_iso2[as.character(s009)]), weight = as.numeric(s018),
            happiness = as.numeric(a008), satisfaction = as.numeric(a170), god = as.numeric(f063), homosexuality = as.numeric(f118),
            freedom = as.numeric(a173), democracy = as.numeric(e235), study = "WVS", mode = unname(mode_labels_trend[as.character(as.numeric(mode))]), # as.numeric() drops the haven labels
            sex = as.numeric(x001), age = as.numeric(x003), marital = as.numeric(x007), education = as.numeric(x025r), habitat = as.numeric(x050c)) # x025r: 1 lower, 2 middle, 3 upper (tertiary); x050c: 1 urban, 2 peri-urban, 3 rural
# Joint EVS/WVS 2017-2022 (ZA7505 v5.0.0, 2024-06-24): adds the EVS 2017 wave (EVS 5) and WVS-7 surveys absent from the time series v3.0.
# Same question codes (A008, A170...). WVS surveys already in the time series are kept from the time series only; all EVS surveys are kept,
# including when the WVS surveyed the same country the same year (two distinct surveys).
joint <- haven::read_dta(paste0(data_folder, "EVS-WVS_ZA7505_v5-0-0.dta"), col_select = c(study, cntry_AN, year, mode, gwght, A008, A170, A173, E235, F063, F118, X001, X003, X007, X025R)) |>
  transmute(wave = 7L, year = as.integer(year), code = unname(iso3_of_iso2[as.character(cntry_AN)]), weight = as.numeric(gwght),
            happiness = as.numeric(A008), satisfaction = as.numeric(A170), god = as.numeric(F063), homosexuality = as.numeric(F118),
            freedom = as.numeric(A173), democracy = as.numeric(E235), study = as.character(haven::as_factor(study)), mode = unname(mode_labels_joint[as.character(as.numeric(mode))]),
            sex = as.numeric(X001), age = as.numeric(X003), marital = as.numeric(X007), education = as.numeric(X025R), habitat = NA_real_)
joint_new <- joint |> filter(study == "EVS" | !paste(code, year) %in% paste(wvs_trend$code, wvs_trend$year))
wvs <- bind_rows(wvs_trend, joint_new)
for (v in c("happiness", "satisfaction", "god", "homosexuality", "freedom", "democracy", "sex", "age", "marital", "education", "habitat")) wvs[[v]][wvs[[v]] < 0] <- NA # negative codes: DK, refusal, not asked
add_number("nEVSSurveys", nrow(joint_new |> filter(study == "EVS") |> distinct(code, year)), 0)
add_number("nNewWVSSurveys", nrow(joint_new |> filter(study == "WVS") |> distinct(code, year)), 0)
add_number("nEVSSameYearWVS", nrow(joint_new |> filter(study == "EVS") |> distinct(code, year) |> semi_join(wvs_trend |> distinct(code, year), by = c("code", "year"))), 0)

wellbeing_variables <- c("happy", "very_happy", "very_unhappy", "very_happy_minus_very_unhappy", "happiness_mean", "satisfied_mean", "satisfied",
                         "very_satisfied", "extremely_satisfied", "completely_satisfied", "unsatisfied", "dissatisfied", "happiness_layard") # 5 from happiness, 7 from life satisfaction (as for Gallup), 1 combined
negative_variables <- c("very_unhappy", "unsatisfied", "dissatisfied") # indicators of ill-being: the happiest country has the lowest value
satisfaction_variables <- c("satisfied", "very_satisfied", "extremely_satisfied", "completely_satisfied", "unsatisfied", "dissatisfied", "satisfied_mean")
wellbeing_names <- c("happy" = "Happy", "very_happy" = "Very Happy", "very_unhappy" = "Very Unhappy", "very_happy_minus_very_unhappy" = "V. Happy -- V. Unhappy",
                     "happiness_mean" = "Happiness (mean)", "satisfied_mean" = "Life satisfaction (mean)", "satisfied" = "Satisfied", "happiness_layard" = "Happy + Satisfied",
                     "very_satisfied" = "Very satisfied (8--10)", "extremely_satisfied" = "Extremely satisfied (9--10)", "completely_satisfied" = "Completely satisfied (10)",
                     "unsatisfied" = "Unsatisfied (1--4)", "dissatisfied" = "Dissatisfied (1--2)", "low_satisfaction" = "Below 60\\% of mean satisfaction")
#' Labels of the Gallup indicators (life evaluation: Cantril ladder, 0--10)
gallup_names <- c("satisfied_mean" = "Life evaluation (mean)", "satisfied" = "Life evaluation 6--10", "very_satisfied" = "Life evaluation 8--10", "extremely_satisfied" = "Life evaluation 9--10",
                  "completely_satisfied" = "Life evaluation 10", "unsatisfied" = "Life evaluation 0--4", "dissatisfied" = "Life evaluation 0--2")

wvs_cy <- wvs |> group_by(code, year, wave, study) |> summarise( # one observation per survey (EVS and WVS surveys of the same country-year are both kept)
  n = n(),
  happy = wmean(happiness <= 2, weight), very_happy = wmean(happiness == 1, weight), very_unhappy = wmean(happiness == 4, weight),
  happiness_mean = wmean(3 - 2 * (happiness - 1), weight), # 1->3, 2->1, 3->-1, 4->-3
  satisfied_mean = wmean(satisfaction, weight), satisfied = wmean(satisfaction >= 6, weight),
  satisfied_mean_unweighted = mean(satisfaction, na.rm = TRUE), # robustness: Gallup distributions are unweighted (Section 3.5)
  very_satisfied = wmean(satisfaction >= 8, weight), extremely_satisfied = wmean(satisfaction >= 9, weight), completely_satisfied = wmean(satisfaction == 10, weight),
  unsatisfied = wmean(satisfaction <= 4, weight), dissatisfied = wmean(satisfaction <= 2, weight),
  low_satisfaction = wmean(satisfaction < 0.6 * wmean(satisfaction, weight), weight),
  nonresponse_happiness = mean(is.na(happiness)), nonresponse_satisfaction = mean(is.na(satisfaction)),
  god = wmean(god, weight), homosexuality = wmean(homosexuality, weight), freedom = wmean(freedom, weight), democracy = wmean(democracy, weight)) |>
  ungroup() |>
  mutate(very_happy_minus_very_unhappy = very_happy - very_unhappy, # NB: old_data.R used weighted counts instead of shares
         happiness_layard = (happy + satisfied) / 2, source = study, non_pandemic = !year %in% 2020:2021) |>
  mutate(across(c(god, homosexuality, freedom, democracy), ~ ifelse(is.nan(.x), NA, .x)))
wvs_cy <- add_gdp(wvs_cy) |> mutate(region = region5_of(code), country = country_of_iso3[code])
wvs_cy <- wvs_cy |> group_by(code) |> mutate(last_year = max(year)) |> ungroup()

# Same question, different samples: countries surveyed by both the EVS and the WVS in 2017-2023 (closest surveys)
evs_vs_wvs <- inner_join(wvs_cy |> filter(source == "EVS") |> select(code, year_evs = year, evs = satisfied_mean),
                         wvs_cy |> filter(source == "WVS", wave == 7) |> select(code, year_wvs = year, wvs = satisfied_mean), by = "code") |>
  mutate(difference = wvs - evs, years_apart = abs(year_wvs - year_evs))
print(evs_vs_wvs)
add_number("nEVSvsWVS", nrow(evs_vs_wvs), 0)
add_number("meanAbsDiffEVSWVS", mean(abs(evs_vs_wvs$difference)), 2)
add_number("maxAbsDiffEVSWVS", max(abs(evs_vs_wvs$difference)), 2)


##### 1.4 Gallup #####
gallup_raw <- read_excel(paste0(data_folder, "gallup.xlsx"), col_names = FALSE, skip = 10, .name_repair = "minimal")
names(gallup_raw) <- c("wave", "na", "country", paste0("s", 0:10), "s_dk", "s_refused", "n_total")
gallup_raw <- gallup_raw[seq_len(which(gallup_raw$wave == "Total")[1] - 1), ] |> # drop the final "all waves" block
  fill(wave) |> filter(!is.na(country)) |> mutate(across(c(wave, starts_with("s"), n_total), ~ as.numeric(.x))) |>
  mutate(across(starts_with("s"), ~ ifelse(is.na(.x), 0, .x)), year = floor(wave) + 2005) # Wave 1 = 2005/06 (cf. TODO.md: old_data.R used + 2000)
gallup_custom_codes <- c("Kosovo" = "XKX", "Somaliland region" = "XXS", "Northern Cyprus" = "XXY", "Nagorno-Karabakh Region" = "XXN", "Taiwan Province of China" = "TWN")
gallup_raw$code <- ifelse(gallup_raw$country %in% names(gallup_custom_codes), gallup_custom_codes[gallup_raw$country], suppressWarnings(countrycode(gallup_raw$country, "country.name", "iso3c", warn = FALSE)))
if (any(is.na(gallup_raw$code))) warning("Unmatched Gallup countries: ", paste(unique(gallup_raw$country[is.na(gallup_raw$code)]), collapse = ", "))

#' Satisfaction indicators from a distribution of answers (counts or weights) on a 0-10 or 1-10 scale
#' @param counts Matrix with one row per unit and one column per answer.
#' @param values Answer values of the columns (0:10 or 1:10).
#' @return Data frame of indicators (shares and mean).
satisfaction_indicators <- function(counts, values) {
  share <- function(sel) rowSums(counts[, values %in% sel, drop = FALSE]) / rowSums(counts)
  data.frame(satisfied_mean = as.vector(counts %*% values) / rowSums(counts), satisfied = share(6:10), very_satisfied = share(8:10),
             extremely_satisfied = share(9:10), completely_satisfied = share(10), unsatisfied = share(0:4), dissatisfied = share(0:2))
}
gallup_counts <- gallup_raw |> group_by(code, year) |> summarise(across(c(paste0("s", 0:10), s_dk, s_refused), sum)) |> ungroup()
gallup_cy <- bind_cols(gallup_counts |> select(code, year), satisfaction_indicators(as.matrix(gallup_counts[, paste0("s", 0:10)]), 0:10)) |>
  mutate(n = rowSums(gallup_counts[, c(paste0("s", 0:10), "s_dk", "s_refused")]), nonresponse_satisfaction = (gallup_counts$s_dk + gallup_counts$s_refused) / n,
         wave = year, source = "Gallup", non_pandemic = !year %in% 2020:2021) |>
  add_gdp() |> mutate(region = region5_of(code), country = country_of_iso3[code])
gallup_cy <- gallup_cy |> group_by(code) |> mutate(last_year = max(year)) |> ungroup()

# World Happiness Report: 3-year average of the ladder (year t = average over t-2..t), Gallup weights.
whr <- read_excel(paste0(data_folder, "WHR26_Data_Figure_2.1.xlsx")) |> transmute(year = Year, country = `Country name`, satisfied_mean = `Life evaluation (3-year average)`) |> filter(!is.na(satisfied_mean))
whr_custom_codes <- c("Kosovo" = "XKX", "Somaliland region" = "XXS", "Taiwan Province of China" = "TWN", "Hong Kong SAR of China" = "HKG", "Somaliland Region" = "XXS", "State of Palestine" = "PSE", "Türkiye" = "TUR")
whr$code <- ifelse(whr$country %in% names(whr_custom_codes), whr_custom_codes[whr$country], suppressWarnings(countrycode(whr$country, "country.name", "iso3c", warn = FALSE)))
if (any(is.na(whr$code))) warning("Unmatched WHR countries: ", paste(unique(whr$country[is.na(whr$code)]), collapse = ", "))
whr <- whr |> filter(!is.na(code)) |> mutate(wave = year, source = "WHR") |> select(-country) |> add_gdp() |> mutate(region = region5_of(code), country = country_of_iso3[code])

# Check: 3-year averages of gallup.xlsx (unweighted counts) vs. WHR (weighted), to validate the wave -> year mapping and gauge the weighting.
gallup_3y <- gallup_cy |> arrange(code, year) |> group_by(code) |> mutate(avg3 = (satisfied_mean + lag(satisfied_mean) + lag(satisfied_mean, 2)) / 3, consecutive = year - lag(year, 2) == 2) |> ungroup() |> filter(consecutive)
check_mapping <- sapply(-5:2, function(shift) { m <- inner_join(gallup_3y |> mutate(year = year + shift), whr, by = c("code", "year")); cor(m$avg3, m$satisfied_mean.y) })
names(check_mapping) <- paste0("shift_", -5:2)
print(round(check_mapping, 3)) # max at shift 0 validates year = wave + 2005
add_number("corGallupWHR", check_mapping["shift_0"], 3)
add_number("corGallupWHRoldMapping", check_mapping["shift_-5"], 2) # correlation with the mapping of old_data.R (year = wave + 2000)
add_number("nGallupCountryYears", nrow(gallup_cy), 0)
add_number("nGallupCountries", length(unique(gallup_cy$code)), 0)
add_number("nWVSCountryYears", nrow(wvs_cy), 0)
add_number("nWVSCountries", length(unique(wvs_cy$code)), 0)
add_number("nWVSRespondents", nrow(wvs), 0)


##### 1.5 Fabre (2025) #####
fabre <- read.csv(paste0(data_folder, "Fabre2025.csv")) |>
  transmute(code = countrycode(country, "iso2c", "iso3c"), variant = variant_well_being, wording = variant_well_being_wording,
            ladder = as.numeric(wording == "Gallup"), scale_1_10 = as.numeric(variant_well_being_scale == "1"), well_being,
            well_being_0_10 = ifelse(scale_1_10 == 1, (well_being - 1) * 10 / 9, well_being), # linear stretch of 1-10 answers to 0-10
            weight_pooled = weight, income_quartile = as.numeric(sub("Q", "", income_quartile)), income_decile = as.numeric(sub("d", "", income_decile)),
            man, age = age_factor, education, urbanity) |>
  group_by(code) |> mutate(weight = weight_pooled / mean(weight_pooled)) |> ungroup() # weights normalized to mean 1 within country
fabre_countries <- sort(unique(fabre$code))
add_number("nFabre", nrow(fabre), 0)
add_number("nFabreCountries", length(fabre_countries), 0)


##### 2.1 Region vs. income: estimation functions #####
income_variables <- c("log_gdp_ppp", "log_gdp", "group_gdp_ppp", "cluster5_gdp_ppp", "cluster6_gdp_ppp", "cluster7_gdp_ppp", "cluster7_gdp")
income_names <- c("log_gdp_ppp" = "log GDP p.c. PPP", "log_gdp" = "log GDP p.c. nominal", "group_gdp_ppp" = "Sextile PPP", "cluster5_gdp_ppp" = "Cluster k=5 PPP",
                  "cluster6_gdp_ppp" = "Cluster k=6 PPP", "cluster7_gdp_ppp" = "Cluster k=7 PPP", "cluster7_gdp" = "Cluster k=7 nominal")

#' One-dimensional k-means clusters, labelled by increasing center (deterministic: fixed seed, 50 starts)
#' @param x Numeric vector (no NA).
#' @param k Number of clusters.
#' @return Character vector of cluster labels ("1" = poorest cluster).
kmeans_sorted <- function(x, k) {
  set.seed(k)
  fit <- kmeans(x, centers = k, nstart = 50)
  as.character(rank(fit$centers)[fit$cluster])
}

#' Create income variables within a sample: log GDP, sextiles and k-means clusters of log GDP (PPP and nominal)
#' @param df Country-year data frame with gdp_ppp and gdp.
#' @return df with log_*, group_* and cluster*_* variables.
make_income_vars <- function(df) {
  for (v in c("gdp_ppp", "gdp")) {
    ok <- !is.na(df[[v]])
    df[[paste0("log_", v)]] <- log10(df[[v]])
    df[[paste0("group_", v)]] <- NA_character_
    df[[paste0("group_", v)]][ok] <- as.character(cut(rank(df[[v]][ok]), breaks = 6, labels = FALSE))
    for (k in 5:7) { df[[paste0("cluster", k, "_", v)]] <- NA_character_; df[[paste0("cluster", k, "_", v)]][ok] <- kmeans_sorted(log10(df[[v]][ok]), k) }
  }
  return(df)
}

#' Weighted R² of a linear model defined by its design matrix
#' @param y Outcome. @param X Design matrix. @param w Weights.
#' @return R² (weighted).
r2_of <- function(y, X, w) { fit <- lm.wfit(X, y, w); 1 - sum(w * fit$residuals^2) / sum(w * (y - wmean(y, w))^2) }

#' Leave-one-country-out cross-validated R²
#'
#' For each country, the model is fitted on the other countries and used to predict all observations of that
#' country. When a category (e.g. an income cluster) is absent from the training sample, the prediction is the
#' training mean. CV R² = 1 - SSE_out-of-sample / SST.
#' @param y Outcome. @param X Design matrix. @param w Weights. @param country Country codes.
#' @return Cross-validated R².
loco_r2 <- function(y, X, w, country) {
  prediction <- rep(NA_real_, length(y))
  for (c in unique(country)) {
    test <- country == c; train <- !test
    fit <- lm.wfit(X[train, , drop = FALSE], y[train], w[train])
    beta <- fit$coefficients; beta[is.na(beta)] <- 0
    unseen <- colSums(abs(X[train, , drop = FALSE])) == 0
    prediction[test] <- X[test, , drop = FALSE] %*% beta
    prediction[test & rowSums(abs(X[, unseen, drop = FALSE])) > 0] <- wmean(y[train], w[train])
  }
  1 - sum(w * (y - prediction)^2) / sum(w * (y - wmean(y, w))^2)
}

#' Variance explained by income vs. region for one outcome and one income variable
#'
#' Fits y ~ income, y ~ region and y ~ income + region. The LMG (Shapley) share of the joint R² attributed to
#' income is [R²_income + (R²_both - R²_region)] / 2, divided by R²_both (Lindeman, Merenda & Gold 1980).
#' @param df Data frame. @param y Outcome name. @param income Income variable name. @param region Region variable name.
#' @param weights Optional name of the weight variable. @param cv If TRUE, computes leave-one-country-out R².
#' @return One-row data frame of statistics.
income_vs_region <- function(df, y, income, region = "region", weights = NULL, cv = TRUE) {
  d <- df[complete.cases(df[, c(y, income, region)]), ]
  w <- if (is.null(weights)) rep(1, nrow(d)) else d[[weights]] / mean(d[[weights]])
  X_income <- model.matrix(as.formula(paste("~", income)), d)
  X_region <- model.matrix(as.formula(paste("~ factor(", region, ")")), d)
  X_both <- cbind(X_income, X_region[, -1, drop = FALSE])
  r2 <- sapply(list(X_income, X_region, X_both), function(X) r2_of(d[[y]], X, w))
  p <- c(ncol(X_income), ncol(X_region), ncol(X_both)) - 1; n <- nrow(d)
  adj <- 1 - (1 - r2) * (n - 1) / (n - p - 1)
  cv_r2 <- if (cv) sapply(list(X_income, X_region, X_both), function(X) loco_r2(d[[y]], X, w, d$code)) else rep(NA, 3)
  lmg_income <- (r2[1] + r2[3] - r2[2]) / 2
  lmg_income_adj <- (adj[1] + adj[3] - adj[2]) / 2
  data.frame(indicator = y, income = income, region_var = region, n = n, n_countries = length(unique(d$code)),
             r2_income = r2[1], r2_region = r2[2], r2_both = r2[3], adj_r2_income = adj[1], adj_r2_region = adj[2], adj_r2_both = adj[3],
             cv_r2_income = cv_r2[1], cv_r2_region = cv_r2[2], cv_r2_both = cv_r2[3],
             lmg_income = lmg_income, lmg_region = r2[3] - lmg_income, share_income = lmg_income / r2[3], share_income_adj = lmg_income_adj / adj[3])
}

#' Run income_vs_region for all indicators x income variables of a specification
#' @param spec List with elements data, indicators, and optionally weights, region, cv, name.
#' @return Data frame of results.
run_spec <- function(spec) {
  df <- make_income_vars(spec$data)
  region <- if (is.null(spec$region)) "region" else spec$region
  grid <- expand.grid(indicator = spec$indicators, income = income_variables, stringsAsFactors = FALSE)
  out <- bind_rows(lapply(seq_len(nrow(grid)), function(i) income_vs_region(df, grid$indicator[i], grid$income[i], region, spec$weights, cv = !isFALSE(spec$cv))))
  out$spec <- spec$name
  return(out)
}


##### 2.2 Region vs. income: specifications #####
wvs_indicators <- c(wellbeing_variables, "low_satisfaction")
wvs_main <- wvs_cy |> filter(!is.na(gdp_ppp), !is.na(gdp))
add_region_alternatives <- function(df) df |> mutate(region_un = region_alt_of(code, "un"), region6 = region_alt_of(code, "region6"), region_wb = region_alt_of(code, "wb"), region_continent = region_alt_of(code, "continent"),
                                                     region_continent5 = region_alt_of(code, "continent5"), region_continent6old = region_alt_of(code, "continent6old"))
wvs_main <- add_region_alternatives(wvs_main)
gallup_main <- gallup_cy |> filter(!is.na(gdp_ppp), !is.na(gdp), !is.na(region)) |> add_region_alternatives()
whr_main <- whr |> filter(!is.na(gdp_ppp), !is.na(gdp), !is.na(region))

specs <- list(
  list(name = "wvs", data = wvs_main, indicators = wvs_indicators),
  list(name = "wvs_waves12", data = wvs_main |> filter(wave %in% 1:2), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave3", data = wvs_main |> filter(wave == 3), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave4", data = wvs_main |> filter(wave == 4), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave5", data = wvs_main |> filter(wave == 5), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave6", data = wvs_main |> filter(wave == 6), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave7", data = wvs_main |> filter(wave == 7), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_wave7_no_pandemic", data = wvs_main |> filter(wave == 7, non_pandemic), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_weighted", data = wvs_main, indicators = wellbeing_variables, weights = "pop", cv = FALSE),
  list(name = "wvs_last", data = wvs_main |> filter(year == last_year), indicators = wellbeing_variables),
  list(name = "wvs_no_imputation", data = wvs_main |> mutate(gdp_ppp = gdp_ppp_na, gdp = gdp_na) |> filter(!is.na(gdp_ppp), !is.na(gdp)), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_gdp_2017_vintage", data = wvs_main |> mutate(gdp_ppp = gdp_ppp17), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_only", data = wvs_main |> filter(source == "WVS"), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_no_latam_ee", data = wvs_main |> filter(!region %in% c("Latin America", "Eastern Europe")), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_no_latam", data = wvs_main |> filter(region != "Latin America"), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_no_ee", data = wvs_main |> filter(region != "Eastern Europe"), indicators = wellbeing_variables, cv = FALSE),
  list(name = "wvs_region6", data = wvs_main, indicators = wellbeing_variables, region = "region6", cv = FALSE),
  list(name = "wvs_region_wb", data = wvs_main, indicators = wellbeing_variables, region = "region_wb", cv = FALSE),
  list(name = "wvs_region_continent", data = wvs_main, indicators = wellbeing_variables, region = "region_continent", cv = FALSE),
  list(name = "wvs_region_continent5", data = wvs_main, indicators = wellbeing_variables, region = "region_continent5", cv = FALSE), # alternative definitions of continents
  list(name = "wvs_region_continent6old", data = wvs_main, indicators = wellbeing_variables, region = "region_continent6old", cv = FALSE),
  list(name = "wvs_region_un", data = wvs_main, indicators = wellbeing_variables, region = "region_un", cv = FALSE),
  list(name = "gallup", data = gallup_main, indicators = satisfaction_variables),
  list(name = "gallup_last", data = gallup_main |> filter(year == last_year), indicators = satisfaction_variables),
  list(name = "gallup_wvs_countries", data = gallup_main |> filter(year == last_year, code %in% wvs_main$code), indicators = satisfaction_variables, cv = FALSE),
  list(name = "gallup_region6", data = gallup_main |> filter(year == last_year), indicators = satisfaction_variables, region = "region6", cv = FALSE),
  list(name = "gallup_region_wb", data = gallup_main |> filter(year == last_year), indicators = satisfaction_variables, region = "region_wb", cv = FALSE),
  list(name = "whr_2025", data = whr_main |> filter(year == 2025), indicators = "satisfied_mean"),
  list(name = "wvs_satisfaction", data = wvs_main, indicators = satisfaction_variables, cv = FALSE))
spec_names <- c("wvs" = "WVS, all waves", "wvs_waves12" = "WVS, waves 1--2 (1981--91)", "wvs_wave3" = "WVS, wave 3 (1995--99)", "wvs_wave4" = "WVS, wave 4 (1999--2004)",
                "wvs_wave5" = "WVS, wave 5 (2004--09)", "wvs_wave6" = "WVS, wave 6 (2010--16)", "wvs_wave7" = "WVS, wave 7 (2017--23)", "wvs_wave7_no_pandemic" = "WVS, wave 7 w/o 2020--21",
                "wvs_weighted" = "WVS, population-weighted", "wvs_last" = "WVS, last obs. per country", "wvs_no_imputation" = "WVS, no GDP imputation",
                "wvs_gdp_2017_vintage" = "WVS, GDP PPP 2017 \\$ (old)", "wvs_only" = "WVS, without EVS surveys", "wvs_no_latam_ee" = "WVS, w/o Latin Am. \\& E. Europe", "wvs_no_latam" = "WVS, w/o Latin America", "wvs_no_ee" = "WVS, w/o Eastern Europe", "wvs_region6" = "WVS, 6 regions",
                "wvs_region_wb" = "WVS, World Bank regions (7)", "wvs_region_continent" = "WVS, continents (6)", "wvs_region_continent5" = "WVS, continents (5)", "wvs_region_continent6old" = "WVS, continents (6, old def.)", "wvs_region_un" = "WVS, exact UN regional groups",
                "gallup" = "Gallup, all years (2006--23)", "gallup_last" = "Gallup, last obs. per country", "gallup_wvs_countries" = "Gallup, last obs., WVS countries",
                "gallup_region6" = "Gallup, last obs., 6 regions", "gallup_region_wb" = "Gallup, last obs., WB regions", "whr_2025" = "WHR, 2023--25 average", "wvs_satisfaction" = "WVS, satisfaction indicators")

results <- bind_rows(lapply(specs, run_spec))
write.csv(results, paste0(tables_folder, "region_vs_income_all_results.csv"), row.names = FALSE)

# Main tables: WVS pooled (R² of income alone; share of explained variance due to income), and robustness summary.
main_results <- results |> filter(spec == "wvs", indicator %in% wellbeing_variables)
best_income <- main_results |> group_by(income) |> summarise(r2 = mean(r2_income)) |> slice_max(r2) |> pull(income)

#' Table indicators x income variables of a statistic, with a Region column, mean and max rows
#' @param res Results (one spec). @param stat Statistic column (e.g. "r2_income"). @param region_stat Optional statistic for the Region column. @param names Labels of the indicators.
#' @return Data frame ready for write_latex_table.
table_indicator_income <- function(res, stat, region_stat = NULL, indicators = wellbeing_variables, names = wellbeing_names) {
  wide <- res |> select(indicator, income, value = all_of(stat)) |> pivot_wider(names_from = income, values_from = value)
  wide <- wide[match(indicators, wide$indicator), c("indicator", income_variables)]
  if (!is.null(region_stat)) wide$region <- res[[region_stat]][match(wide$indicator, res$indicator)]
  numeric <- wide[, -1]
  out <- rbind(wide, data.frame(indicator = "Mean", t(colMeans(numeric))), data.frame(indicator = "Max", t(apply(numeric, 2, max))))
  out$indicator <- ifelse(out$indicator %in% names(names), names[out$indicator], out$indicator)
  return(out)
}
income_header <- "Well-being indicator & \\multicolumn{2}{c}{log GDP p.c.} & Sextile & \\multicolumn{4}{c}{Income cluster} \\\\ & PPP & nominal & PPP & $k$=5 PPP & $k$=6 PPP & $k$=7 PPP & $k$=7 nominal"
#' Logical matrix flagging numeric cells above a threshold (for bold printing)
#' @param df Data frame. @param threshold Threshold. @param rows Rows to consider (default: all).
#' @return Logical matrix with the dimensions of df.
bold_above <- function(df, threshold = 0.5, rows = seq_len(nrow(df))) { m <- sapply(df, function(x) if (is.numeric(x)) x > threshold else rep(FALSE, length(x))); m[-rows, ] <- FALSE; m }
#' Logical matrix flagging, in each row, the maximum among some columns (for bold printing)
#' @param df Data frame. @param cols Names of the columns compared.
#' @return Logical matrix with the dimensions of df.
bold_row_max <- function(df, cols) { m <- matrix(FALSE, nrow(df), ncol(df)); idx <- match(cols, names(df)); for (i in seq_len(nrow(df))) { v <- unlist(df[i, cols]); m[i, idx[which.max(v)]] <- TRUE }; m }
tab_r2 <- table_indicator_income(main_results, "r2_income", "r2_region")
write_latex_table(tab_r2, "r2_income.tex", header = paste(income_header, "& Region"), midrule_before = length(wellbeing_variables) + 1, align = "lcccccccc",
                  bold = bold_row_max(tab_r2, names(tab_r2)[-1])) # highest R² of each row in bold
tab_share <- table_indicator_income(main_results, "share_income")
write_latex_table(tab_share, "share_income.tex", bold = bold_above(tab_share, rows = seq_along(wellbeing_variables)), header = income_header, midrule_before = length(wellbeing_variables) + 1)
gallup_last_results <- results |> filter(spec == "gallup_last")
tab_share_gallup <- table_indicator_income(gallup_last_results, "share_income", indicators = satisfaction_variables, names = gallup_names)
write_latex_table(tab_share_gallup, "share_income_gallup.tex", bold = bold_above(tab_share_gallup, rows = seq_along(satisfaction_variables)), header = income_header, midrule_before = length(satisfaction_variables) + 1)
write_latex_table(table_indicator_income(gallup_last_results, "r2_income", "r2_region", indicators = satisfaction_variables, names = gallup_names), "r2_income_gallup.tex", header = paste(income_header, "& Region"), midrule_before = length(satisfaction_variables) + 1, align = "lcccccccc")

robustness <- results |> filter(spec != "wvs_satisfaction", indicator != "low_satisfaction") |> group_by(spec) |>
  summarise(n = max(n), n_countries = max(n_countries), r2_income_ppp = mean(r2_income[income == "log_gdp_ppp"]), r2_income_best = mean(r2_income[income == best_income]),
            r2_region = mean(r2_region[income == "log_gdp_ppp"]), share_ppp = mean(share_income[income == "log_gdp_ppp"]), share_best = mean(share_income[income == best_income]),
            share_adj = mean(share_income_adj), region_better = mean(share_income < 0.5)) |>
  mutate(order = match(spec, names(spec_names))) |> arrange(order) |> select(-order)
write.csv(robustness, paste0(tables_folder, "robustness.csv"), row.names = FALSE)

# Excel version of Table 1 (R² of income alone), with the R² of each region classification in additional columns
region_specs <- c("Region: 5 UN groups (main)" = "wvs", "Region: exact UN groups" = "wvs_region_un", "Region: 6 regions" = "wvs_region6", "Region: World Bank (7)" = "wvs_region_wb",
                  "Region: continents (6)" = "wvs_region_continent")
r2_excel <- data.frame(indicator = gsub("--", "-", gsub("\\\\", "", wellbeing_names[wellbeing_variables])),
                       tab_r2[seq_along(wellbeing_variables), income_variables],
                       sapply(region_specs, function(sp) sapply(wellbeing_variables, function(i) results$r2_region[results$spec == sp & results$indicator == i & results$income == "log_gdp_ppp"])), check.names = FALSE)
names(r2_excel)[2:(1 + length(income_variables))] <- paste("Income:", income_names[income_variables])
r2_excel <- rbind(r2_excel, data.frame(indicator = "Mean", t(colMeans(r2_excel[, -1])), check.names = FALSE), data.frame(indicator = "Max", t(apply(r2_excel[, -1], 2, max)), check.names = FALSE))
openxlsx::write.xlsx(r2_excel, paste0(tables_folder, "r2_income_all_regions.xlsx"), overwrite = TRUE)
# Where does the region advantage come from? Region classifications and exclusion of Latin America / Eastern Europe (main text table)
classification_specs <- c("wvs" = "5 UN regional groups (main)", "wvs_region_un" = "Exact UN regional groups", "wvs_region6" = "6 regions (Middle East separate)",
                          "wvs_region_wb" = "World Bank regions", "wvs_region_continent" = "Continents",
                          "wvs_no_latam" = "Main, w/o Latin America", "wvs_no_ee" = "Main, w/o Eastern Europe", "wvs_no_latam_ee" = "Main, w/o both")
n_groups <- c(sapply(c(wvs = "region", wvs_region_un = "region_un", wvs_region6 = "region6", wvs_region_wb = "region_wb", wvs_region_continent = "region_continent"), function(r) length(unique(na.omit(wvs_main[[r]])))),
              wvs_no_latam = 4, wvs_no_ee = 4, wvs_no_latam_ee = 3)
classification_table <- robustness |> filter(spec %in% names(classification_specs)) |> mutate(order = match(spec, names(classification_specs))) |> arrange(order) |>
  transmute(classification = classification_specs[spec], groups = as.character(n_groups[spec]), n = as.character(n), r2_income_ppp, r2_region, share_ppp, region_better)
classification_bold <- matrix(FALSE, nrow(classification_table), ncol(classification_table)); classification_bold[, ncol(classification_table)] <- classification_table$region_better > 0.5
write_latex_table(classification_table, "region_classifications.tex", bold = classification_bold, align = "lcccccc", midrule_before = 6,
                  header = "Region classification & Groups & Obs. & $R^2$ income & $R^2$ region & Share due to income & Region better \\\\ & & & (log PPP) & & (log PPP) & (share of cases)")
add_number("shareRegionBetterNoLatam", robustness$region_better[robustness$spec == "wvs_no_latam"], 2, percent = TRUE)
add_number("shareRegionBetterNoEE", robustness$region_better[robustness$spec == "wvs_no_ee"], 2, percent = TRUE)
add_number("shareRegionBetterSixRegions", robustness$region_better[robustness$spec == "wvs_region6"], 2, percent = TRUE)
add_number("shareRegionBetterUN", robustness$region_better[robustness$spec == "wvs_region_un"], 2, percent = TRUE)
robustness_tex <- robustness |> filter(!spec %in% c(setdiff(names(classification_specs), "wvs"), "wvs_region_continent5", "wvs_region_continent6old")) # these rows are in the main-text table region_classifications.tex
robustness_bold <- matrix(FALSE, nrow(robustness_tex), ncol(robustness_tex)); robustness_bold[, which(names(robustness_tex) == "region_better")] <- robustness_tex$region_better > 0.5
write_latex_table(robustness_tex |> mutate(spec = spec_names[spec], n = as.character(n), n_countries = as.character(n_countries)), "robustness.tex", bold = robustness_bold,
                  header = "Specification & Obs. & Countries & \\multicolumn{2}{c}{$R^2$ income} & $R^2$ region & \\multicolumn{3}{c}{Share of explained variance due to income} & Region better \\\\ & & & log PPP & best & & log PPP & best & adj. $R^2$ & (share of cases)",
                  midrule_before = which(grepl("^gallup", robustness_tex$spec))[1], align = "lccccccccc")

# Out-of-sample predictive capacity (leave-one-country-out R²).
cv_table <- results |> filter(spec %in% c("wvs", "wvs_last", "gallup", "gallup_last", "whr_2025"), income %in% c("log_gdp_ppp", best_income),
                              indicator %in% c(wellbeing_variables, "satisfied_mean", "satisfied", "unsatisfied")) |>
  filter(!(spec %in% c("gallup", "gallup_last") & !indicator %in% c("satisfied_mean", "satisfied", "unsatisfied"))) |>
  group_by(spec, indicator) |> summarise(n = first(n), cv_income_ppp = cv_r2_income[income == "log_gdp_ppp"], cv_income_best = cv_r2_income[income == best_income],
                                         cv_region = first(cv_r2_region), cv_both = cv_r2_both[income == "log_gdp_ppp"]) |> ungroup() |>
  mutate(order_spec = match(spec, c("wvs", "wvs_last", "gallup", "gallup_last", "whr_2025")), order_ind = match(indicator, c(wellbeing_variables, "unsatisfied"))) |> arrange(order_spec, order_ind)
write.csv(cv_table, paste0(tables_folder, "cross_validated_r2.csv"), row.names = FALSE)
cv_latex <- cv_table |> transmute(data = spec_names[spec], indicator = wellbeing_names[indicator], n = as.character(n), cv_income_ppp, cv_income_best, cv_region, cv_both)
write_latex_table(cv_latex, "cross_validated_r2.tex", bold = bold_row_max(cv_latex, c("cv_income_ppp", "cv_income_best", "cv_region")),
                  header = "Data & Indicator & Obs. & log GDP PPP & Best income variable & Region & log GDP PPP + Region", align = "llccccc",
                  midrule_before = which(!duplicated(cv_table$spec))[-1])

# Numbers for the text
wvs_like <- results |> filter(grepl("^wvs", spec), !spec %in% c("wvs_satisfaction", "wvs_no_latam_ee", "wvs_no_latam", "wvs_no_ee", "wvs_region_continent5", "wvs_region_continent6old"), indicator != "low_satisfaction") # robustness specifications (the exclusions of regions are analyzed separately)
add_number("bestIncome", income_names[best_income])
add_number("shareRegionBetterWVS", mean(wvs_like$share_income < 0.5), 2, percent = TRUE)
add_number("shareRegionBetterWVSbest", mean(wvs_like$share_income[wvs_like$income == best_income] < 0.5), 2, percent = TRUE)
add_number("nSpecsWVS", nrow(wvs_like), 0)
add_number("meanShareIncomeBest", mean(main_results$share_income[main_results$income == best_income]), 2, percent = TRUE)
add_number("meanRtwoIncomeBest", mean(main_results$r2_income[main_results$income == best_income]), 2, percent = TRUE)
add_number("nWVSIndicators", length(wellbeing_variables), 0)
add_number("meanRtwoIncomePPP", mean(main_results$r2_income[main_results$income == "log_gdp_ppp"]), 2, percent = TRUE)
add_number("meanRtwoRegion", mean(main_results$r2_region[main_results$income == "log_gdp_ppp"]), 2, percent = TRUE)
add_number("RtwoSatisfiedMeanPPP", main_results$r2_income[main_results$income == "log_gdp_ppp" & main_results$indicator == "satisfied_mean"], 2, percent = TRUE)
add_number("RtwoHappinessMeanPPP", main_results$r2_income[main_results$income == "log_gdp_ppp" & main_results$indicator == "happiness_mean"], 2, percent = TRUE)
add_number("RtwoVeryHappyPPP", main_results$r2_income[main_results$income == "log_gdp_ppp" & main_results$indicator == "very_happy"], 2, percent = TRUE)
add_number("shareRegionBetterGallup", mean(results$share_income[grepl("^gallup", results$spec)] < 0.5), 2, percent = TRUE)
add_number("shareIncomeGallupMean", results$share_income[results$spec == "gallup_last" & results$income == "log_gdp_ppp" & results$indicator == "satisfied_mean"], 2, percent = TRUE)
add_number("RtwoGallupMeanPPP", results$r2_income[results$spec == "gallup_last" & results$income == "log_gdp_ppp" & results$indicator == "satisfied_mean"], 2, percent = TRUE)
add_number("RtwoGallupRegion", results$r2_region[results$spec == "gallup_last" & results$income == "log_gdp_ppp" & results$indicator == "satisfied_mean"], 2, percent = TRUE)
# Averages over the seven indicators built from the 0-10 (Gallup) or 1-10 (WVS) answer distribution, for a like-for-like comparison of the two datasets
mean_over <- function(sp, stat) mean(results[[stat]][results$spec == sp & results$income == "log_gdp_ppp"])
add_number("meanRtwoIncomeGallup", mean_over("gallup_last", "r2_income"), 2, percent = TRUE); add_number("meanRtwoRegionGallup", mean_over("gallup_last", "r2_region"), 2, percent = TRUE)
add_number("meanRtwoIncomeWVSSat", mean_over("wvs_satisfaction", "r2_income"), 2, percent = TRUE); add_number("meanRtwoRegionWVSSat", mean_over("wvs_satisfaction", "r2_region"), 2, percent = TRUE)
r2_gallup_of <- function(y, stat = "r2_income") results[[stat]][results$spec == "gallup_last" & results$income == "log_gdp_ppp" & results$indicator == y]
add_number("RtwoGallupExtremelyPPP", r2_gallup_of("extremely_satisfied"), 2, percent = TRUE); add_number("RtwoGallupExtremelyRegion", r2_gallup_of("extremely_satisfied", "r2_region"), 2, percent = TRUE)
add_number("RtwoGallupCompletelyPPP", r2_gallup_of("completely_satisfied"), 2, percent = TRUE)
add_number("RtwoWHRPPP", results$r2_income[results$spec == "whr_2025" & results$income == "log_gdp_ppp"], 2, percent = TRUE)
add_number("RtwoWHRRegion", results$r2_region[results$spec == "whr_2025" & results$income == "log_gdp_ppp"], 2, percent = TRUE)
add_number("shareRegionBetterWVSonly", robustness$region_better[robustness$spec == "wvs_only"], 2, percent = TRUE)
add_number("shareRegionBetterNoLatamEE", robustness$region_better[robustness$spec == "wvs_no_latam_ee"], 2, percent = TRUE)
add_number("shareIncomeNoLatamEE", robustness$share_ppp[robustness$spec == "wvs_no_latam_ee"], 2, percent = TRUE)
add_number("shareRegionBetterContinents", robustness$region_better[robustness$spec == "wvs_region_continent"], 2, percent = TRUE)
add_number("shareRegionBetterContinentsFive", robustness$region_better[robustness$spec == "wvs_region_continent5"], 2, percent = TRUE)
add_number("shareRegionBetterContinentsSixOld", robustness$region_better[robustness$spec == "wvs_region_continent6old"], 2, percent = TRUE)
add_number("shareRegionBetterWB", robustness$region_better[robustness$spec == "wvs_region_wb"], 2, percent = TRUE)
add_number("cvIncomeSatisfiedMean", cv_table$cv_income_ppp[cv_table$spec == "wvs" & cv_table$indicator == "satisfied_mean"], 2)
add_number("cvIncomeBestSatisfiedMean", cv_table$cv_income_best[cv_table$spec == "wvs" & cv_table$indicator == "satisfied_mean"], 2)
add_number("cvRegionSatisfiedMean", cv_table$cv_region[cv_table$spec == "wvs" & cv_table$indicator == "satisfied_mean"], 2)
add_number("cvIncomeGallupMean", cv_table$cv_income_ppp[cv_table$spec == "gallup_last" & cv_table$indicator == "satisfied_mean"], 2)
add_number("cvRegionGallupMean", cv_table$cv_region[cv_table$spec == "gallup_last" & cv_table$indicator == "satisfied_mean"], 2)
add_number("shareCvRegionBetterWVS", mean((cv_table |> filter(spec == "wvs") |> mutate(b = cv_region > pmax(cv_income_ppp, cv_income_best)))$b), 2, percent = TRUE)


# Country-clustered bootstrap confidence intervals for the main R² and LMG shares (countries resampled with replacement, with all their country-years)
#' Country-clustered bootstrap of a statistic
#' @param df Country-year data. @param stat_fun Function of a data frame returning a named numeric vector. @param B Number of replications.
#' @return Matrix (2 x statistics) of 95% percentile confidence bounds.
cluster_bootstrap <- function(df, stat_fun, B = n_bootstrap) {
  by_country <- split(df, df$code)
  draws <- t(sapply(1:B, function(b) { draw <- sample(names(by_country), replace = TRUE)
    stat_fun(bind_rows(lapply(seq_along(draw), function(i) by_country[[draw[i]]] |> mutate(code = paste0(code, "_", i))))) }))
  apply(draws, 2, quantile, c(0.025, 0.975), na.rm = TRUE)
}
#' Main R² and LMG statistics (log GDP p.c. PPP vs. region)
#' @param d Country-year data with log_gdp_ppp and region. @param indicators Well-being indicators averaged over.
#' @return Named vector: mean R² income, mean R² region, mean share due to income, and the same for mean satisfaction (or mean ladder).
main_r2_stats <- function(d, indicators) {
  r <- bind_rows(lapply(indicators, function(y) income_vs_region(d, y, "log_gdp_ppp", cv = FALSE)))
  m <- r[r$indicator == "satisfied_mean", ]
  c(mean_r2_income = mean(r$r2_income), mean_r2_region = mean(r$r2_region), mean_share = mean(r$share_income), r2_income = m$r2_income, r2_region = m$r2_region, share = m$share_income)
}
saved_seed <- .Random.seed; set.seed(2026) # separate random stream, so that the other bootstraps are unchanged
boot_wvs_main <- cluster_bootstrap(wvs_main |> mutate(log_gdp_ppp = log10(gdp_ppp)), function(d) main_r2_stats(d, wellbeing_variables))
boot_gallup_last <- cluster_bootstrap(gallup_main |> filter(year == last_year) |> mutate(log_gdp_ppp = log10(gdp_ppp)), function(d) main_r2_stats(d, "satisfied_mean"))
assign(".Random.seed", saved_seed, envir = .GlobalEnv)
print(round(boot_wvs_main, 3)); print(round(boot_gallup_last, 3))
for (s in c("mean_r2_income", "mean_r2_region", "mean_share", "r2_income", "r2_region", "share")) {
  add_number(paste0("ciLowWVS", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), boot_wvs_main[1, s], 2, percent = TRUE)
  add_number(paste0("ciHighWVS", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), boot_wvs_main[2, s], 2, percent = TRUE) }
for (s in c("r2_income", "r2_region", "share")) {
  add_number(paste0("ciLowGallup", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), boot_gallup_last[1, s], 2, percent = TRUE)
  add_number(paste0("ciHighGallup", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), boot_gallup_last[2, s], 2, percent = TRUE) }
add_number("meanShareIncomePPP", mean(main_results$share_income[main_results$income == "log_gdp_ppp"]), 2, percent = TRUE)


##### 2.3 Descriptives #####
# Correlation between well-being indicators (WVS country-years)
correlation <- cor(wvs_main[, wellbeing_variables], use = "pairwise.complete.obs")
write_latex_table(data.frame(indicator = wellbeing_names[wellbeing_variables], correlation, check.names = FALSE), "correlation_indicators.tex",
                  header = paste("&", paste(wellbeing_names[wellbeing_variables], collapse = " & ")), align = paste0("l", strrep("c", length(wellbeing_variables))))
add_number("corHappySatisfied", correlation["happy", "satisfied"], 2)
add_number("corHappinessSatisfactionMean", correlation["happiness_mean", "satisfied_mean"], 2)
add_number("corVeryHappySatisfiedMean", correlation["very_happy", "satisfied_mean"], 2)

# Slopes with respect to log GDP p.c. PPP (standard errors clustered by country)
slope_of <- function(df, y, data_name) {
  model <- lm(as.formula(paste(y, "~ log10(gdp_ppp)")), data = df)
  test <- coeftest(model, vcov = vcovCL(model, cluster = ~code))
  data.frame(data = data_name, indicator = y, slope = test[2, 1], se = test[2, 2], p_value = test[2, 4], r2 = summary(model)$r.squared, n = nobs(model))
}
slopes <- bind_rows(lapply(wellbeing_variables, function(y) slope_of(wvs_main, y, "WVS")), lapply(satisfaction_variables, function(y) slope_of(gallup_main, y, "Gallup")))
write.csv(slopes, paste0(tables_folder, "slopes.csv"), row.names = FALSE)
write_latex_table(slopes |> transmute(data, indicator = ifelse(data == "Gallup", gallup_names[indicator], wellbeing_names[indicator]), slope, se, p_value, r2, n = as.character(n)), "slopes.tex", digits = 3,
                  header = "Data & Indicator & Slope & s.e. & $p$-value & $R^2$ & Obs.", align = "llccccc", midrule_before = length(wellbeing_variables) + 1)
write_regression_table(lapply(c("WVS", "Gallup"), function(d) slopes |> filter(data == d) |> transmute(label = if (d == "Gallup") gallup_names[indicator] else wellbeing_names[indicator], coef = slope, se, p = p_value, r2, n)), "slopes_joep.tex",
                       regressor = "$\\log_{10}$ GDP p.c. (PPP)", panel_titles = c("Panel A: WVS/EVS, 1981--2023", "Panel B: Gallup World Poll, 2006--2023")) # Journal of Economic Psychology format
add_number("slopeVeryHappy", slopes$slope[slopes$data == "WVS" & slopes$indicator == "very_happy"], 3)
add_p("pVeryHappy", slopes$p_value[slopes$data == "WVS" & slopes$indicator == "very_happy"])

# Happiest country-years by indicator and wave
happiest <- expand.grid(indicator = wellbeing_variables, wave = c(as.character(1:7), "all"), stringsAsFactors = FALSE)
happiest$country <- sapply(seq_len(nrow(happiest)), function(i) {
  d <- if (happiest$wave[i] == "all") wvs_main else wvs_main[wvs_main$wave == as.numeric(happiest$wave[i]), ]
  best <- if (happiest$indicator[i] %in% negative_variables) which.min(d[[happiest$indicator[i]]]) else which.max(d[[happiest$indicator[i]]])
  paste(d$country[best], d$year[best]) })
happiest$region <- wvs_main$region[match(happiest$country, paste(wvs_main$country, wvs_main$year))]
write.csv(happiest, paste0(tables_folder, "happiest_countries.csv"), row.names = FALSE)
happiest_counts <- sort(table(sub(" [0-9]{4}$", "", happiest$country)), decreasing = TRUE)
happiest_region_counts <- sort(table(happiest$region), decreasing = TRUE)
print(happiest_counts[1:8]); print(happiest_region_counts)
write_latex_table(data.frame(country = names(happiest_counts)[1:10], occurrences = as.character(as.vector(happiest_counts)[1:10]), region = region5_of(countrycode(names(happiest_counts)[1:10], "country.name", "iso3c", warn = FALSE))),
                  "happiest_countries.tex", header = "Country & Occurrences as happiest & Region", align = "lcl")
add_number("happiestFirst", names(happiest_counts)[1]); add_number("happiestFirstN", as.vector(happiest_counts)[1], 0)
add_number("happiestSecond", names(happiest_counts)[2]); add_number("happiestSecondN", as.vector(happiest_counts)[2], 0)
add_number("happiestThird", names(happiest_counts)[3]); add_number("happiestThirdN", as.vector(happiest_counts)[3], 0)
for (r in names(happiest_region_counts)) add_number(paste0("happiestRegion", gsub(" ", "", r)), as.vector(happiest_region_counts[r]), 0)
add_number("nHappiestCells", nrow(happiest), 0)
# Happiest country-year of all waves combined, by indicator (as a sentence for the paper)
happiest_all <- happiest |> filter(wave == "all") |> group_by(country) |> summarise(indicators = paste(wellbeing_names[indicator], collapse = ", "), n = n()) |> arrange(-n)
happiest_all_short <- sub(" ([0-9]{4})$", " \\1", happiest_all$country)
add_number("happiestAllWavesTop", paste0(happiest_all_short[1], " (", happiest_all$n[1], " indicators", if (grepl("Happiness (mean)", happiest_all$indicators[1], fixed = TRUE)) ", including mean happiness" else "", ")"))
add_number("happiestAllWavesOthers", paste0(paste(happiest_all_short[-c(1, nrow(happiest_all))], collapse = ", "), " and ", happiest_all_short[nrow(happiest_all)]))
add_number("happiestAllWaves", paste0(sapply(seq_len(nrow(happiest_all)), function(i) paste0(sub(" ([0-9]{4})$", "--\\1", happiest_all$country[i]), " (", if (happiest_all$n[i] > 1) paste0(happiest_all$n[i], " indicators: ") else "", happiest_all$indicators[i], ")")), collapse = "; "))

# First split of a regression tree with income and region
tree_first_split <- sapply(wellbeing_variables, function(y) {
  tree <- rpart(as.formula(paste(y, "~ log_gdp_ppp + region")), data = make_income_vars(wvs_main) |> mutate(region = factor(region)), control = rpart.control(maxdepth = 1, cp = 0))
  as.character(tree$frame$var[1]) })
print(tree_first_split)
add_number("treeRegionFirst", sum(tree_first_split == "region"), 0)

# Within-country relation (country fixed effects), cf. Easterlin paradox
within <- bind_rows(lapply(wellbeing_variables, function(y) {
  model <- feols(as.formula(paste(y, "~ log10(gdp_ppp) | code")), data = wvs_main |> group_by(code) |> filter(n() >= 2) |> ungroup(), cluster = ~code)
  data.frame(indicator = y, slope = coef(model)[1], se = se(model)[1], p_value = pvalue(model)[1], within_r2 = r2(model, "wr2"), n = nobs(model)) }))
write.csv(within, paste0(tables_folder, "within_country.csv"), row.names = FALSE)
write_latex_table(within |> transmute(indicator = wellbeing_names[indicator], slope, se, p_value, within_r2, n = as.character(n)), "within_country.tex", digits = 3,
                  header = "Indicator & Slope & s.e. & $p$-value & Within $R^2$ & Obs.", align = "lccccc")
write_regression_table(list(within |> transmute(label = wellbeing_names[indicator], coef = slope, se, p = p_value, r2 = within_r2, n)), "within_country_joep.tex",
                       regressor = "$\\log_{10}$ GDP p.c. (PPP)", r2_label = "Within $R^2$") # Journal of Economic Psychology format
add_number("withinRtwoSatisfiedMean", within$within_r2[within$indicator == "satisfied_mean"], 2)
add_number("meanWithinRtwo", mean(within$within_r2), 2)
add_number("withinSlopeSatisfiedMean", within$slope[within$indicator == "satisfied_mean"], 2); add_number("crossSlopeSatisfiedMean", slopes$slope[slopes$data == "WVS" & slopes$indicator == "satisfied_mean"], 2)
add_number("withinSlopeVeryHappy", within$slope[within$indicator == "very_happy"], 2); add_p("pWithinVeryHappy", within$p_value[within$indicator == "very_happy"])
add_number("nWithin", within$n[within$indicator == "satisfied_mean"], 0)

# Cultural and institutional correlates: Shapley decomposition of R² among income, region and one other variable
#' Shapley (LMG) decomposition of R² among groups of regressors
#' @param df Data. @param y Outcome. @param groups Named list of regressor terms (formula strings).
#' @return Named vector of R² shares attributed to each group (summing to the R² of the full model).
shapley_r2 <- function(df, y, groups) {
  d <- df[complete.cases(df[, unique(c(y, unlist(lapply(groups, all.vars))))]), ]
  k <- length(groups); r2_subset <- list()
  for (m in 0:(2^k - 1)) {
    in_set <- as.logical(intToBits(m))[1:k]
    r2_subset[[as.character(m)]] <- if (!any(in_set)) 0 else summary(lm(as.formula(paste(y, "~", paste(unlist(groups[in_set]), collapse = " + "))), data = d))$r.squared
  }
  sapply(1:k, function(j) {
    sum(sapply(0:(2^k - 1), function(m) {
      in_set <- as.logical(intToBits(m))[1:k]
      if (in_set[j]) return(0)
      s <- sum(in_set); with_j <- m + 2^(j - 1)
      factorial(s) * factorial(k - s - 1) / factorial(k) * (r2_subset[[as.character(with_j)]] - r2_subset[[as.character(m)]]) })) }) |> setNames(names(groups))
}
# Other material living standards (downloaded on 2026-10-01 and frozen): household final consumption expenditure per capita (WDI, constant 2015 $)
# and median daily income or consumption per capita (World Bank Poverty and Inequality Platform, PIP, line-up estimates for all years, PPP $)
extension_vintage <- "2026-10-01"
hfce <- get_wdi("NE.CON.PRVT.PC.KD", vintage = extension_vintage) |> rename(hfce = value)
pip <- fromJSON(cached_download("https://api.worldbank.org/pip/v1/pip?country=all&year=all&fill_gaps=true&povline=3&format=json", "pip_median", extension_vintage)) |>
  filter(reporting_level == "national" | !country_code %in% country_code[reporting_level == "national"]) |> group_by(code = country_code, year = as.integer(reporting_year)) |>
  summarise(median_income = mean(median, na.rm = TRUE), .groups = "drop") # countries without national estimates (e.g. urban only): average of the available levels
add_living_standards <- function(df) df |> left_join(hfce, by = c("code", "year")) |> left_join(pip, by = c("code", "year")) |> mutate(log_hfce = log10(hfce), log_median_income = log10(median_income))
wvs_main <- add_living_standards(wvs_main); gallup_main <- add_living_standards(gallup_main)
correlates <- c("log_median_income" = "Median income (PIP, log)", "log_hfce" = "Household consumption p.c. (log)",
                "freedom" = "Freedom of choice", "god" = "Importance of God", "homosexuality" = "Tolerance (homosexuality)", "democracy" = "Importance of democracy", "growth" = "GDP growth (5-year)")
culture <- bind_rows(lapply(c("satisfied_mean", "happiness_mean"), function(y) bind_rows(lapply(names(correlates), function(v) {
  sh <- shapley_r2(wvs_main, y, list(income = "log10(gdp_ppp)", region = "factor(region)", other = v))
  data.frame(indicator = y, variable = v, r2_alone = summary(lm(as.formula(paste(y, "~", v)), data = wvs_main))$r.squared, income = sh[1], region = sh[2], other = sh[3], total = sum(sh),
             n = sum(complete.cases(wvs_main[, c(y, v, "gdp_ppp", "region")]))) }))))
write.csv(culture, paste0(tables_folder, "correlates.csv"), row.names = FALSE)
culture_latex <- culture |> transmute(indicator = wellbeing_names[indicator], variable = correlates[variable], n = as.character(n), r2_alone, income, region, other, total)
write_latex_table(culture_latex, "correlates.tex", bold = bold_row_max(culture_latex, c("income", "region", "other")),
                  header = "Indicator & Other variable & Obs. & $R^2$ other alone & \\multicolumn{4}{c}{Shapley decomposition of $R^2$} \\\\ & & & & Income & Region & Other & Total", align = "llcccccc",
                  midrule_before = length(correlates) + 1)
add_number("RtwoFreedomSatisfaction", culture$r2_alone[culture$indicator == "satisfied_mean" & culture$variable == "freedom"], 2, percent = TRUE)
freedom_row <- culture[culture$indicator == "satisfied_mean" & culture$variable == "freedom", ]
add_number("shapleyFreedom", freedom_row$other, 2, percent = TRUE); add_number("shapleyFreedomRegion", freedom_row$region, 2, percent = TRUE); add_number("shapleyFreedomIncome", freedom_row$income, 2, percent = TRUE)
add_number("RtwoTolerance", culture$r2_alone[culture$indicator == "satisfied_mean" & culture$variable == "homosexuality"], 2, percent = TRUE)
add_number("RtwoGod", culture$r2_alone[culture$indicator == "satisfied_mean" & culture$variable == "god"], 2, percent = TRUE)
add_number("RtwoGrowth", culture$r2_alone[culture$indicator == "satisfied_mean" & culture$variable == "growth"], 2, percent = TRUE)
for (v in c("log_median_income", "log_hfce")) { name <- c(log_median_income = "MedianIncome", log_hfce = "HFCE")[v]; row <- culture |> filter(indicator == "satisfied_mean", variable == v)
  add_number(paste0("Rtwo", name), row$r2_alone, 2, percent = TRUE); add_number(paste0("shapley", name), row$other, 2, percent = TRUE)
  add_number(paste0("shapley", name, "Income"), row$income, 2, percent = TRUE); add_number(paste0("shapley", name, "Region"), row$region, 2, percent = TRUE); add_number(paste0("n", name), row$n, 0) }
# R² of log GDP in the same sample as median income (to compare the two income measures on the same country-years)
add_number("RtwoGDPMedianSample", summary(lm(satisfied_mean ~ log10(gdp_ppp), wvs_main |> filter(!is.na(log_median_income))))$r.squared, 2, percent = TRUE)
# Deaton (2008) finds that, controlling for the level of GDP p.c., growth is negatively associated with life satisfaction (Gallup 2006). Same test here.
growth_models <- list(WVS = feols(satisfied_mean ~ log10(gdp_ppp) + I(100 * growth), wvs_main, cluster = ~code),
                      Gallup = feols(satisfied_mean ~ log10(gdp_ppp) + I(100 * growth), gallup_main, cluster = ~code))
print(etable(growth_models))
# Replication of Deaton (2008, Table 2, col. 1): Gallup 2006 ladder on ln GDP p.c. 2003 and average annual growth 2000-2003 (his data: PWT 6.2, 123 countries;
# coefficients 0.845 (0.050) and -3.25 (1.46)). Here: WDI PPP (constant 2021 $), Gallup 2006 (first wave), with and without the former Soviet Union.
gdp_at <- function(codes, y) add_gdp(data.frame(code = codes, year = y))$gdp_ppp
deaton <- gallup_cy |> filter(year == 2006) |> select(code, ladder = satisfied_mean) |>
  mutate(ln_y2003 = log(gdp_at(code, 2003L)), ln_y2000 = log(gdp_at(code, 2000L)), growth_0003 = (ln_y2003 - ln_y2000) / 3, ex_soviet = code %in% c(ex_communist_europe, central_asia, "RUS")) |> filter(!is.na(ln_y2003), !is.na(growth_0003))
deaton_models <- list(all = feols(ladder ~ ln_y2003 + growth_0003, deaton, vcov = "hetero"), no_ex_communist = feols(ladder ~ ln_y2003 + growth_0003, deaton |> filter(!ex_soviet), vcov = "hetero"))
print(etable(deaton_models))
for (d in names(deaton_models)) { name <- c(all = "", no_ex_communist = "NoExCommunist")[d]
  add_number(paste0("deatonGrowth", name), coef(deaton_models[[d]])["growth_0003"], 2); add_number(paste0("deatonGrowthSe", name), se(deaton_models[[d]])["growth_0003"], 2)
  add_p(paste0("pDeatonGrowth", name), pvalue(deaton_models[[d]])["growth_0003"]); add_number(paste0("deatonIncome", name), coef(deaton_models[[d]])["ln_y2003"], 2)
  add_number(paste0("nDeaton", name), nobs(deaton_models[[d]]), 0) }
for (d in names(growth_models)) { add_number(paste0("growthCoef", d), coef(growth_models[[d]])["I(100 * growth)"], 3); add_number(paste0("growthSe", d), se(growth_models[[d]])["I(100 * growth)"], 3)
  add_p(paste0("pGrowth", d), pvalue(growth_models[[d]])["I(100 * growth)"]) }

# Non-response
add_number("nonresponseSatisfactionWVS", mean(wvs_main$nonresponse_satisfaction), 3, percent = TRUE)
add_number("nonresponseHappinessWVS", mean(wvs_main$nonresponse_happiness), 3, percent = TRUE)
add_number("corNonresponseGDP", cor(wvs_main$nonresponse_satisfaction, log(wvs_main$gdp_ppp)), 2)

# Appendix: well-being indicators by country-year
write.csv(wvs_main |> select(country, code, year, wave, region, all_of(wvs_indicators), gdp_ppp, gdp, pop, source_ppp, source_nominal), paste0(tables_folder, "wellbeing_country_year_wvs.csv"), row.names = FALSE)
write.csv(gallup_main |> select(country, code, year, region, all_of(satisfaction_variables), n, gdp_ppp, gdp, source_ppp), paste0(tables_folder, "wellbeing_country_year_gallup.csv"), row.names = FALSE)


##### 2.4 Figures #####
region_colors <- c("Africa" = "black", "Asia" = "purple", "Eastern Europe" = "red", "Latin America" = "#4CAF50", "Western" = "#64B5F6")
region_shapes <- c("Africa" = 15, "Asia" = 17, "Eastern Europe" = 16, "Latin America" = 0, "Western" = 1)

#' Scatter plot of a well-being indicator against GDP p.c. (log scale), by region, with country labels
#' @param df Data. @param y Indicator. @param file File name (without extension). @param label_year Whether to add the year to labels.
#' @param x_var GDP variable. @param y_label Axis label. @param size_pop If TRUE, point size and regression weights are proportional to population.
#' @param exclude Optional labels (code + 2-digit year, e.g. "EGY13") of outliers excluded from the plot (the R² in the legend still uses all observations).
#' @return The ggplot (also saved as PDF and PNG).
scatter_wellbeing <- function(df, y, file, label_year = TRUE, x_var = "gdp_ppp", y_label = wellbeing_names[y], size_pop = FALSE, exclude = NULL) {
  df <- df[!is.na(df[[y]]) & !is.na(df[[x_var]]), ]
  r2 <- summary(lm(as.formula(paste(y, "~ log10(", x_var, ")")), data = df, weights = if (size_pop) df$pop else NULL))$r.squared
  df$label <- if (label_year) paste0(df$code, substr(df$year, 3, 4)) else df$code
  df <- df[!df$label %in% exclude, ]
  p <- ggplot(df, aes(x = .data[[x_var]], y = .data[[y]], color = region, shape = region, label = label)) + (if (size_pop) geom_point(aes(size = pop), show.legend = c(size = FALSE)) else geom_point()) +
    geom_text_repel(seed = 1, max.time = Inf, max.iter = 10000, size = 1.8, show.legend = FALSE, segment.size = 0.2, max.overlaps = 15) +
    scale_x_log10(labels = scales::label_comma()) + scale_color_manual(values = region_colors, name = paste0("R-squared (log GDP) = ", round(r2, 2), "   ")) +
    scale_shape_manual(values = region_shapes, name = paste0("R-squared (log GDP) = ", round(r2, 2), "   ")) +
    labs(x = if (x_var == "gdp_ppp") "GDP per capita, PPP (constant 2021 $, log scale)" else "GDP per capita (constant 2015 $, log scale)", y = gsub("\\\\", "", gsub("--", "-", y_label))) +
    theme_minimal() + theme(legend.position = "bottom", text = element_text(size = 9)) + guides(color = guide_legend(nrow = 1))
  save_figure(p, file, width = 7, height = 4.5)
  return(p)
}
for (y in wellbeing_variables) scatter_wellbeing(wvs_main, y, paste0("wvs_", y, "_vs_gdp_ppp"), exclude = if (y == "very_unhappy") "EGY13") # Egypt 2013: outlier, excluded from the plot
kgz <- wvs_main |> filter(code == "KGZ", year == 2020) # example for the conclusion: the highest share of "very happy" of all country-years, at a low income
add_number("veryHappyKGZ", kgz$very_happy[1], 2, percent = TRUE); add_number("satisfactionKGZ", kgz$satisfied_mean[1], 1); add_number("gdpKGZ", round(kgz$gdp_ppp[1], -2), 0)
add_number("maxVeryHappyIsKGZ", as.numeric(which.max(wvs_main$very_happy) == which(wvs_main$code == "KGZ" & wvs_main$year == 2020)[1]), 0)
add_number("veryUnhappyEGY", wvs_main$very_unhappy[wvs_main$code == "EGY" & wvs_main$year == 2013][1], 2, percent = TRUE)
scatter_wellbeing(gallup_main |> filter(year == last_year), "satisfied_mean", "gallup_ladder_mean_vs_gdp_ppp", label_year = FALSE, y_label = "Life evaluation (mean), Gallup, last year available")
for (y in setdiff(satisfaction_variables, "satisfied_mean")) scatter_wellbeing(gallup_main |> filter(year == last_year), y, paste0("gallup_", y, "_vs_gdp_ppp"), label_year = FALSE,
                                                                     y_label = paste0(gsub("--", "-", gallup_names[y]), ", Gallup, last year available")) # figures of the other Gallup indicators (Online Resource)
scatter_wellbeing(whr_main |> filter(year == 2025), "satisfied_mean", "whr2025_ladder_vs_gdp_ppp", label_year = FALSE, y_label = "Life evaluation (mean), WHR 2023-2025")
scatter_wellbeing(wvs_main |> filter(wave == 7), "happy", "wvs_happy_vs_gdp_wave7_weighted", x_var = "gdp", size_pop = TRUE) # as in the presentation: wave 7, nominal GDP, population-weighted
p_happy_satisfied <- ggplot(wvs_main, aes(x = satisfied, y = happy, color = region, shape = region)) + geom_point() + scale_color_manual(values = region_colors) + scale_shape_manual(values = region_shapes) +
  labs(x = "Satisfied (share 6-10)", y = "Happy (share quite or very happy)", color = NULL, shape = NULL) + theme_minimal() + theme(legend.position = "bottom")
save_figure(p_happy_satisfied, "happy_vs_satisfied", width = 6, height = 4.5, png = FALSE)


##### 3.1 Fabre (2025): experimental effects of wording and scale #####
fabre <- fabre |> mutate(satisfied = as.numeric(well_being >= 6), gallup_native = as.numeric(variant == "gallup_0"))

fabre_models <- list(
  "Answer" = feols(well_being ~ ladder + scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"),
  "Answer " = feols(well_being ~ ladder * scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"),
  "Answer (0-10 equiv.)" = feols(well_being_0_10 ~ ladder * scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"),
  "Satisfied (6+)" = feols(satisfied ~ ladder * scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"),
  "Answer (0-10 equiv.) " = feols(well_being_0_10 ~ ladder * income_quartile + scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"),
  "Answer (0-10 equiv.)  " = feols(well_being_0_10 ~ income_quartile * ladder * scale_1_10 | code, data = fabre, weights = ~weight, vcov = "hetero"))
etable(fabre_models, tex = TRUE, float = FALSE, file = paste0(tables_folder, "fabre_regressions.tex"), replace = TRUE, fitstat = ~ n + r2,
       dict = c(ladder = "Life evaluation (Gallup wording)", scale_1_10 = "Scale 1--10", income_quartile = "Income quartile (1--4)", code = "Country", well_being = "Answer", well_being_0_10 = "Answer (0--10 equiv.)", satisfied = "Satisfied (6+)"),
       depvar = TRUE, digits = 3, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05)) # Journal of Economic Psychology convention
# Journal of Economic Psychology version: booktabs style, 3-digit R², proper minus signs (convention * p<.05 ** p<.01 *** p<.001 stated in the table note)
etable(fabre_models, tex = TRUE, float = FALSE, file = paste0(tables_folder, "fabre_regressions_joep.tex"), replace = TRUE, fitstat = ~ n + r2,
       dict = c(ladder = "Life evaluation (Gallup wording)", scale_1_10 = "Scale 1--10", income_quartile = "Income quartile (1--4)", code = "Country", well_being = "Answer", well_being_0_10 = "Answer (0--10 equiv.)", satisfied = "Satisfied (6+)"),
       depvar = TRUE, digits = 3, digits.stats = 3, style.tex = style.tex("aer"), signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))
writeLines(gsub("(^|[ (])-([0-9])", "\\1$-$\\2", readLines(paste0(tables_folder, "fabre_regressions_joep.tex"))), paste0(tables_folder, "fabre_regressions_joep.tex"))
print(etable(fabre_models))
add_number("effectLadder", coef(fabre_models[[1]])["ladder"], 2); add_number("seLadder", se(fabre_models[[1]])["ladder"], 2)
add_number("effectScale", coef(fabre_models[[1]])["scale_1_10"], 2); add_number("seScale", se(fabre_models[[1]])["scale_1_10"], 2)
add_number("effectLadderZeroTen", coef(fabre_models[[3]])["ladder"], 2)
add_number("effectScaleZeroTen", coef(fabre_models[[3]])["scale_1_10"], 2)
add_number("effectLadderSatisfied", coef(fabre_models[[4]])["ladder"], 2, percent = TRUE)
add_number("interactionLadderIncome", coef(fabre_models[[5]])["ladder:income_quartile"], 3); add_p("pInteractionLadderIncome", pvalue(fabre_models[[5]])["ladder:income_quartile"])
ci_interaction_ladder_income <- confint(fabre_models[[5]])["ladder:income_quartile", ] # non-significant estimates are reported with their confidence interval
add_number("ciLowInteractionLadderIncome", ci_interaction_ladder_income[[1]], 3); add_number("ciHighInteractionLadderIncome", ci_interaction_ladder_income[[2]], 3)
add_number("interactionLadderScale", coef(fabre_models[[2]])["ladder:scale_1_10"], 3); add_number("seInteractionLadderScale", se(fabre_models[[2]])["ladder:scale_1_10"], 3)
add_p("pInteractionLadderScale", pvalue(fabre_models[[2]])["ladder:scale_1_10"])
add_number("gradientIncomeSatisfaction", coef(fabre_models[[5]])["income_quartile"], 2)
add_number("tripleInteraction", coef(fabre_models[[6]])["income_quartile:ladder:scale_1_10"], 3); add_p("pTripleInteraction", pvalue(fabre_models[[6]])["income_quartile:ladder:scale_1_10"])
add_number("interactionLadderIncomeFull", coef(fabre_models[[6]])["income_quartile:ladder"], 3); add_p("pInteractionLadderIncomeFull", pvalue(fabre_models[[6]])["income_quartile:ladder"])
add_number("interactionScaleIncome", coef(fabre_models[[6]])["income_quartile:scale_1_10"], 3); add_p("pInteractionScaleIncome", pvalue(fabre_models[[6]])["income_quartile:scale_1_10"])

# Heterogeneity of the wording effect across countries (Wald test of equal country-specific effects)
heterogeneity_model <- feols(well_being ~ i(code, ladder) + i(code, scale_1_10) | code, data = fabre, weights = ~weight, vcov = "hetero")
restricted <- feols(well_being ~ ladder + i(code, scale_1_10) | code, data = fabre, weights = ~weight, vcov = "hetero")
wald_heterogeneity <- wald(heterogeneity_model, keep = "::.*:ladder", print = FALSE) # H0: all ladder effects equal 0 (joint)
wording_by_country <- data.frame(code = fabre_countries, effect = coef(heterogeneity_model)[paste0("code::", fabre_countries, ":ladder")], se = se(heterogeneity_model)[paste0("code::", fabre_countries, ":ladder")])
equality_test <- {
  b <- wording_by_country$effect; V <- vcov(heterogeneity_model)[paste0("code::", fabre_countries, ":ladder"), paste0("code::", fabre_countries, ":ladder")]
  C <- cbind(diag(length(b) - 1), -1) # differences with the last country
  stat <- t(C %*% b) %*% solve(C %*% V %*% t(C)) %*% (C %*% b)
  c(chi2 = stat, df = length(b) - 1, p = pchisq(stat, length(b) - 1, lower.tail = FALSE)) }
print(wording_by_country); print(equality_test)
add_p("pHeterogeneityWording", equality_test["p"])
add_number("chiHeterogeneityWording", equality_test["chi2"], 1)
for (c in fabre_countries) add_number(paste0("wording", c), wording_by_country$effect[wording_by_country$code == c], 2)
add_number("wordingMin", min(wording_by_country$effect), 2); add_number("wordingMax", max(wording_by_country$effect), 2)
add_number("wordingMaxNegative", max(wording_by_country$effect[wording_by_country$effect < 0]), 2) # largest effect among countries where the ladder lowers answers


##### 3.2 Country-level decomposition of the Gallup/WVS gap #####
#' Country-level indicators of the Fabre (2025) variants (mean on the native scale, share satisfied 6+)
#' @param df Fabre data (possibly resampled).
#' @return Data frame code x variant with mean (native scale), mean_0_10 (1-10 answers stretched to 0-10) and satisfied.
fabre_means <- function(df) df |> group_by(code, variant) |> summarise(mean = wmean(well_being, weight), mean_0_10 = wmean(well_being_0_10, weight), satisfied = wmean(satisfied, weight)) |> ungroup()

# WVS/EVS: latest survey per Fabre country; Gallup: same year (or closest year available, |gap| <= 3 years)
wvs_fabre <- wvs |> filter(code %in% fabre_countries) |> group_by(code) |> filter(year == max(year), !is.na(satisfaction)) |> ungroup()
wvs_mode <- wvs_fabre |> filter(!is.na(mode)) |> count(code, study, mode) |> group_by(code) |>
  summarise(wvs_mode = paste0(paste(unique(study), collapse = "+"), ": ", paste(unique(mode[order(-n)]), collapse = "/")))
wvs_year <- wvs_fabre |> distinct(code, year) |> rename(year_wvs = year)
gallup_year <- wvs_year |> left_join(gallup_counts |> select(code, year_gallup = year), by = "code", relationship = "many-to-many") |>
  group_by(code) |> slice_min(abs(year_gallup - year_wvs), with_ties = FALSE) |> ungroup() |> filter(abs(year_gallup - year_wvs) <= 3)
gallup_fabre_counts <- gallup_counts |> semi_join(gallup_year, by = c("code", "year" = "year_gallup"))

#' Country-level table of the decomposition from (possibly resampled) Fabre, WVS and Gallup data
#' @param fabre_df Fabre respondents. @param wvs_df WVS respondents (latest wave, Fabre countries). @param gallup_df Gallup counts (matched year).
#' @return Data frame with one row per country: means of the four variants, WVS and Gallup means, gap, question effect, residual, log GDP.
decomposition_table <- function(fabre_df, wvs_df, gallup_df) {
  f <- fabre_means(fabre_df) |> pivot_wider(names_from = variant, values_from = c(mean, mean_0_10, satisfied)) |>
    mutate(mean_ladder = (mean_0_10_gallup_0 + mean_0_10_gallup_1) / 2, mean_satisfaction = (mean_0_10_wvs_0 + mean_0_10_wvs_1) / 2, # wording pooled over both scales (0-10 equivalent)
           mean_all = (mean_ladder + mean_satisfaction) / 2) # all four variants
  w <- wvs_df |> group_by(code) |> summarise(wvs_mean = wmean(satisfaction, weight), wvs_satisfied = wmean(satisfaction >= 6, weight))
  g <- bind_cols(gallup_df |> select(code), satisfaction_indicators(as.matrix(gallup_df[, paste0("s", 0:10)]), 0:10)) |> transmute(code, gallup_mean = satisfied_mean, gallup_satisfied = satisfied)
  d <- f |> inner_join(w, by = "code") |> inner_join(g, by = "code") |>
    mutate(gap = wvs_mean - gallup_mean, question = mean_wvs_1 - mean_gallup_0, residual = gap - question, # defined as WVS minus Gallup (satisfaction minus ladder) to get positive values
           wording_0_10 = mean_gallup_0 - mean_wvs_0, scale_wvs = mean_wvs_0 - mean_wvs_1,
           gap_sat = wvs_satisfied - gallup_satisfied, question_sat = satisfied_wvs_1 - satisfied_gallup_0, residual_sat = gap_sat - question_sat,
           sample_gallup = gallup_mean - mean_gallup_0, sample_wvs = wvs_mean - mean_wvs_1)
  d |> left_join(gdp_ten, by = "code")
}

#' Decomposition statistics computed across the countries of a country-level table (possibly with resampled countries)
#' @param d Output of decomposition_table() (rows may be duplicated, e.g. in a country-level bootstrap).
#' @return Named vector of statistics: levels decomposition, slopes and R² of log GDP, shares of the Gallup-WVS difference due to wording.
decomposition_stats <- function(d) {
  slope <- function(y, x) unname(coef(lm(y ~ x))[2])
  r2 <- function(y, x) cor(y, x)^2
  cov_share <- function(gap, part) cov(gap, part) / var(gap)
  stats <- c(mean_gap = mean(d$gap), mean_question = mean(d$question), mean_residual = mean(d$residual),
             share_level_question = mean(d$question) / mean(d$gap),
             share_abs_question = abs(mean(d$question)) / (abs(mean(d$question)) + abs(mean(d$residual))), # share of the gross (absolute) movements between Gallup and WVS levels due to the question
             share_abs_question_country = mean(abs(d$question) / (abs(d$question) + abs(d$residual))), # same, computed country by country then averaged
             var_share_question = cov_share(d$gap, d$question), var_share_residual = cov_share(d$gap, d$residual),
             mean_abs_gap = mean(abs(d$gap)), mean_abs_residual = mean(abs(d$residual)),
             rmse_prediction_gallup = sqrt(mean((d$gallup_mean - (d$wvs_mean - d$question))^2)), rmse_naive = sqrt(mean((d$gallup_mean - (d$wvs_mean - mean(d$gap)))^2)),
             mean_gap_sat = mean(d$gap_sat), mean_question_sat = mean(d$question_sat), var_share_question_sat = cov_share(d$gap_sat, d$question_sat),
             sd_gap = sd(d$gap), sd_question = sd(d$question), sd_residual = sd(d$residual), cor_gap_question = cor(d$gap, d$question),
             slope_gallup = slope(d$gallup_mean, d$log_gdp_past), slope_wvs = slope(d$wvs_mean, d$log_gdp_past),
             slope_fabre_ladder = slope(d$mean_gallup_0, d$log_gdp_2025), slope_fabre_satisfaction = slope(d$mean_wvs_1, d$log_gdp_2025),
             slope_diff_past = slope(d$gallup_mean - d$wvs_mean, d$log_gdp_past), slope_diff_fabre = slope(d$mean_gallup_0 - d$mean_wvs_1, d$log_gdp_2025),
             slope_diff_in_diff = slope(d$gallup_mean - d$wvs_mean, d$log_gdp_past) - slope(d$mean_gallup_0 - d$mean_wvs_1, d$log_gdp_2025), # part of the Gallup-WVS difference in income gradients not due to the question
             slope_fabre_ladder_pooled = slope(d$mean_ladder, d$log_gdp_2025), slope_fabre_satisfaction_pooled = slope(d$mean_satisfaction, d$log_gdp_2025), slope_fabre_all = slope(d$mean_all, d$log_gdp_2025),
             # R² of log GDP (predictive capacity): past data vs. Fabre (2025), original variants and wordings pooled over both scales
             r2_gallup = r2(d$gallup_mean, d$log_gdp_past), r2_wvs = r2(d$wvs_mean, d$log_gdp_past), r2_fabre_ladder = r2(d$mean_gallup_0, d$log_gdp_2025), r2_fabre_satisfaction = r2(d$mean_wvs_1, d$log_gdp_2025),
             r2_fabre_ladder_pooled = r2(d$mean_ladder, d$log_gdp_2025), r2_fabre_satisfaction_pooled = r2(d$mean_satisfaction, d$log_gdp_2025), r2_fabre_all = r2(d$mean_all, d$log_gdp_2025),
             r2_diff_past = r2(d$gallup_mean, d$log_gdp_past) - r2(d$wvs_mean, d$log_gdp_past), r2_diff_fabre = r2(d$mean_gallup_0, d$log_gdp_2025) - r2(d$mean_wvs_1, d$log_gdp_2025),
             r2_diff_fabre_pooled = r2(d$mean_ladder, d$log_gdp_2025) - r2(d$mean_satisfaction, d$log_gdp_2025),
             r2_diff_in_diff = (r2(d$gallup_mean, d$log_gdp_past) - r2(d$wvs_mean, d$log_gdp_past)) - (r2(d$mean_gallup_0, d$log_gdp_2025) - r2(d$mean_wvs_1, d$log_gdp_2025)),
             r2_diff_in_diff_pooled = (r2(d$gallup_mean, d$log_gdp_past) - r2(d$wvs_mean, d$log_gdp_past)) - (r2(d$mean_ladder, d$log_gdp_2025) - r2(d$mean_satisfaction, d$log_gdp_2025)))
  stats <- c(stats, share_r2_wording = unname(stats["r2_diff_fabre"] / stats["r2_diff_past"]), share_r2_wording_pooled = unname(stats["r2_diff_fabre_pooled"] / stats["r2_diff_past"])) # share of the Gallup-WVS difference in R² reproduced by the wording
  # Added for the revision: crossed variants, wording effect on R² within each scale, wording x scale interaction on R², difference in pooled slopes
  stats <- c(stats, r2_fabre_ladder_one_ten = r2(d$mean_gallup_1, d$log_gdp_2025), r2_fabre_satisfaction_zero_ten = r2(d$mean_wvs_0, d$log_gdp_2025),
             r2_diff_fabre_zero_ten = r2(d$mean_gallup_0, d$log_gdp_2025) - r2(d$mean_wvs_0, d$log_gdp_2025), r2_diff_fabre_one_ten = r2(d$mean_gallup_1, d$log_gdp_2025) - r2(d$mean_wvs_1, d$log_gdp_2025),
             r2_wording_x_scale = (r2(d$mean_gallup_0, d$log_gdp_2025) - r2(d$mean_wvs_0, d$log_gdp_2025)) - (r2(d$mean_gallup_1, d$log_gdp_2025) - r2(d$mean_wvs_1, d$log_gdp_2025)),
             slope_diff_fabre_pooled = slope(d$mean_ladder - d$mean_satisfaction, d$log_gdp_2025), # ladder minus satisfaction, both scales pooled (0-10 equivalent)
             slope_diff_gallup_fabre_ladder = slope(d$gallup_mean, d$log_gdp_past) - slope(d$mean_gallup_0, d$log_gdp_2025), # same question (ladder 0-10), different samples
             slope_diff_wvs_fabre_satisfaction = slope(d$wvs_mean, d$log_gdp_past) - slope(d$mean_wvs_1, d$log_gdp_2025)) # same question (satisfaction 1-10), different samples
  stats
}

#' Decomposition of the Gallup/WVS gap: country-level table and statistics
#' @inheritParams decomposition_table
#' @return List with the country-level table and summary statistics.
decomposition <- function(fabre_df, wvs_df, gallup_df) { d <- decomposition_table(fabre_df, wvs_df, gallup_df); list(table = d, stats = decomposition_stats(d)) }
gdp_ten <- add_gdp(wvs_year |> transmute(code, year = year_wvs)) |> transmute(code, log_gdp_past = log10(gdp_ppp)) |>
  left_join(add_gdp(data.frame(code = fabre_countries, year = 2025L)) |> transmute(code, log_gdp_2025 = log10(gdp_ppp)), by = "code")
decomp <- decomposition(fabre, wvs_fabre, gallup_fabre_counts)

# Bootstrap: resample Fabre respondents within country x variant, WVS respondents within country, Gallup answers (multinomial) within country
#' Indices of a stratified bootstrap sample (resampling with replacement within each stratum)
#' @param strata Vector of strata. @return Vector of row indices.
stratified_sample <- function(strata) unlist(lapply(split(seq_along(strata), strata), function(i) i[sample.int(length(i), length(i), replace = TRUE)]), use.names = FALSE)
boot_tables <- lapply(1:n_bootstrap, function(b) { # country-level tables of each replication, kept for the two-stage bootstrap of Section 3.5
  fb <- fabre[stratified_sample(paste(fabre$code, fabre$variant)), ]
  wb <- wvs_fabre[stratified_sample(wvs_fabre$code), ]
  gb <- gallup_fabre_counts; m <- as.matrix(gb[, paste0("s", 0:10)])
  gb[, paste0("s", 0:10)] <- t(apply(m, 1, function(x) rmultinom(1, sum(x), x / sum(x))))
  decomposition_table(fb, wb, gb) })
boot_stats <- t(sapply(boot_tables, decomposition_stats))
decomp_ci <- apply(boot_stats, 2, quantile, c(0.025, 0.975), na.rm = TRUE)
print(round(rbind(estimate = decomp$stats, decomp_ci), 3))

country_table <- decomp$table |> left_join(wvs_year, by = "code") |> left_join(gallup_year |> select(code, year_gallup), by = "code") |> left_join(wvs_mode, by = "code") |>
  mutate(country = country_of_iso3[code]) |> arrange(desc(gap))
write.csv(country_table, paste0(tables_folder, "decomposition_by_country.csv"), row.names = FALSE)
write_latex_table(country_table |> transmute(country, years = paste0(year_wvs, if_else(year_gallup != year_wvs, paste0(" (", year_gallup, ")"), "")), wvs_mode, gallup_mean, wvs_mean, gap,
                                             mean_gallup_0, mean_wvs_1, question, residual),
                  "decomposition_by_country.tex", header = "Country & Year WVS/EVS (Gallup) & Survey: mode & Gallup & WVS/EVS & Gap $D$ & Eval. 0--10 & Satisf. 1--10 & Question effect $Q$ & Residual $R$ \\\\ & & & (1) & (2) & (2)$-$(1) & (3) & (4) & (4)$-$(3) & $D-Q$",
                  align = "lllccccccc")
#' Point estimate of a decomposition statistic and its bootstrap 95% CI, formatted for LaTeX
#' @param s Statistic name. @param digits Digits. @return Character vector: estimate, CI.
fmt_estimate_ci <- function(s, digits = 2) { f <- function(v) latex_minus(formatC(v, format = "f", digits = digits)); c(f(decomp$stats[s]), paste0("[", f(decomp_ci[1, s]), "; ", f(decomp_ci[2, s]), "]")) }
summary_rows <- c("Mean gap $D$ (WVS $-$ Gallup)" = "mean_gap", "Mean question effect $Q$ (life satisfaction 1--10 $-$ life evaluation 0--10)" = "mean_question", "Mean residual $R = D - Q$ (samples, mode, context)" = "mean_residual",
                  "Share of mean gap due to question ($\\bar Q/\\bar D$)" = "share_level_question", "Share of gross level difference due to question ($|\\bar Q|/(|\\bar Q|+|\\bar R|)$)" = "share_abs_question",
                  "Share of cross-country variance of $D$ due to $Q$ ($\\mathrm{cov}(D,Q)/\\mathrm{var}(D)$)" = "var_share_question", "Correlation between $D$ and $Q$" = "cor_gap_question",
                  "Mean absolute gap $|D|$" = "mean_abs_gap", "Mean absolute residual $|R|$" = "mean_abs_residual",
                  "Mean gap, share answering 6--10" = "mean_gap_sat", "Mean question effect, share answering 6--10" = "mean_question_sat", "Variance share due to $Q$, share answering 6--10" = "var_share_question_sat")
decomp_summary <- data.frame(statistic = names(summary_rows), t(sapply(summary_rows, fmt_estimate_ci)), row.names = NULL)
write_latex_table(decomp_summary, "decomposition_summary.tex", header = "Statistic & Estimate & 95\\% bootstrap CI", align = "lcc", midrule_before = c(4, 6, 10))
for (s in names(decomp$stats)) add_number(paste0("decomp", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), decomp$stats[s], 2)
for (s in c("share_r2_wording", "share_r2_wording_pooled", "share_abs_question", "var_share_question", "var_share_residual")) { name <- gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s))) # shares of the R² difference in percent
  add_number(paste0("decomp", name, "Pct"), decomp$stats[s], 2, percent = TRUE); add_number(paste0("decompLow", name, "Pct"), decomp_ci[1, s], 2, percent = TRUE); add_number(paste0("decompHigh", name, "Pct"), decomp_ci[2, s], 2, percent = TRUE) }
for (s in c("mean_gap", "mean_question", "mean_residual", "var_share_question", "share_level_question", "cor_gap_question", "share_abs_question", "share_abs_question_country",
            grep("^r2_|^share_r2", names(decomp$stats), value = TRUE))) {
  add_number(paste0("decompLow", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), decomp_ci[1, s], 2)
  add_number(paste0("decompHigh", gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))), decomp_ci[2, s], 2) }
add_number("nDecompCountries", nrow(decomp$table), 0)
# Japan: the largest country-specific deviation with the satisfaction question (lowest mean, far below the other countries)
jpn <- decomp$table |> filter(code == "JPN"); others <- decomp$table |> filter(code != "JPN")
add_number("meanSatisfactionJPN", jpn$mean_wvs_1, 2); add_number("meanLadderJPN", jpn$mean_gallup_0, 2)
add_number("gapSatisfactionJPN", min(others$mean_wvs_1) - jpn$mean_wvs_1, 1); add_number("gapLadderJPN", min(others$mean_gallup_0) - jpn$mean_gallup_0, 1)
# Sensitivity of the share of the Gallup-WVS R² difference due to wording to Japan (the largest country-specific deviation)
no_jpn <- decomposition(fabre |> filter(code != "JPN"), wvs_fabre |> filter(code != "JPN"), gallup_fabre_counts |> filter(code != "JPN"))$stats
add_number("shareRtwoWordingPooledNoJPN", no_jpn["share_r2_wording_pooled"], 2, percent = TRUE); add_number("RtwoGallupNoJPN", no_jpn["r2_gallup"], 2)
# Robustness: only countries where Gallup and WVS are observed the same year; only countries with a recent WVS (2017+)
same_year_codes <- gallup_year$code[gallup_year$year_gallup == gallup_year$year_wvs]
recent_codes <- wvs_year$code[wvs_year$year_wvs >= 2017]
decomp_same_year <- decomposition(fabre |> filter(code %in% same_year_codes), wvs_fabre |> filter(code %in% same_year_codes), gallup_fabre_counts |> filter(code %in% same_year_codes))$stats
decomp_recent <- decomposition(fabre |> filter(code %in% recent_codes), wvs_fabre |> filter(code %in% recent_codes), gallup_fabre_counts |> filter(code %in% recent_codes))$stats
print(round(rbind(same_year = decomp_same_year, recent = decomp_recent), 3))
add_number("nSameYear", length(same_year_codes), 0); add_number("nRecent", length(recent_codes), 0)
add_number("varShareQuestionSameYear", decomp_same_year["var_share_question"], 2); add_number("varShareQuestionRecent", decomp_recent["var_share_question"], 2)
add_number("shareLevelQuestionSameYear", decomp_same_year["share_level_question"], 2); add_number("shareLevelQuestionRecent", decomp_recent["share_level_question"], 2)

# Income gradient across the 10 countries: past data (Gallup, WVS/EVS, same year) vs. new data (Fabre 2025, 4 variants)
ten <- decomp$table |> mutate(region = region5_of(code)) # GDP (log_gdp_past, log_gdp_2025) already joined in decomposition()
ten_series <- list(c("Gallup (life evaluation 0--10)", "gallup_mean", "log_gdp_past", "r2_gallup"), c("WVS/EVS (life satisfaction 1--10)", "wvs_mean", "log_gdp_past", "r2_wvs"),
                   c("\\newsurvey: life evaluation 0--10", "mean_gallup_0", "log_gdp_2025", "r2_fabre_ladder"), c("\\newsurvey: life evaluation 1--10", "mean_gallup_1", "log_gdp_2025", NA),
                   c("\\newsurvey: life satisfaction 0--10", "mean_wvs_0", "log_gdp_2025", NA), c("\\newsurvey: life satisfaction 1--10", "mean_wvs_1", "log_gdp_2025", "r2_fabre_satisfaction"),
                   c("\\newsurvey: life evaluation, both scales", "mean_ladder", "log_gdp_2025", "r2_fabre_ladder_pooled"), c("\\newsurvey: life satisfaction, both scales", "mean_satisfaction", "log_gdp_2025", "r2_fabre_satisfaction_pooled"),
                   c("\\newsurvey: all four variants", "mean_all", "log_gdp_2025", "r2_fabre_all"))
ten_table <- bind_rows(lapply(ten_series, function(v) {
  model <- lm(as.formula(paste(v[2], "~", v[3])), data = ten)
  lmg <- income_vs_region(ten |> mutate(log_x = .data[[v[3]]]), v[2], "log_x", cv = FALSE)
  ci <- if (is.na(v[4])) "" else paste0("[", paste(latex_minus(formatC(decomp_ci[, v[4]], format = "f", digits = 2)), collapse = "; "), "]")
  data.frame(series = v[1], r2_income = lmg$r2_income, r2_ci = ci, slope = coef(model)[2], se = sqrt(vcovHC(model, type = "HC1")[2, 2]), r2_region = lmg$r2_region, share_income = lmg$share_income) }))
print(ten_table)
fabre_scatter <- fabre_means(fabre) |> left_join(gdp_ten, by = "code") |>
  mutate(wording = ifelse(grepl("gallup", variant), "Life evaluation (Gallup wording)", "Life satisfaction (WVS wording)"), scale = ifelse(grepl("_0$", variant), "0-10", "1-10"))
p_fabre_scatter <- ggplot(fabre_scatter, aes(x = 10^log_gdp_2025, y = mean, color = wording, shape = scale, label = code)) + geom_point(size = 2.5) +
  geom_smooth(aes(group = interaction(wording, scale), linetype = scale), method = "lm", se = FALSE, linewidth = 0.4, formula = y ~ x) +
  geom_text_repel(seed = 1, max.time = Inf, max.iter = 10000, size = 2, show.legend = FALSE, max.overlaps = 30) + scale_x_log10(labels = scales::label_comma()) +
  scale_color_manual(values = c("#1f78b4", "#e6550d"), name = NULL) + scale_shape_manual(values = c(16, 2), name = "Scale") + scale_linetype_manual(values = c(1, 2), name = "Scale") +
  labs(x = "GDP per capita, PPP (constant 2021 $, log scale), 2025", y = "Mean answer (native scale), 2025 survey") + theme_minimal() + theme(legend.position = "bottom")
save_figure(p_fabre_scatter, "fabre_mean_vs_gdp_ppp", width = 7, height = 4.5)
ten_bold <- matrix(FALSE, nrow(ten_table), ncol(ten_table)); ten_bold[, ncol(ten_table)] <- ten_table$share_income > 0.5
# Labels of the new survey use the LaTeX macro \newsurvey ("Fabre (2025)", or "New survey (2025)" in anonymized versions)
write_latex_table(ten_table, "ten_countries.tex", bold = ten_bold, header = "Data & $R^2$ income & 95\\% CI & Slope on $\\log_{10}$ GDP & s.e. & $R^2$ region & Share due to income", align = "lcccccc", midrule_before = c(3, 7))
# Journal of Economic Psychology version: one regression per column, with significance stars (overwrites the copy without bold written above)
ten_p <- sapply(ten_series, function(v) { model <- lm(as.formula(paste(v[2], "~", v[3])), data = ten); coeftest(model, vcov = vcovHC(model, type = "HC1"))[2, 4] })
for (i in seq_along(ten_p)) add_p(paste0("pSlopeTen", c("Gallup", "WVS", "FabreLadder", "FabreLadderOneTen", "FabreSatisfactionZeroTen", "FabreSatisfaction", "FabreLadderPooled", "FabreSatisfactionPooled", "FabreAll")[i]), ten_p[i])
ten_row <- function(label, x) paste(paste(c(label, x), collapse = " & "), "\\\\")
ten_number <- function(x) latex_minus(formatC(x, format = "f", digits = 2))
writeLines(c("\\begin{tabular}{lccccccccc}", "\\toprule",
             "& \\multicolumn{2}{c}{Past data} & \\multicolumn{7}{c}{\\newsurvey} \\\\ \\cmidrule(lr){2-3} \\cmidrule(lr){4-10}",
             ten_row("Data", c("Gallup", "WVS/EVS", rep("", 7))),
             ten_row("Question", break_header(c("Eval. (0--10)", "Satisf. (1--10)", "Eval. (0--10)", "Eval. (1--10)", "Satisf. (0--10)", "Satisf. (1--10)", "Eval. (both scales)", "Satisf. (both scales)", "All four variants"))),
             ten_row("", paste0("(", 1:9, ")")), "\\midrule",
             ten_row("$\\log_{10}$ GDP p.c. (PPP)", with_stars(ten_table$slope, ten_p, 2)), ten_row("", paste0("(", formatC(ten_table$se, format = "f", digits = 2), ")")),
             ten_row("Observations (countries)", rep(nrow(ten), 9)), ten_row("$R^2$", ten_number(ten_table$r2_income)), ten_row("95\\% CI of $R^2$", gsub("; ", ";\\\\\\\\", paste0("\\makecell{", ten_table$r2_ci, "}"))),
             "\\midrule", ten_row("$R^2$ region", ten_number(ten_table$r2_region)), ten_row("Share due to income", ten_number(ten_table$share_income)), "\\bottomrule", "\\end{tabular}"),
           paste0(tables_folder, "ten_countries_joep.tex"))
add_number("slopeTenGallup", ten_table$slope[1], 2); add_number("slopeTenWVS", ten_table$slope[2], 2)
add_number("slopeTenFabreLadder", ten_table$slope[3], 2); add_number("slopeTenFabreSatisfaction", ten_table$slope[6], 2)
add_number("RtwoTenGallup", ten_table$r2_income[1], 2); add_number("RtwoTenWVS", ten_table$r2_income[2], 2)
add_number("RtwoTenFabreLadder", ten_table$r2_income[3], 2); add_number("RtwoTenFabreSatisfaction", ten_table$r2_income[6], 2)
add_number("slopeTenFabreLadderPooled", ten_table$slope[7], 2); add_number("slopeTenFabreSatisfactionPooled", ten_table$slope[8], 2); add_number("slopeTenFabreAll", ten_table$slope[9], 2)
add_number("RtwoTenFabreLadderPooled", ten_table$r2_income[7], 2); add_number("RtwoTenFabreSatisfactionPooled", ten_table$r2_income[8], 2); add_number("RtwoTenFabreAll", ten_table$r2_income[9], 2)
add_number("slopeTenFabreLadderOneTen", ten_table$slope[4], 2); add_number("slopeTenFabreSatisfactionZeroTen", ten_table$slope[5], 2)
add_number("RtwoTenFabreLadderOneTen", ten_table$r2_income[4], 2); add_number("RtwoTenFabreSatisfactionZeroTen", ten_table$r2_income[5], 2)
for (i in seq_len(nrow(ten_table))) add_number(paste0("shareIncomeTen", c("Gallup", "WVS", "FabreLadder", "FabreLadderOneTen", "FabreSatisfactionZeroTen", "FabreSatisfaction", "FabreLadderPooled", "FabreSatisfactionPooled", "FabreAll")[i]), ten_table$share_income[i], 2)
add_number("RtwoRegionTenGallup", ten_table$r2_region[1], 2); add_number("RtwoRegionTenWVS", ten_table$r2_region[2], 2)
for (s in c("slope_diff_past", "slope_diff_fabre", "slope_diff_in_diff")) {
  name <- gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s)))
  add_number(name, decomp$stats[s], 2); add_number(paste0(name, "Low"), decomp_ci[1, s], 2); add_number(paste0(name, "High"), decomp_ci[2, s], 2) }

# Same-period comparison of samples with the same (ladder, 0-10) question: Gallup/WHR 2023-2025 vs. Fabre 2025
gallup_vs_fabre <- fabre_means(fabre) |> filter(variant == "gallup_0") |> inner_join(whr |> filter(year == 2025) |> select(code, whr = satisfied_mean), by = "code") |>
  mutate(sample_effect = whr - mean, country = country_of_iso3[code])
add_number("meanSampleEffectGallup", mean(gallup_vs_fabre$sample_effect), 2)
add_number("corFabreWHR", cor(gallup_vs_fabre$mean, gallup_vs_fabre$whr), 2)
add_number("minSampleEffectGallup", min(gallup_vs_fabre$sample_effect), 2); add_number("maxSampleEffectGallup", max(gallup_vs_fabre$sample_effect), 2)
add_number("meanSampleEffectWVS", mean(decomp$table$sample_wvs), 2)
add_number("meanFabreGallupZero", mean(decomp$table$mean_gallup_0), 2); add_number("meanFabreWVSOne", mean(decomp$table$mean_wvs_1), 2)
add_number("sampleEffectUSWVS", decomp$table$sample_wvs[decomp$table$code == "USA"], 2) # U.S.: WVS 2017 was a web survey, like Fabre (2025)

# Figure: gap, question effect and residual by country
decomp_labels <- c("gap" = "Observed gap D (WVS - Gallup)", "question" = "Question effect Q (2025 survey)", "residual" = "Residual R = D - Q")
decomp_long <- country_table |> select(country, gap, question, residual) |> pivot_longer(-country) |>
  mutate(name = factor(decomp_labels[name], levels = rev(decomp_labels)), # reversed levels: D on top of each group of bars
         country = factor(country, levels = rev(country_table$country)))
p_decomp <- ggplot(decomp_long, aes(x = value, y = country, fill = name)) + geom_col(position = position_dodge(width = 0.8), width = 0.75) + geom_vline(xintercept = 0) +
  scale_fill_manual(values = setNames(c("#e6550d", "#1f78b4", "grey40"), decomp_labels), breaks = unname(decomp_labels), name = NULL) + labs(x = "Difference in mean answer (points, native scales)", y = NULL) +
  theme_minimal() + theme(legend.position = "bottom", text = element_text(size = 10)) + guides(fill = guide_legend(nrow = 1))
save_figure(p_decomp, "decomposition_by_country", width = 7.5, height = 4.5)

# Figure: mean answer by variant and country
fabre_plot <- fabre_means(fabre) |> mutate(country = country_of_iso3[code], variant = c("gallup_0" = "Life evaluation 0-10", "gallup_1" = "Life evaluation 1-10", "wvs_0" = "Life satisfaction 0-10", "wvs_1" = "Life satisfaction 1-10")[variant])
p_variants <- ggplot(fabre_plot, aes(x = mean, y = reorder(country, mean), color = variant, shape = variant)) + geom_point(size = 2.5) +
  scale_color_manual(values = c("#1f78b4", "#a6cee3", "#e6550d", "#fdae6b"), name = NULL) + scale_shape_manual(values = c(16, 1, 17, 2), name = NULL) +
  labs(x = "Mean answer (native scale)", y = NULL) + theme_minimal() + theme(legend.position = "bottom")
save_figure(p_variants, "fabre_variants_by_country", width = 7, height = 4.5)


##### 3.3 Global discrepancy: can wording explain the stronger income gradient in Gallup? #####
common <- inner_join(gallup_main |> select(code, year, gallup = satisfied_mean, gallup_satisfied = satisfied, gdp_ppp, gdp, region),
                     wvs_main |> select(code, year, wvs = satisfied_mean, wvs_satisfied = satisfied), by = c("code", "year")) |>
  mutate(log_gdp_ppp = log10(gdp_ppp), wvs_0_10 = (wvs - 1) * 10 / 9, gap = wvs - gallup)
r2_common <- c(gallup = summary(lm(gallup ~ log_gdp_ppp, common))$r.squared, wvs = summary(lm(wvs ~ log_gdp_ppp, common))$r.squared)
slope_common <- c(gallup = coef(lm(gallup ~ log_gdp_ppp, common))[2], wvs_0_10 = coef(lm(wvs_0_10 ~ log_gdp_ppp, common))[2])
gap_gdp <- lm(gap ~ log_gdp_ppp, common)
# Question effect as a function of GDP, estimated on the 10 Fabre countries (extrapolation outside high-income countries!)
fabre_gdp <- decomp$table |> left_join(add_gdp(data.frame(code = fabre_countries, year = 2024L)) |> select(code, gdp_ppp), by = "code") |> mutate(log_gdp_ppp = log10(gdp_ppp))
question_gdp <- lm(question ~ log_gdp_ppp, fabre_gdp)
common$wvs_adjusted <- common$wvs - predict(question_gdp, common) # WVS satisfaction converted into ladder-equivalent answers with the predicted question effect
r2_adjusted <- summary(lm(wvs_adjusted ~ log_gdp_ppp, common))$r.squared
share_by_income <- function(y) { r <- income_vs_region(make_income_vars(common), y, "log_gdp_ppp", cv = FALSE); c(r2_income = r$r2_income, r2_region = r$r2_region, share_income = r$share_income) }
common_shares <- rbind(Gallup = share_by_income("gallup"), WVS = share_by_income("wvs"))
print(r2_common); print(slope_common); print(summary(gap_gdp)$coefficients); print(coef(question_gdp)); print(r2_adjusted); print(common_shares)
add_number("nCommon", nrow(common), 0); add_number("nCommonCountries", length(unique(common$code)), 0)
add_number("RtwoCommonGallup", r2_common["gallup"], 2); add_number("RtwoCommonWVS", r2_common["wvs"], 2)
add_number("slopeCommonGallup", slope_common[1], 2); add_number("slopeCommonWVS", slope_common[2], 2)
add_number("slopeGapGDP", coef(gap_gdp)[2], 2); add_number("seSlopeGapGDP", sqrt(vcovCL(gap_gdp, cluster = ~code)[2, 2]), 2)
add_number("RtwoGapGDP", summary(gap_gdp)$r.squared, 2)
add_number("slopeQuestionGDP", coef(question_gdp)[2], 2); add_number("seSlopeQuestionGDP", summary(question_gdp)$coefficients[2, 2], 2)
add_number("RtwoAdjustedWVS", r2_adjusted, 2)
add_number("shareIncomeCommonGallup", common_shares["Gallup", "share_income"], 2, percent = TRUE); add_number("shareIncomeCommonWVS", common_shares["WVS", "share_income"], 2, percent = TRUE)
# Fitted line with a 95% confidence band based on standard errors clustered by country (the default band of geom_smooth assumes independent observations)
gap_grid <- data.frame(log_gdp_ppp = seq(min(common$log_gdp_ppp), max(common$log_gdp_ppp), length.out = 100))
gap_X <- model.matrix(~ log_gdp_ppp, gap_grid); gap_se <- sqrt(rowSums((gap_X %*% vcovCL(gap_gdp, cluster = ~code)) * gap_X))
gap_grid <- gap_grid |> mutate(gdp_ppp = 10^log_gdp_ppp, fit = as.vector(gap_X %*% coef(gap_gdp)), low = fit - qnorm(0.975) * gap_se, high = fit + qnorm(0.975) * gap_se)
p_common <- ggplot(common, aes(x = gdp_ppp, y = gap)) + geom_hline(yintercept = 0, color = "grey") + geom_point(aes(color = region, shape = region)) +
  geom_ribbon(data = gap_grid, aes(x = gdp_ppp, ymin = low, ymax = high), inherit.aes = FALSE, alpha = 0.2) + geom_line(data = gap_grid, aes(x = gdp_ppp, y = fit), inherit.aes = FALSE, linewidth = 0.5) + geom_text_repel(seed = 1, max.time = Inf, max.iter = 10000, aes(color = region, label = paste0(code, substr(year, 3, 4))), size = 1.8, show.legend = FALSE, max.overlaps = 20) +
  scale_x_log10(labels = scales::label_comma()) + scale_color_manual(values = region_colors) + scale_shape_manual(values = region_shapes) +
  labs(x = "GDP per capita, PPP (constant 2021 $, log scale)", y = "WVS life satisfaction minus Gallup life evaluation", color = NULL, shape = NULL) +
  theme_minimal() + theme(legend.position = "bottom", text = element_text(size = 9))
save_figure(p_common, "gap_gallup_wvs_vs_gdp", width = 7, height = 4.5)


##### 3.4 Representativeness of WVS/EVS samples #####
# (i) External criteria: sample shares vs. population benchmarks (World Bank WDI, downloaded 2026-09-29 and frozen):
#     tertiary education among adults 25+ (UNESCO UIS "at least short-cycle tertiary", or Barro-Lee complete + incomplete tertiary),
#     urban population share (national definitions), share aged 65+ among the population 15+.
# (ii) Internal criterion (Sodeur 1997; Kohler 2007): among married or cohabiting respondents, women should make up about 50%
#     (both spouses belong to the target population; polygamy and same-sex couples cause small deviations).
# (iii) Does over-representation predict the Gallup-WVS gap? Does reweighting WVS samples to the education benchmark steepen the income gradient?
benchmark_vintage <- "2026-09-29"
bench_uis <- get_wdi("SE.TER.CUAT.ST.ZS", vintage = benchmark_vintage)
bench_bl <- inner_join(get_wdi("BAR.TER.CMPT.25UP.ZS", source = 12, vintage = benchmark_vintage), get_wdi("BAR.TER.ICMP.25UP.ZS", source = 12, vintage = benchmark_vintage), by = c("code", "year")) |>
  transmute(code, year, value = value.x + value.y)
bench_urban <- get_wdi("SP.URB.TOTL.IN.ZS", vintage = benchmark_vintage)
bench_old <- inner_join(get_wdi("SP.POP.65UP.TO.ZS", vintage = benchmark_vintage), get_wdi("SP.POP.0014.TO.ZS", vintage = benchmark_vintage), by = c("code", "year")) |>
  transmute(code, year, value = 100 * value.x / (100 - value.y)) # share aged 65+ among the population aged 15+

#' Value of a benchmark series in a given country-year: exact year, else linear interpolation between the closest surrounding years
#' (each at most max_gap years away), else the closest year at most max_gap years away
#' @param series Data frame (code, year, value). @param codes ISO3 codes. @param years Years. @param max_gap Maximal distance in years.
#' @return Numeric vector (in the unit of the series).
benchmark_at <- function(series, codes, years, max_gap = 3) sapply(seq_along(codes), function(i) {
  s <- series[series$code == codes[i], ]
  if (!nrow(s)) return(NA_real_)
  if (years[i] %in% s$year) return(s$value[s$year == years[i]][1])
  before <- s[s$year < years[i] & s$year >= years[i] - max_gap, ]; after <- s[s$year > years[i] & s$year <= years[i] + max_gap, ]
  if (nrow(before) && nrow(after)) { b <- before[which.max(before$year), ]; a <- after[which.min(after$year), ]; return(b$value + (a$value - b$value) * (years[i] - b$year) / (a$year - b$year)) }
  near <- rbind(before, after)
  if (nrow(near)) near$value[which.min(abs(near$year - years[i]))] else NA_real_ })

composition <- wvs |> mutate(married = marital %in% 1:2) |> group_by(code, year, wave, study) |> summarise(
  tertiary = wmean(education[age >= 25] == 3, weight[age >= 25]), tertiary_unweighted = mean(education[age >= 25] == 3, na.rm = TRUE),
  urban = if (all(is.na(habitat))) NA_real_ else wmean(ifelse(is.na(habitat), NA, habitat %in% 1:2), weight), # urban or peri-urban
  old = wmean(age >= 65, weight), female_married = mean(sex[married] == 2, na.rm = TRUE), n_married = sum(married & !is.na(sex)),
  satisfied_mean = wmean(satisfaction, weight)) |> ungroup() |>
  mutate(across(c(tertiary, tertiary_unweighted, urban, old, female_married), ~ ifelse(is.nan(.x), NA, .x)))
code_benchmark <- ifelse(composition$code %in% names(gdp_proxy), gdp_proxy[composition$code], composition$code)
composition <- composition |> mutate(
  bench_tertiary = coalesce(benchmark_at(bench_uis, code_benchmark, year, 3), benchmark_at(bench_bl, code_benchmark, year, 5)) / 100,
  bench_urban = benchmark_at(bench_urban, code_benchmark, year, 1) / 100, bench_old = benchmark_at(bench_old, code_benchmark, year, 1) / 100,
  bias_tertiary = log(pmax(tertiary, 0.005) / bench_tertiary), bias_urban = log(pmax(urban, 0.005) / bench_urban), bias_old = log(pmax(old, 0.005) / bench_old),
  gender_deviation = female_married - 0.5, gender_z = gender_deviation / sqrt(0.25 / n_married), gender_flag = abs(gender_z) > 1.96) |>
  add_gdp() |> mutate(log_gdp_ppp = log10(gdp_ppp), income_group = cut(gdp_ppp, c(0, 10000, 30000, Inf), labels = c("low", "middle", "high")))
composition$urban[is.na(composition$bench_urban)] <- NA
write.csv(composition, paste0(tables_folder, "wvs_sample_composition.csv"), row.names = FALSE)

#' Summary of a sample-bias measure across WVS/EVS surveys
#' @param v Name of the bias variable (log ratio sample/benchmark, or deviation). @param ratio If TRUE, medians are reported as ratios exp(median log ratio).
#' @return One-row data frame.
bias_summary <- function(v, ratio = TRUE) {
  d <- composition[!is.na(composition[[v]]) & is.finite(composition[[v]]) & !is.na(composition$gdp_ppp), ]
  f <- if (ratio) exp else identity
  data.frame(n = nrow(d), median_all = f(median(d[[v]])), median_low = f(median(d[[v]][d$income_group == "low"])), median_middle = f(median(d[[v]][d$income_group == "middle"])),
             median_high = f(median(d[[v]][d$income_group == "high"])), cor_gdp = cor(d[[v]], d$log_gdp_ppp))
}
bias_table <- bind_rows(cbind(measure = "Tertiary education, 25+ (ratio sample/benchmark)", bias_summary("bias_tertiary")),
                        cbind(measure = "Urban (ratio sample/benchmark)", bias_summary("bias_urban")),
                        cbind(measure = "Aged 65+ (ratio sample/benchmark)", bias_summary("bias_old")),
                        cbind(measure = "Women among married respondents $-$ 0.5", bias_summary("gender_deviation", ratio = FALSE)))
print(bias_table)
write_latex_table(bias_table |> mutate(n = as.character(n)), "sample_representativeness.tex", digits = 2,
                  header = "Measure & Surveys & \\multicolumn{4}{c}{Median} & Correlation \\\\ & & All & GDP $<$ 10k & 10--30k & $>$ 30k & with log GDP", align = "lcccccc")

# Does the WVS over-representation of educated respondents predict the Gallup-WVS gap?
gap_composition <- composition |> inner_join(gallup_main |> select(code, year, gallup = satisfied_mean), by = c("code", "year")) |> mutate(gap = satisfied_mean - gallup) # WVS minus Gallup, as in Section 3.2
gap_models <- list(gdp = feols(gap ~ log_gdp_ppp, gap_composition |> filter(is.finite(bias_tertiary)), cluster = ~code),
                   tertiary = feols(gap ~ log_gdp_ppp + bias_tertiary, gap_composition |> filter(is.finite(bias_tertiary)), cluster = ~code),
                   gender = feols(gap ~ log_gdp_ppp + bias_tertiary + gender_deviation, gap_composition |> filter(is.finite(bias_tertiary)), cluster = ~code))
print(etable(gap_models))

# Reweighting WVS/EVS samples to the benchmark share of tertiary-educated adults (25+), then recomputing the income gradient
reweighted <- wvs |> inner_join(composition |> filter(!is.na(bench_tertiary), !is.na(tertiary), tertiary > 0, tertiary < 1) |> select(code, year, wave, study, tertiary, bench_tertiary), by = c("code", "year", "wave", "study")) |>
  mutate(weight_edu = ifelse(!is.na(age) & age >= 25 & !is.na(education), weight * ifelse(education == 3, bench_tertiary / tertiary, (1 - bench_tertiary) / (1 - tertiary)), weight)) |>
  group_by(code, year, wave, study) |> summarise(raw = wmean(satisfaction, weight), edu_adjusted = wmean(satisfaction, weight_edu)) |> ungroup() |> add_gdp() |> mutate(log_gdp_ppp = log10(gdp_ppp))
r2_raw <- summary(lm(raw ~ log_gdp_ppp, reweighted))$r.squared; r2_adj <- summary(lm(edu_adjusted ~ log_gdp_ppp, reweighted))$r.squared
slope_raw <- coef(lm(raw ~ log_gdp_ppp, reweighted))[2]; slope_adj <- coef(lm(edu_adjusted ~ log_gdp_ppp, reweighted))[2]
reweighted_common <- reweighted |> inner_join(gallup_main |> select(code, year, gallup = satisfied_mean), by = c("code", "year"))
r2_common_raw <- summary(lm(raw ~ log_gdp_ppp, reweighted_common))$r.squared; r2_common_adj <- summary(lm(edu_adjusted ~ log_gdp_ppp, reweighted_common))$r.squared
r2_common_gallup <- summary(lm(gallup ~ log_gdp_ppp, reweighted_common))$r.squared
print(c(r2_raw = r2_raw, r2_adj = r2_adj, slope_raw = slope_raw, slope_adj = slope_adj, r2_common_raw = r2_common_raw, r2_common_adj = r2_common_adj, r2_common_gallup = r2_common_gallup))
tertiary_row <- bias_table[1, ]; urban_row <- bias_table[2, ]; old_row <- bias_table[3, ]; gender_row <- bias_table[4, ]
add_number("nCompositionSurveys", tertiary_row$n, 0)
add_number("ratioTertiaryAll", tertiary_row$median_all, 2); add_number("ratioTertiaryLow", tertiary_row$median_low, 2); add_number("ratioTertiaryHigh", tertiary_row$median_high, 2)
add_number("corTertiaryGDP", tertiary_row$cor_gdp, 2)
add_number("nUrbanSurveys", urban_row$n, 0); add_number("ratioUrbanAll", urban_row$median_all, 2); add_number("ratioUrbanLow", urban_row$median_low, 2); add_number("ratioUrbanHigh", urban_row$median_high, 2)
add_number("ratioOldAll", old_row$median_all, 2); add_number("ratioOldLow", old_row$median_low, 2); add_number("ratioOldHigh", old_row$median_high, 2)
add_number("medianGenderDeviation", 100 * gender_row$median_all, 1); add_number("shareGenderFlag", mean(composition$gender_flag, na.rm = TRUE), 2, percent = TRUE)
add_number("shareGenderFlagLow", mean(composition$gender_flag[composition$income_group == "low"], na.rm = TRUE), 2, percent = TRUE)
add_number("shareGenderFlagHigh", mean(composition$gender_flag[composition$income_group == "high"], na.rm = TRUE), 2, percent = TRUE)
add_number("coefTertiaryGap", coef(gap_models$tertiary)["bias_tertiary"], 2); add_number("seTertiaryGap", se(gap_models$tertiary)["bias_tertiary"], 2)
add_p("pTertiaryGap", pvalue(gap_models$tertiary)["bias_tertiary"]); add_p("pGenderGap", pvalue(gap_models$gender)["gender_deviation"])
add_number("nGapComposition", nobs(gap_models$tertiary), 0)
add_number("RtwoWVSraw", r2_raw, 2); add_number("RtwoWVSeduAdj", r2_adj, 2); add_number("slopeWVSraw", slope_raw, 2); add_number("slopeWVSeduAdj", slope_adj, 2)
add_number("RtwoCommonWVSraw", r2_common_raw, 2); add_number("RtwoCommonWVSeduAdj", r2_common_adj, 2); add_number("RtwoCommonGallupSub", r2_common_gallup, 2)
add_number("nReweighted", nrow(reweighted), 0); add_number("nReweightedCommon", nrow(reweighted_common), 0)
p_tertiary <- ggplot(composition |> filter(is.finite(bias_tertiary), !is.na(gdp_ppp)) |> mutate(region = region5_of(code)), aes(x = gdp_ppp, y = exp(bias_tertiary), color = region, shape = region)) +
  geom_hline(yintercept = 1, color = "grey") + geom_point() + scale_x_log10(labels = scales::label_comma()) + scale_y_log10() +
  scale_color_manual(values = region_colors) + scale_shape_manual(values = region_shapes) +
  labs(x = "GDP per capita, PPP (constant 2021 $, log scale)", y = "Share of tertiary-educated (25+): WVS/EVS sample / benchmark (log scale)", color = NULL, shape = NULL) +
  theme_minimal() + theme(legend.position = "bottom", text = element_text(size = 9))
save_figure(p_tertiary, "wvs_tertiary_bias_vs_gdp", width = 7, height = 4.5)


##### 3.5 Revision: country-level inference, Gallup weights, functional form, sample counts #####
# Added for the revision that follows the review at the Journal of Economic Psychology (papers/submission/real_review_jep.md).
# SUMMARY OF THE LOGIC
# (a) Ten-country comparison (Table "ten countries"): the respondent bootstrap of Section 3.2 treats the ten countries as given. Here, countries are
#     the sampling unit: (i) country bootstrap (the ten countries resampled with replacement, country means fixed); (ii) two-stage bootstrap
#     (countries resampled, then respondents within countries: each replication of Section 3.2 combined with a country draw); (iii) leave-one-
#     country-out; (iv) exact swap test of the difference in R² between two question variants (under the null hypothesis that the two variants
#     are exchangeable within each country once their average level is removed, all 2^10 swaps are equally likely); (v) HC3 standard errors.
# (b) Gallup distributions are unweighted: check with the weighted means of the World Happiness Report (WHR), and symmetric check with
#     unweighted WVS means.
# (c) Samples: WVS and Gallup, all country-years vs. last observation per country, with country-bootstrap confidence intervals.
# (d) Bootstrap standard errors (countries resampled, with all their country-years) of every cell of the tables of R² and LMG shares.
# (e) Functional form: generalized additive models (GAMs) of national well-being on log GDP, in and out of sample.
# (f) Exact sample counts and matching of survey years, reported in the papers.
saved_seed_revision <- .Random.seed; set.seed(20261204) # separate random stream: the results of the previous sections are unchanged
ci_95 <- function(x) quantile(x, c(0.025, 0.975), na.rm = TRUE)
fmt2 <- function(x, digits = 2) latex_minus(formatC(x, format = "f", digits = digits))
fmt_ci <- function(ci, digits = 2) paste0("[", fmt2(ci[1], digits), "; ", fmt2(ci[2], digits), "]")
camel <- function(s) gsub("[^A-Za-z]", "", tools::toTitleCase(gsub("_", " ", s))) # e.g. "r2_diff_past" -> "RDiffPast"

## (a) Ten-country comparison: inference across countries
ten_n <- nrow(decomp$table)
country_draws <- lapply(1:n_bootstrap, function(b) sample.int(ten_n, ten_n, replace = TRUE)) # boot_tables rows are in the same (alphabetical) order as decomp$table
boot_country <- t(sapply(country_draws, function(i) suppressWarnings(decomposition_stats(decomp$table[i, ]))))
boot_two_stage <- t(sapply(seq_len(n_bootstrap), function(b) suppressWarnings(decomposition_stats(boot_tables[[b]][country_draws[[b]], ]))))
add_number("nDistinctCountriesMedian", median(sapply(country_draws, function(i) length(unique(i)))), 0)

# Leave-one-country-out
loo_variables <- c("r2_gallup", "r2_wvs", "r2_fabre_ladder_pooled", "r2_fabre_satisfaction_pooled", "share_r2_wording_pooled", "slope_gallup", "slope_wvs",
                   "slope_fabre_ladder_pooled", "slope_fabre_satisfaction_pooled", "mean_question", "mean_residual")
loo_ten <- bind_rows(data.frame(excluded = "None (ten countries)", t(decomp$stats[loo_variables])),
                     lapply(decomp$table$code, function(c) data.frame(excluded = country_of_iso3[c], t(decomposition_stats(decomp$table |> filter(code != c))[loo_variables])))) |>
  mutate(share_r2_wording_pooled = 100 * share_r2_wording_pooled)
print(loo_ten)
write_latex_table(loo_ten, "ten_countries_loo.tex", align = "lccccccccccc", midrule_before = 2,
                  header = paste("Country excluded & \\multicolumn{4}{c}{$R^2$ of log GDP} & Share of & \\multicolumn{4}{c}{Slope on $\\log_{10}$ GDP} & \\multicolumn{2}{c}{Levels} \\\\ \\cmidrule(lr){2-5} \\cmidrule(lr){7-10} \\cmidrule(lr){11-12}",
                                 "& Gallup & WVS & Eval. & Satisf. & $R^2$ gap due & Gallup & WVS & Eval. & Satisf. & $\\bar Q$ & $\\bar R$ \\\\ & & & (2025) & (2025) & to wording (\\%) & & & (2025) & (2025) & &"))
loo_only <- loo_ten[-1, ]
add_number("looShareWordingMin", min(loo_only$share_r2_wording_pooled), 0); add_number("looShareWordingMax", max(loo_only$share_r2_wording_pooled), 0)
add_number("looShareWordingMinCountry", loo_only$excluded[which.min(loo_only$share_r2_wording_pooled)]); add_number("looShareWordingMaxCountry", loo_only$excluded[which.max(loo_only$share_r2_wording_pooled)])
add_number("looLadderAboveSatisfaction", sum(loo_only$r2_fabre_ladder_pooled > loo_only$r2_fabre_satisfaction_pooled), 0)
add_number("looGallupAboveWVS", sum(loo_only$r2_gallup > loo_only$r2_wvs), 0)
add_number("looSlopeLadderMin", min(loo_only$slope_fabre_ladder_pooled), 2); add_number("looSlopeLadderMax", max(loo_only$slope_fabre_ladder_pooled), 2)
add_number("looSlopeSatisfactionMin", min(loo_only$slope_fabre_satisfaction_pooled), 2); add_number("looSlopeSatisfactionMax", max(loo_only$slope_fabre_satisfaction_pooled), 2)
add_number("looSlopeWVSMax", max(loo_only$slope_wvs), 2); add_number("looSlopeGallupMin", min(loo_only$slope_gallup), 2)
add_number("looSlopeWVSMin", min(loo_only$slope_wvs), 2); add_number("looSlopeWVSMinCountry", loo_only$excluded[which.min(loo_only$slope_wvs)]); add_number("looSlopeWVSMaxCountry", loo_only$excluded[which.max(loo_only$slope_wvs)])
add_number("looRtwoWVSMin", min(loo_only$r2_wvs), 2); add_number("looRtwoWVSMax", max(loo_only$r2_wvs), 2); add_number("looRtwoGallupMax", max(loo_only$r2_gallup), 2)
add_number("looRtwoSatisfactionMax", max(loo_only$r2_fabre_satisfaction_pooled), 2); add_number("looRtwoSatisfactionMaxCountry", loo_only$excluded[which.max(loo_only$r2_fabre_satisfaction_pooled)])

#' Exact swap (randomization) test of the difference in R² on log GDP between two country-level series
#'
#' Each series is centered on its cross-country mean (which removes the average level effect of the question). Under the null hypothesis that
#' the two centered values are exchangeable within each country, the 2^n assignments obtained by swapping them in any subset of countries are
#' equally likely. The p-value is the share of assignments whose absolute difference in R² is at least as large as the observed one.
#' @param a,b Country-level series (same countries, same order). @param x Log GDP.
#' @return Named vector: observed difference R²(a) - R²(b), two-sided p-value.
swap_test <- function(a, b, x) {
  a <- a - mean(a); b <- b - mean(b); n <- length(a)
  difference <- function(swap) { a2 <- ifelse(swap, b, a); b2 <- ifelse(swap, a, b); cor(a2, x)^2 - cor(b2, x)^2 }
  observed <- difference(rep(FALSE, n))
  permuted <- sapply(0:(2^n - 1), function(m) difference(as.logical(intToBits(m))[1:n]))
  c(difference = observed, p = mean(abs(permuted) >= abs(observed) - 1e-12))
}
dt <- decomp$table
swap_tests <- rbind(pooled = swap_test(dt$mean_ladder, dt$mean_satisfaction, dt$log_gdp_2025),
                    original = swap_test(dt$mean_0_10_gallup_0, dt$mean_0_10_wvs_1, dt$log_gdp_2025),
                    scale_zero_ten = swap_test(dt$mean_gallup_0, dt$mean_wvs_0, dt$log_gdp_2025),
                    scale_one_ten = swap_test(dt$mean_gallup_1, dt$mean_wvs_1, dt$log_gdp_2025))
print(swap_tests)
for (s in rownames(swap_tests)) add_p(paste0("pSwap", camel(s)), swap_tests[s, "p"])

# HC3 standard errors (better suited to ten observations than HC1) and direct estimates of differences in slopes
ten_hc3 <- t(sapply(ten_series, function(v) { model <- lm(as.formula(paste(v[2], "~", v[3])), data = ten); coeftest(model, vcov = vcovHC(model, type = "HC3"))[2, c(2, 4)] }))
colnames(ten_hc3) <- c("se_hc3", "p_hc3")
#' Slope of a country-level difference on log GDP with an HC3 standard error and a 95% CI (t distribution with n - 2 degrees of freedom)
#' @param y Outcome (a difference between two series). @param x Log GDP. @return Named vector: slope, se, low, high, p.
slope_hc3 <- function(y, x) { model <- lm(y ~ x); test <- coeftest(model, vcov = vcovHC(model, type = "HC3"))[2, ]
  c(slope = test[[1]], se = test[[2]], low = test[[1]] - qt(0.975, model$df.residual) * test[[2]], high = test[[1]] + qt(0.975, model$df.residual) * test[[2]], p = test[[4]]) }
slope_differences <- rbind(fabre_pooled = slope_hc3(dt$mean_ladder - dt$mean_satisfaction, dt$log_gdp_2025),
                           fabre_original = slope_hc3(dt$mean_gallup_0 - dt$mean_wvs_1, dt$log_gdp_2025),
                           past = slope_hc3(dt$gallup_mean - dt$wvs_mean, dt$log_gdp_past))
print(slope_differences)
for (s in rownames(slope_differences)) for (k in c("slope", "se", "low", "high")) add_number(paste0("slopeDiffHC", camel(s), camel(k)), slope_differences[s, k], 2)
for (s in rownames(slope_differences)) add_p(paste0("pSlopeDiffHC", camel(s)), slope_differences[s, "p"])

# Key contrasts of the ten-country comparison with three confidence intervals (respondents, countries, both resampled)
contrasts <- c("$R^2$: Gallup $-$ WVS/EVS (past data)" = "r2_diff_past",
               "$R^2$: life evaluation 0--10 $-$ life satisfaction 1--10 (2025)" = "r2_diff_fabre",
               "$R^2$: life evaluation $-$ life satisfaction, both scales (2025)" = "r2_diff_fabre_pooled",
               "$R^2$: life evaluation $-$ life satisfaction, 0--10 scale (2025)" = "r2_diff_fabre_zero_ten",
               "$R^2$: life evaluation $-$ life satisfaction, 1--10 scale (2025)" = "r2_diff_fabre_one_ten",
               "$R^2$: wording $\\times$ scale interaction (2025)" = "r2_wording_x_scale",
               "Share of the $R^2$ gap reproduced by wording (both scales)" = "share_r2_wording_pooled",
               "Share of the $R^2$ gap reproduced by wording (original variants)" = "share_r2_wording",
               "Slope: Gallup $-$ WVS/EVS (past data)" = "slope_diff_past",
               "Slope: life evaluation $-$ life satisfaction, both scales (2025)" = "slope_diff_fabre_pooled",
               "Slope: Gallup $-$ life evaluation 0--10 (same question)" = "slope_diff_gallup_fabre_ladder",
               "Slope: WVS/EVS $-$ life satisfaction 1--10 (same question)" = "slope_diff_wvs_fabre_satisfaction",
               "Mean question effect $\\bar Q$ (points)" = "mean_question", "Mean residual $\\bar R$ (points)" = "mean_residual")
swap_p <- c(r2_diff_fabre = swap_tests["original", "p"], r2_diff_fabre_pooled = swap_tests["pooled", "p"], r2_diff_fabre_zero_ten = swap_tests["scale_zero_ten", "p"], r2_diff_fabre_one_ten = swap_tests["scale_one_ten", "p"])
contrast_table <- data.frame(contrast = names(contrasts), estimate = fmt2(decomp$stats[contrasts]),
                             ci_respondents = sapply(contrasts, function(s) fmt_ci(decomp_ci[, s])), ci_countries = sapply(contrasts, function(s) fmt_ci(ci_95(boot_country[, s]))),
                             ci_both = sapply(contrasts, function(s) fmt_ci(ci_95(boot_two_stage[, s]))),
                             swap = ifelse(contrasts %in% names(swap_p), formatC(swap_p[contrasts], format = "f", digits = 3), ""), row.names = NULL)
write_latex_table(contrast_table, "ten_countries_contrasts.tex", align = "lccccc", midrule_before = c(7, 9, 13),
                  header = "Statistic & Estimate & \\multicolumn{3}{c}{95\\% confidence interval, resampling:} & Swap test \\\\ \\cmidrule(lr){3-5} & & respondents & countries & both & $p$-value")
for (s in unique(c(contrasts, "r2_gallup", "r2_wvs", "r2_fabre_ladder", "r2_fabre_satisfaction", "r2_fabre_ladder_pooled", "r2_fabre_satisfaction_pooled", "r2_fabre_ladder_one_ten", "r2_fabre_satisfaction_zero_ten",
                     "slope_gallup", "slope_wvs", "slope_fabre_ladder_pooled", "slope_fabre_satisfaction_pooled"))) {
  pct <- grepl("^share", s); d <- if (pct) 2 else 2
  add_number(paste0("ciCountryLow", camel(s)), ci_95(boot_country[, s])[1], d, percent = pct); add_number(paste0("ciCountryHigh", camel(s)), ci_95(boot_country[, s])[2], d, percent = pct)
  add_number(paste0("ciBothLow", camel(s)), ci_95(boot_two_stage[, s])[1], d, percent = pct); add_number(paste0("ciBothHigh", camel(s)), ci_95(boot_two_stage[, s])[2], d, percent = pct)
  if (!pct) add_number(paste0("decomp", camel(s)), decomp$stats[s], 2) }
add_number("probLadderAboveSatisfactionBoth", mean(boot_two_stage[, "r2_diff_fabre_pooled"] > 0, na.rm = TRUE), 2, percent = TRUE)
add_number("probGallupAboveWVSBoth", mean(boot_two_stage[, "r2_diff_past"] > 0, na.rm = TRUE), 2, percent = TRUE)

# Ten-country table (JHS version): HC3 standard errors and confidence intervals of R² resampling respondents and countries
ten_r2_names <- c("r2_gallup", "r2_wvs", "r2_fabre_ladder", "r2_fabre_ladder_one_ten", "r2_fabre_satisfaction_zero_ten", "r2_fabre_satisfaction", "r2_fabre_ladder_pooled", "r2_fabre_satisfaction_pooled", "r2_fabre_all")
ci_cell <- function(ci) paste0("\\makecell{[", fmt2(ci[1]), ";\\\\", fmt2(ci[2]), "]}")
writeLines(c("\\begin{tabular}{lccccccccc}", "\\toprule",
             "& \\multicolumn{2}{c}{Past data} & \\multicolumn{7}{c}{\\newsurvey} \\\\ \\cmidrule(lr){2-3} \\cmidrule(lr){4-10}",
             ten_row("Data", c("Gallup", "WVS/EVS", rep("", 7))),
             ten_row("Question", break_header(c("Eval. (0--10)", "Satisf. (1--10)", "Eval. (0--10)", "Eval. (1--10)", "Satisf. (0--10)", "Satisf. (1--10)", "Eval. (both scales)", "Satisf. (both scales)", "All four variants"))),
             ten_row("", paste0("(", 1:9, ")")), "\\midrule",
             ten_row("$\\log_{10}$ GDP p.c. (PPP)", with_stars(ten_table$slope, ten_hc3[, "p_hc3"], 2)), ten_row("", paste0("(", formatC(ten_hc3[, "se_hc3"], format = "f", digits = 2), ")")),
             ten_row("Observations (countries)", rep(nrow(ten), 9)), ten_row("$R^2$", ten_number(ten_table$r2_income)),
             ten_row("95\\% CI of $R^2$: respondents", sapply(ten_r2_names, function(s) ci_cell(decomp_ci[, s]))),
             ten_row("95\\% CI of $R^2$: countries and respondents", sapply(ten_r2_names, function(s) ci_cell(ci_95(boot_two_stage[, s])))),
             "\\midrule", ten_row("$R^2$ region", ten_number(ten_table$r2_region)), ten_row("Share due to income", ten_number(ten_table$share_income)), "\\bottomrule", "\\end{tabular}"),
           paste0(tables_folder, "ten_countries_jhs.tex"))
for (i in seq_len(nrow(ten_hc3))) add_p(paste0("pHCSlopeTen", c("Gallup", "WVS", "FabreLadder", "FabreLadderOneTen", "FabreSatisfactionZeroTen", "FabreSatisfaction", "FabreLadderPooled", "FabreSatisfactionPooled", "FabreAll")[i]), ten_hc3[i, "p_hc3"])
add_number("seHCSlopeTenGallup", ten_hc3[1, "se_hc3"], 2); add_number("seHCSlopeTenWVS", ten_hc3[2, "se_hc3"], 2)
add_number("seHCSlopeTenFabreLadderPooled", ten_hc3[7, "se_hc3"], 2); add_number("seHCSlopeTenFabreSatisfactionPooled", ten_hc3[8, "se_hc3"], 2)

# Matching of survey years in the ten-country comparison
year_matching <- gallup_year |> mutate(country = country_of_iso3[code]) |> arrange(country)
add_number("nSameYearMatch", sum(year_matching$year_gallup == year_matching$year_wvs), 0)
add_number("yearsNotMatched", paste(with(year_matching |> filter(year_gallup != year_wvs), paste0(country, " (WVS/EVS ", year_wvs, ", Gallup ", year_gallup, ")")), collapse = ", "))
add_number("yearsWVSTen", paste0(min(wvs_year$year_wvs[wvs_year$year_wvs > 2010]), "--", max(wvs_year$year_wvs)))

## (b) Gallup weights: weighted WHR means instead of unweighted Gallup means
# Ten countries: WHR 3-year average centered on the matched Gallup year (WHR year t averages t-2..t, so year_gallup + 1), else the closest WHR year
whr_ten <- year_matching |> select(code, year_gallup) |> left_join(whr |> select(code, year_whr = year, whr_mean = satisfied_mean), by = "code", relationship = "many-to-many") |>
  group_by(code) |> slice_min(abs(year_whr - (year_gallup + 1)), with_ties = FALSE) |> ungroup()
decomp_whr_table <- decomp$table |> left_join(whr_ten |> select(code, whr_mean, year_whr), by = "code") |> mutate(gallup_mean = whr_mean, gap = wvs_mean - gallup_mean, residual = gap - question)
stats_whr <- decomposition_stats(decomp_whr_table); stats_whr_no_sau <- decomposition_stats(decomp_whr_table |> filter(code != "SAU"))
print(rbind(unweighted = decomp$stats[c("r2_gallup", "slope_gallup", "share_r2_wording_pooled", "mean_residual")], whr = stats_whr[c("r2_gallup", "slope_gallup", "share_r2_wording_pooled", "mean_residual")],
            whr_no_sau = stats_whr_no_sau[c("r2_gallup", "slope_gallup", "share_r2_wording_pooled", "mean_residual")]))
add_number("RtwoTenWHR", stats_whr["r2_gallup"], 2); add_number("slopeTenWHR", stats_whr["slope_gallup"], 2); add_number("shareRtwoWordingPooledWHR", stats_whr["share_r2_wording_pooled"], 2, percent = TRUE)
add_number("RtwoTenWHRnoSAU", stats_whr_no_sau["r2_gallup"], 2); add_number("shareRtwoWordingPooledWHRnoSAU", stats_whr_no_sau["share_r2_wording_pooled"], 2, percent = TRUE)
add_number("RtwoTenGallupNoSAU", decomposition_stats(decomp$table |> filter(code != "SAU"))["r2_gallup"], 2)
add_number("yearWHRSAU", as.character(whr_ten$year_whr[whr_ten$code == "SAU"])); add_number("yearGallupSAU", as.character(whr_ten$year_gallup[whr_ten$code == "SAU"]))
add_number("meanAbsDiffWHRTen", mean(abs(decomp_whr_table$whr_mean - decomp$table$gallup_mean)), 2)
# All countries: 3-year averages of the unweighted distributions vs. WHR (weighted), same country-years
gallup_whr <- inner_join(gallup_3y |> select(code, year, unweighted = avg3), whr |> select(code, year, weighted = satisfied_mean, gdp_ppp), by = c("code", "year")) |> filter(!is.na(gdp_ppp))
add_number("nGallupWHR", nrow(gallup_whr), 0); add_number("meanAbsDiffGallupWHR", mean(abs(gallup_whr$unweighted - gallup_whr$weighted)), 2)
add_number("RtwoGallupUnweightedWHRSample", summary(lm(unweighted ~ log10(gdp_ppp), gallup_whr))$r.squared, 2); add_number("RtwoGallupWeightedWHRSample", summary(lm(weighted ~ log10(gdp_ppp), gallup_whr))$r.squared, 2)
# Symmetric check: WVS with unweighted means (as the Gallup distributions)
add_number("RtwoWVSSatisfactionUnweighted", summary(lm(satisfied_mean_unweighted ~ log10(gdp_ppp), wvs_main))$r.squared, 2, percent = TRUE)
add_number("corWVSWeightedUnweighted", cor(wvs_main$satisfied_mean, wvs_main$satisfied_mean_unweighted, use = "complete.obs"), 3)

## (c) Samples: all country-years vs. last observation per country, for both datasets (country-bootstrap 95% CIs)
sample_specs <- list("WVS/EVS, all country-years" = list(data = wvs_main, y = "satisfied_mean"), "WVS/EVS, last obs. per country" = list(data = wvs_main |> filter(year == last_year), y = "satisfied_mean"),
                     "WVS/EVS, all country-years, unweighted means" = list(data = wvs_main, y = "satisfied_mean_unweighted"),
                     "Gallup, all country-years" = list(data = gallup_main, y = "satisfied_mean"), "Gallup, last obs. per country" = list(data = gallup_main |> filter(year == last_year), y = "satisfied_mean"),
                     "WHR 2023--2025 (weighted)" = list(data = whr_main |> filter(year == 2025), y = "satisfied_mean"))
sample_table <- bind_rows(lapply(names(sample_specs), function(nm) {
  sp <- sample_specs[[nm]]; d <- sp$data |> mutate(log_gdp_ppp = log10(gdp_ppp), y = .data[[sp$y]]) |> filter(!is.na(y))
  r <- income_vs_region(d, "y", "log_gdp_ppp", cv = TRUE)
  b <- cluster_bootstrap(d, function(x) { s <- income_vs_region(x, "y", "log_gdp_ppp", cv = FALSE); c(r2_income = s$r2_income, r2_region = s$r2_region, share = s$share_income) })
  data.frame(sample = nm, n = as.character(r$n), countries = as.character(r$n_countries), r2_income = fmt2(r$r2_income), ci_income = fmt_ci(b[, "r2_income"]), r2_region = fmt2(r$r2_region), ci_region = fmt_ci(b[, "r2_region"]),
             share = fmt2(r$share_income), ci_share = fmt_ci(b[, "share"]), cv_income = fmt2(r$cv_r2_income), cv_region = fmt2(r$cv_r2_region)) }))
print(sample_table)
write_latex_table(sample_table, "samples_jhs.tex", align = "lcccccccccc", midrule_before = 4,
                  header = "Data and sample & Obs. & Countries & \\multicolumn{2}{c}{$R^2$ income} & \\multicolumn{2}{c}{$R^2$ region} & \\multicolumn{2}{c}{Share due to income} & \\multicolumn{2}{c}{Cross-validated $R^2$} \\\\ \\cmidrule(lr){4-5} \\cmidrule(lr){6-7} \\cmidrule(lr){8-9} \\cmidrule(lr){10-11} & & & Estimate & 95\\% CI & Estimate & 95\\% CI & Estimate & 95\\% CI & Income & Region")
add_number("RtwoWVSLastSatisfaction", as.numeric(sample_table$r2_income[2]), 2, percent = TRUE); add_number("RtwoRegionWVSLastSatisfaction", as.numeric(sample_table$r2_region[2]), 2, percent = TRUE)
add_number("RtwoGallupAllYears", as.numeric(sample_table$r2_income[4]), 2, percent = TRUE); add_number("RtwoRegionGallupAllYears", as.numeric(sample_table$r2_region[4]), 2, percent = TRUE)
add_number("shareIncomeGallupAllYears", as.numeric(sample_table$share[4]), 2, percent = TRUE); add_number("shareIncomeWVSLast", as.numeric(sample_table$share[2]), 2, percent = TRUE)

## (d) Bootstrap standard errors of the tables of R² and LMG shares (countries resampled with all their country-years; income clusters recomputed)
#' Country-bootstrap standard errors of the R² and LMG shares for all indicators x income variables
#' @param df Country-year data. @param indicators Well-being indicators. @param B Number of replications.
#' @return List of data frames (indicator x income) of standard errors: r2_income, r2_region (one column), share_income; with "Mean" rows.
table_bootstrap <- function(df, indicators, B = n_bootstrap) {
  by_country <- split(df, df$code); draws <- lapply(1:B, function(b) sample(names(by_country), replace = TRUE)) # drawn first: kmeans_sorted() resets the seed
  grid <- expand.grid(indicator = indicators, income = income_variables, stringsAsFactors = FALSE)
  reps <- bind_rows(lapply(seq_along(draws), function(b) {
    d <- make_income_vars(bind_rows(lapply(seq_along(draws[[b]]), function(i) by_country[[draws[[b]][i]]] |> mutate(code = paste0(code, "_", i)))))
    r <- bind_rows(lapply(seq_len(nrow(grid)), function(i) income_vs_region(d, grid$indicator[i], grid$income[i], cv = FALSE)))[, c("indicator", "income", "r2_income", "r2_region", "share_income")]
    bind_rows(r, r |> group_by(income) |> summarise(indicator = "Mean", across(c(r2_income, r2_region, share_income), mean))) |> mutate(b = b) }))
  reps |> group_by(indicator, income) |> summarise(across(c(r2_income, r2_region, share_income), ~ sd(.x, na.rm = TRUE))) |> ungroup()
}
#' Write a table of estimates with bootstrap standard errors in parentheses below (one pair of lines per indicator)
#' @param est Data frame from table_indicator_income() (first column: labels). @param se Data frame of standard errors with the same layout.
#' @param file File name. @param header Header. @param n_rows_se Number of first rows with standard errors (the others, e.g. "Max", have none).
write_table_se <- function(est, se, file, header, n_rows_se, midrule_before) {
  lines <- c()
  for (i in seq_len(nrow(est))) {
    if (i %in% midrule_before) lines <- c(lines, "\\midrule")
    lines <- c(lines, paste(paste(c(est[i, 1], fmt2(unlist(est[i, -1]))), collapse = " & "), "\\\\"))
    if (i <= n_rows_se) lines <- c(lines, paste(paste(c("", paste0("\\footnotesize{(", fmt2(unlist(se[i, -1])), ")}")), collapse = " & "), "\\\\[2pt]"))
  }
  writeLines(c(paste0("\\begin{tabular}{l", strrep("c", ncol(est) - 1), "}"), "\\toprule", paste(header, "\\\\"), "\\midrule", lines, "\\bottomrule", "\\end{tabular}"), paste0(tables_folder, file))
}
#' Rearrange bootstrap standard errors in the layout of table_indicator_income()
#' @param se Output of table_bootstrap(). @param stat Statistic. @param indicators Indicators. @param region_stat Optional statistic of a Region column.
se_layout <- function(se, stat, indicators, region_stat = NULL) {
  wide <- se |> select(indicator, income, value = all_of(stat)) |> pivot_wider(names_from = income, values_from = value)
  wide <- wide[match(c(indicators, "Mean"), wide$indicator), c("indicator", income_variables)]
  if (!is.null(region_stat)) wide$region <- (se |> filter(income == "log_gdp_ppp"))[[region_stat]][match(wide$indicator, (se |> filter(income == "log_gdp_ppp"))$indicator)]
  wide
}
se_wvs <- table_bootstrap(wvs_main, wellbeing_variables)
se_gallup <- table_bootstrap(gallup_main |> filter(year == last_year), satisfaction_variables)
n_se_wvs <- length(wellbeing_variables) + 1; n_se_gallup <- length(satisfaction_variables) + 1
write_table_se(tab_r2, se_layout(se_wvs, "r2_income", wellbeing_variables, "r2_region"), "r2_income_jhs.tex", paste(income_header, "& Region"), n_se_wvs, length(wellbeing_variables) + 1)
write_table_se(tab_share, se_layout(se_wvs, "share_income", wellbeing_variables), "share_income_jhs.tex", income_header, n_se_wvs, length(wellbeing_variables) + 1)
write_table_se(tab_share_gallup, se_layout(se_gallup, "share_income", satisfaction_variables), "share_income_gallup_jhs.tex", income_header, n_se_gallup, length(satisfaction_variables) + 1)
write_table_se(table_indicator_income(gallup_last_results, "r2_income", "r2_region", indicators = satisfaction_variables, names = gallup_names), se_layout(se_gallup, "r2_income", satisfaction_variables, "r2_region"),
               "r2_income_gallup_jhs.tex", paste(income_header, "& Region"), n_se_gallup, length(satisfaction_variables) + 1)
# Share of the WVS indicator x income-measure combinations for which the share due to income is significantly below 0.5 (two standard errors)
share_se_cells <- main_results |> select(indicator, income, share_income) |> inner_join(se_wvs |> select(indicator, income, se = share_income), by = c("indicator", "income"))
add_number("shareRegionSignificantlyBetter", mean(share_se_cells$share_income + 1.96 * share_se_cells$se < 0.5), 2, percent = TRUE)

# "Region better" by indicator (the 952 cases are correlated: summarized by indicator)
region_better_by_indicator <- wvs_like |> group_by(indicator) |> summarise(region_better = mean(share_income < 0.5))
print(region_better_by_indicator)
add_number("regionBetterByIndicatorMin", min(region_better_by_indicator$region_better), 2, percent = TRUE); add_number("regionBetterByIndicatorMax", max(region_better_by_indicator$region_better), 2, percent = TRUE)
add_number("regionBetterByIndicatorMinName", wellbeing_names[region_better_by_indicator$indicator[which.min(region_better_by_indicator$region_better)]])

## (e) Functional form: generalized additive models (GAMs)
#' Linear vs. GAM fit of a national well-being indicator on log GDP, in sample and out of sample (leave-one-country-out)
#' @param df Country-year data. @param y Indicator. @param data_name Label. @return One-row data frame.
gam_comparison <- function(df, y, data_name) {
  d <- df |> mutate(log_gdp_ppp = log10(gdp_ppp), region = factor(region), y = .data[[y]]) |> filter(!is.na(y), !is.na(log_gdp_ppp), !is.na(region)) |> as.data.frame()
  formulas <- list(linear = y ~ log_gdp_ppp, gam = y ~ s(log_gdp_ppp, k = 10), region = y ~ region, gam_region = y ~ s(log_gdp_ppp, k = 10) + region)
  fit <- function(f, data) gam(f, data = data, method = "REML")
  r2_in <- sapply(formulas, function(f) 1 - sum(residuals(fit(f, d))^2) / sum((d$y - mean(d$y))^2))
  prediction <- sapply(formulas, function(f) { p <- rep(NA_real_, nrow(d)); for (c in unique(d$code)) { test <- d$code == c; p[test] <- predict(fit(f, d[!test, ]), d[test, ]) }; p })
  r2_cv <- apply(prediction, 2, function(p) 1 - sum((d$y - p)^2) / sum((d$y - mean(d$y))^2))
  g <- fit(formulas$gam, d)
  data.frame(data = data_name, indicator = y, n = nrow(d), r2_linear = r2_in[["linear"]], r2_gam = r2_in[["gam"]], edf = summary(g)$edf, r2_region = r2_in[["region"]],
             share_income_linear = (r2_in[["linear"]] + r2_in[["gam_region"]] - r2_in[["region"]]) / 2 / r2_in[["gam_region"]], # LMG with the GAM+region model as full model (see below)
             share_income_gam = (r2_in[["gam"]] + r2_in[["gam_region"]] - r2_in[["region"]]) / 2 / r2_in[["gam_region"]],
             cv_linear = r2_cv[["linear"]], cv_gam = r2_cv[["gam"]], cv_region = r2_cv[["region"]], cv_gam_region = r2_cv[["gam_region"]])
}
gam_table <- bind_rows(lapply(wellbeing_variables, function(y) gam_comparison(wvs_main, y, "WVS/EVS")),
                       lapply(c("satisfied_mean", "satisfied", "unsatisfied"), function(y) gam_comparison(gallup_main |> filter(year == last_year), y, "Gallup, last obs.")),
                       gam_comparison(gallup_main, "satisfied_mean", "Gallup, all years"), gam_comparison(whr_main |> filter(year == 2025), "satisfied_mean", "WHR 2023--2025"))
gam_table$share_income_linear <- results$share_income[match(paste(c(rep("wvs", 8), rep("gallup_last", 3), "gallup", "whr_2025"), gam_table$indicator, "log_gdp_ppp"), paste(results$spec, results$indicator, results$income))] # linear LMG share of the main analysis
print(gam_table)
write.csv(gam_table, paste0(tables_folder, "gam.csv"), row.names = FALSE)
gam_latex <- gam_table |> transmute(data, indicator = ifelse(data == "WVS/EVS", wellbeing_names[indicator], gallup_names[indicator]),
                                    n = as.character(n), r2_linear, r2_gam, edf, r2_region, share_income_linear, share_income_gam, cv_linear, cv_gam, cv_region)
write_latex_table(gam_latex, "gam_jhs.tex", align = "llcccccccccc", midrule_before = c(9, 12),
                  header = "Data & Indicator & Obs. & \\multicolumn{4}{c}{In-sample $R^2$} & \\multicolumn{2}{c}{Share due to income} & \\multicolumn{3}{c}{Cross-validated $R^2$} \\\\ \\cmidrule(lr){4-7} \\cmidrule(lr){8-9} \\cmidrule(lr){10-12} & & & Linear & GAM & EDF & Region & Linear & GAM & Linear & GAM & Region")
gam_wvs <- gam_table |> filter(data == "WVS/EVS")
add_number("gamMeanRtwoWVS", mean(gam_wvs$r2_gam), 2, percent = TRUE); add_number("linMeanRtwoWVS", mean(gam_wvs$r2_linear), 2, percent = TRUE)
add_number("gamMeanShareWVS", mean(gam_wvs$share_income_gam), 2, percent = TRUE); add_number("gamMaxShareWVS", max(gam_wvs$share_income_gam), 2)
add_number("gamCvRegionBetterWVS", sum(gam_wvs$cv_region > gam_wvs$cv_gam), 0)
add_number("gamRtwoSatisfactionWVS", gam_wvs$r2_gam[gam_wvs$indicator == "satisfied_mean"], 2, percent = TRUE)
add_number("gamEdfSatisfactionWVS", gam_wvs$edf[gam_wvs$indicator == "satisfied_mean"], 1)
gam_gallup <- gam_table |> filter(data == "Gallup, last obs.", indicator == "satisfied_mean")
add_number("gamRtwoGallup", gam_gallup$r2_gam, 2, percent = TRUE); add_number("gamShareGallup", gam_gallup$share_income_gam, 2, percent = TRUE); add_number("gamEdfGallup", gam_gallup$edf, 1)
# Figure: GAM fits of the Gallup ladder and WVS satisfaction (stretched to 0-10) on log GDP, same country-years
gam_labels <- c(Gallup = "Gallup: life evaluation (0-10)", WVS = "WVS/EVS: life satisfaction (1-10 stretched to 0-10)")
gam_common <- list(Gallup = gam(gallup ~ s(log_gdp_ppp, k = 10), data = common, method = "REML"), WVS = gam(wvs_0_10 ~ s(log_gdp_ppp, k = 10), data = common, method = "REML"))
gam_curves <- bind_rows(lapply(names(gam_common), function(nm) { grid <- data.frame(log_gdp_ppp = seq(min(common$log_gdp_ppp), max(common$log_gdp_ppp), length.out = 200))
  p <- predict(gam_common[[nm]], grid, se.fit = TRUE); grid |> mutate(data = nm, fit = p$fit, low = p$fit - 1.96 * p$se.fit, high = p$fit + 1.96 * p$se.fit, gdp_ppp = 10^log_gdp_ppp) })) |>
  mutate(data = gam_labels[data])
common_points <- bind_rows(common |> transmute(gdp_ppp, value = gallup, data = gam_labels[["Gallup"]]), common |> transmute(gdp_ppp, value = wvs_0_10, data = gam_labels[["WVS"]]))
p_gam <- ggplot(gam_curves, aes(x = gdp_ppp, color = data, fill = data)) + geom_point(data = common_points, aes(y = value), alpha = 0.35, size = 1) +
  geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.2, color = NA) + geom_line(aes(y = fit), linewidth = 0.8) + scale_x_log10(labels = scales::label_comma()) +
  scale_color_manual(values = c("#1f78b4", "#e6550d"), name = NULL) + scale_fill_manual(values = c("#1f78b4", "#e6550d"), name = NULL) +
  labs(x = "GDP per capita, PPP (constant 2021 $, log scale)", y = "Mean answer (0-10)") + theme_minimal() + theme(legend.position = "bottom")
save_figure(p_gam, "gam_gallup_wvs_common", width = 7, height = 4.5)
# Average gradient of the GAM fits below and above 20,000 $ (points per unit of log10 GDP)
gam_gradient <- function(model, from, to) diff(predict(model, data.frame(log_gdp_ppp = c(from, to)))) / (to - from)
split_gdp <- log10(20000); range_gdp <- range(common$log_gdp_ppp)
for (nm in names(gam_common)) { add_number(paste0("gamGradientLow", nm), gam_gradient(gam_common[[nm]], range_gdp[1], split_gdp), 2); add_number(paste0("gamGradientHigh", nm), gam_gradient(gam_common[[nm]], split_gdp, range_gdp[2]), 2)
  add_number(paste0("gamEdfCommon", nm), summary(gam_common[[nm]])$edf, 1); add_number(paste0("gamRtwoCommon", nm), summary(gam_common[[nm]])$r.sq, 2) }

## (f) Sample counts
add_number("nWVSSurveys", nrow(wvs_cy), 0); add_number("nWVSMain", nrow(wvs_main), 0); add_number("nWVSMissingGDP", nrow(wvs_cy) - nrow(wvs_main), 0)
add_number("listWVSMissingGDP", paste(with(wvs_cy |> filter(is.na(gdp_ppp) | is.na(gdp)) |> arrange(country, year), paste(country, year)), collapse = ", ")) # empty: no survey lacks GDP after imputation
add_number("listWVSNoHappiness", paste(with(wvs_main |> filter(is.na(happy)) |> arrange(country, year), paste(country, year)), collapse = " and ")) # surveys that did not ask the happiness question
add_number("listWVSNoSatisfaction", paste(with(wvs_main |> filter(is.na(satisfied_mean)) |> arrange(country, year), paste(country, year)), collapse = " and ")) # surveys that did not ask the satisfaction question
n_by_indicator <- main_results |> filter(income == "log_gdp_ppp") |> select(indicator, n)
print(n_by_indicator)
add_number("nWVSSatisfactionMean", n_by_indicator$n[n_by_indicator$indicator == "satisfied_mean"], 0); add_number("nWVSHappinessMean", n_by_indicator$n[n_by_indicator$indicator == "happiness_mean"], 0)
add_number("nWVSMinIndicator", min(n_by_indicator$n), 0); add_number("nWVSMaxIndicator", max(n_by_indicator$n), 0)
add_number("nWVSMainCountries", length(unique(wvs_main$code)), 0); add_number("nGallupMain", nrow(gallup_main), 0); add_number("nGallupLast", nrow(gallup_main |> filter(year == last_year)), 0)
add_number("nWVSLast", nrow(wvs_main |> filter(year == last_year)), 0)
assign(".Random.seed", saved_seed_revision, envir = .GlobalEnv)


##### 3.6 Global Flourishing Study (GFS): the ladder and life satisfaction asked to the same respondents #####
# The GFS (waves 1 and 2, public non-sensitive data, file data/gfs_all_countries_wave2.sav from the Center for Open Science, DOI 10.17605/OSF.IO/3JTZ8)
# asks the Cantril ladder (WB_TODAY) and then life satisfaction (LIFE_SAT), both on 0-10 scales, to the same respondents in 23 countries,
# including low- and middle-income countries. Wave 1: 2022-2024 (cross-sectional weights ANNUAL_WEIGHT_C1); wave 2: 2024 (panel, ANNUAL_WEIGHT_C2).
# SUMMARY OF THE LOGIC
# (a) Country means of the ladder, life satisfaction and happiness by wave (survey weights), with GDP of the median interview year.
# (b) Predictive capacity of log GDP (R², slope, HC3) and income vs. region for each question; difference in R² between the ladder and life
#     satisfaction with a country bootstrap and a Monte Carlo swap test (2^23 swaps are too many to enumerate); same in high-income countries.
# (c) The question gap Q = satisfaction - ladder across countries, and its relation with GDP, compared with the WVS - Gallup gap D.
# (d) Same countries in Gallup and the WVS/EVS (latest year observed by both surveys): R², and share of the cross-country variance of D
#     accounted for by the GFS question gap.
saved_seed_gfs <- .Random.seed; set.seed(20261210)
gfs_raw <- haven::read_sav(paste0(data_folder, "gfs_all_countries_wave2.sav"), col_select = c(COUNTRY, WB_TODAY_Y1, WB_TODAY_Y2, LIFE_SAT_Y1, LIFE_SAT_Y2, HAPPY_Y1, HAPPY_Y2,
                                                                                            ANNUAL_WEIGHT_C1, ANNUAL_WEIGHT_C2, DOI_ANNUAL_Y1, DOI_ANNUAL_Y2, MODE_ANNUAL))
gfs_answer <- function(x) { x <- as.numeric(x); ifelse(x >= 0 & x <= 10, x, NA) } # negative codes: skipped; 98, 99: don't know, refused
gfs <- bind_rows(lapply(1:2, function(w) gfs_raw |> transmute(code = countrycode(as.character(haven::as_factor(COUNTRY)), "country.name", "iso3c"), wave = w,
  ladder = gfs_answer(.data[[paste0("WB_TODAY_Y", w)]]), satisfaction = gfs_answer(.data[[paste0("LIFE_SAT_Y", w)]]), happy = gfs_answer(.data[[paste0("HAPPY_Y", w)]]),
  weight = as.numeric(.data[[paste0("ANNUAL_WEIGHT_C", w)]]), date = as.Date(.data[[paste0("DOI_ANNUAL_Y", w)]]), mode = as.character(haven::as_factor(MODE_ANNUAL))))) |>
  filter(!is.na(weight)) # wave 2: only the respondents of the panel re-interviewed in 2024
add_number("nGFSRespondentsOne", sum(gfs$wave == 1), 0); add_number("nGFSRespondentsTwo", sum(gfs$wave == 2), 0)
gfs_cm <- gfs |> group_by(code, wave) |> summarise(ladder = wmean(ladder, weight), satisfaction = wmean(satisfaction, weight), happy = wmean(happy, weight),
                                                    year = as.integer(format(median(date, na.rm = TRUE), "%Y")), n = n(), web = mean(mode == "CAWI")) |> ungroup()
gfs_cm <- add_gdp(gfs_cm) |> mutate(log_gdp_ppp = log10(gdp_ppp), region = region5_of(code), country = country_of_iso3[code], question = satisfaction - ladder)
gfs1 <- gfs_cm |> filter(wave == 1); gfs2 <- gfs_cm |> filter(wave == 2)
add_number("nGFSCountries", nrow(gfs1), 0); add_number("yearsGFSOne", paste0(min(gfs1$year), "--", max(gfs1$year)))
add_number("corGFSLadderSatisfaction", cor(gfs1$ladder, gfs1$satisfaction), 2)

## (b) Predictive capacity of log GDP for each question
#' Statistics of the GFS country means: R² and slope of log GDP, R² of region, LMG share due to income, for each measure
#' @param d Country-level data (one row per country, possibly resampled). @return Named vector.
gfs_stats <- function(d) {
  r2 <- function(y) cor(y, d$log_gdp_ppp)^2; slope <- function(y) unname(coef(lm(y ~ d$log_gdp_ppp))[2])
  c(r2_ladder = r2(d$ladder), r2_satisfaction = r2(d$satisfaction), r2_happy = r2(d$happy), r2_diff = r2(d$ladder) - r2(d$satisfaction),
    slope_ladder = slope(d$ladder), slope_satisfaction = slope(d$satisfaction), slope_diff = slope(d$ladder - d$satisfaction),
    slope_question = slope(d$question), r2_question = r2(d$question), mean_question = mean(d$question))
}
gfs_main <- gfs_stats(gfs1)
gfs_boot <- t(sapply(1:n_bootstrap, function(b) suppressWarnings(gfs_stats(gfs1[sample.int(nrow(gfs1), nrow(gfs1), replace = TRUE), ]))))
gfs_ci <- apply(gfs_boot, 2, quantile, c(0.025, 0.975), na.rm = TRUE)
print(round(rbind(gfs_main, gfs_ci, wave2 = gfs_stats(gfs2)), 3))
#' Monte Carlo swap test of the difference in R² on log GDP between two country-level series (see swap_test(), Section 3.5)
#' @param a,b Series. @param x Log GDP. @param n_draws Number of random swaps. @return Named vector: observed difference, two-sided p-value.
swap_test_mc <- function(a, b, x, n_draws = 100000) {
  a <- a - mean(a); b <- b - mean(b); observed <- cor(a, x)^2 - cor(b, x)^2
  permuted <- replicate(n_draws, { s <- runif(length(a)) < 0.5; cor(ifelse(s, b, a), x)^2 - cor(ifelse(s, a, b), x)^2 })
  c(difference = observed, p = (sum(abs(permuted) >= abs(observed) - 1e-12) + 1) / (n_draws + 1))
}
gfs_swap <- swap_test_mc(gfs1$ladder, gfs1$satisfaction, gfs1$log_gdp_ppp)
gfs_rich <- gfs1 |> filter(gdp_ppp > 30000)
gfs_swap_rich <- swap_test_mc(gfs_rich$ladder, gfs_rich$satisfaction, gfs_rich$log_gdp_ppp)
gfs_poor <- gfs1 |> filter(gdp_ppp <= 30000)
print(rbind(all = gfs_swap, rich = gfs_swap_rich)); print(round(rbind(rich = gfs_stats(gfs_rich), poor = gfs_stats(gfs_poor)), 3))
# Income vs. region and HC3 slopes, for each measure and wave
gfs_rows <- list(c("Life evaluation (0--10)", "ladder"), c("Life satisfaction (0--10)", "satisfaction"), c("Happiness (0--10)", "happy"), c("Life satisfaction $-$ life evaluation", "question"))
gfs_table <- bind_rows(lapply(list(gfs1, gfs2), function(d) bind_rows(lapply(gfs_rows, function(v) {
  model <- lm(as.formula(paste(v[2], "~ log_gdp_ppp")), data = d); test <- coeftest(model, vcov = vcovHC(model, type = "HC3"))
  lmg <- income_vs_region(d, v[2], "log_gdp_ppp", cv = TRUE)
  data.frame(wave = d$wave[1], measure = v[1], variable = v[2], mean = mean(d[[v[2]]]), slope = test[2, 1], se = test[2, 2], p = test[2, 4], r2 = lmg$r2_income,
             r2_region = lmg$r2_region, share_income = lmg$share_income, cv_income = lmg$cv_r2_income, cv_region = lmg$cv_r2_region) }))))
print(gfs_table)
gfs_table_tex <- gfs_table |> transmute(measure = paste0(measure, ifelse(wave == 2, " ", "")), mean = fmt2(mean), slope = with_stars(slope, p, 2), se = paste0("(", fmt2(se), ")"),
                                        r2 = fmt2(r2), r2_region = fmt2(r2_region), share_income = fmt2(share_income), cv_income = fmt2(cv_income), cv_region = fmt2(cv_region))
writeLines(c("\\begin{tabular}{lcccccccc}", "\\toprule",
             "Measure & Mean & Slope on & s.e. & $R^2$ & $R^2$ & Share due & \\multicolumn{2}{c}{Cross-validated $R^2$} \\\\ \\cmidrule(lr){8-9}",
             "& & $\\log_{10}$ GDP & (HC3) & income & region & to income & Income & Region \\\\", "\\midrule",
             paste0("\\multicolumn{9}{l}{\\textit{Wave 1 (", min(gfs1$year), "--", max(gfs1$year), "), ", nrow(gfs1), " countries}} \\\\"),
             apply(gfs_table_tex[gfs_table$wave == 1, ], 1, function(r) paste(paste(r, collapse = " & "), "\\\\")), "\\midrule",
             paste0("\\multicolumn{9}{l}{\\textit{Wave 2 (", if (min(gfs2$year) == max(gfs2$year)) min(gfs2$year) else paste0(min(gfs2$year), "--", max(gfs2$year)), "), ", nrow(gfs2), " countries}} \\\\"),
             apply(gfs_table_tex[gfs_table$wave == 2, ], 1, function(r) paste(paste(r, collapse = " & "), "\\\\")), "\\bottomrule", "\\end{tabular}"),
           paste0(tables_folder, "gfs_jhs.tex"))
for (s in names(gfs_main)) { add_number(paste0("gfs", camel(s)), gfs_main[s], 2); add_number(paste0("gfsLow", camel(s)), gfs_ci[1, s], 2); add_number(paste0("gfsHigh", camel(s)), gfs_ci[2, s], 2) }
gfs_wave2 <- gfs_stats(gfs2); for (s in c("r2_ladder", "r2_satisfaction", "r2_diff", "slope_question")) add_number(paste0("gfsTwo", camel(s)), gfs_wave2[s], 2)
add_p("pGFSSwap", gfs_swap["p"]); add_p("pGFSSwapRich", gfs_swap_rich["p"])
add_number("nGFSRich", nrow(gfs_rich), 0); add_number("gfsRichRDiff", gfs_stats(gfs_rich)["r2_diff"], 2); add_number("gfsRichMeanQuestion", mean(gfs_rich$question), 2)
add_number("gfsPoorMeanQuestion", mean(gfs_poor$question), 2); add_number("nGFSPoor", nrow(gfs_poor), 0)
for (grp in c("Rich", "Poor")) { st <- gfs_stats(if (grp == "Rich") gfs_rich else gfs_poor)
  add_number(paste0("gfs", grp, "RLadder"), st["r2_ladder"], 2); add_number(paste0("gfs", grp, "RSatisfaction"), st["r2_satisfaction"], 2) }
add_number("gfsShareIncomeLadder", gfs_table$share_income[gfs_table$wave == 1 & gfs_table$variable == "ladder"], 2, percent = TRUE)
add_number("gfsShareIncomeSatisfaction", gfs_table$share_income[gfs_table$wave == 1 & gfs_table$variable == "satisfaction"], 2, percent = TRUE)
add_number("gfsRtwoRegionSatisfaction", gfs_table$r2_region[gfs_table$wave == 1 & gfs_table$variable == "satisfaction"], 2)
add_number("gfsRtwoRegionLadder", gfs_table$r2_region[gfs_table$wave == 1 & gfs_table$variable == "ladder"], 2)
add_p("pGFSSlopeQuestion", gfs_table$p[gfs_table$wave == 1 & gfs_table$variable == "question"])
add_number("gfsWebShareTwo", mean(gfs$mode[gfs$wave == 2] == "CAWI", na.rm = TRUE), 2, percent = TRUE)
for (c in c("EGY", "IND", "IDN", "PHL", "TZA", "USA", "SWE")) add_number(paste0("gfsQuestion", c), gfs1$question[gfs1$code == c], 1)

## (c)-(d) Same countries in Gallup and the WVS/EVS: latest country-year observed by both surveys the same year (as in Section 4.2)
gfs_common <- common |> filter(code %in% gfs1$code) |> group_by(code) |> slice_max(year, with_ties = FALSE) |> ungroup() |>
  left_join(gfs1 |> select(code, ladder, satisfaction, question, log_gdp_gfs = log_gdp_ppp), by = "code")
add_number("nGFSCommon", nrow(gfs_common), 0); add_number("yearsGFSCommon", paste0(min(gfs_common$year), "--", max(gfs_common$year)))
gfs_common_stats <- function(d) {
  r2 <- function(y, x) cor(y, x)^2
  c(r2_gallup = r2(d$gallup, d$log_gdp_ppp), r2_wvs = r2(d$wvs, d$log_gdp_ppp), r2_gfs_ladder = r2(d$ladder, d$log_gdp_gfs), r2_gfs_satisfaction = r2(d$satisfaction, d$log_gdp_gfs),
    share_r2_question = (r2(d$ladder, d$log_gdp_gfs) - r2(d$satisfaction, d$log_gdp_gfs)) / (r2(d$gallup, d$log_gdp_ppp) - r2(d$wvs, d$log_gdp_ppp)),
    cor_gap_question = cor(d$gap, d$question), var_share_question = cov(d$gap, d$question) / var(d$gap),
    slope_gap = unname(coef(lm(d$gap ~ d$log_gdp_ppp))[2]), mean_gap = mean(d$gap), cor_gallup_ladder = cor(d$gallup, d$ladder), cor_wvs_satisfaction = cor(d$wvs, d$satisfaction))
}
gfs_common_main <- gfs_common_stats(gfs_common)
gfs_common_boot <- t(sapply(1:n_bootstrap, function(b) suppressWarnings(gfs_common_stats(gfs_common[sample.int(nrow(gfs_common), nrow(gfs_common), replace = TRUE), ]))))
gfs_common_ci <- apply(gfs_common_boot, 2, quantile, c(0.025, 0.975), na.rm = TRUE)
print(gfs_common |> select(code, year, gallup, wvs, gap, ladder, satisfaction, question)); print(round(rbind(gfs_common_main, gfs_common_ci), 3))
for (s in names(gfs_common_main)) { pct <- s %in% c("share_r2_question", "var_share_question")
  add_number(paste0("gfsCommon", camel(s)), gfs_common_main[s], 2, percent = pct)
  add_number(paste0("gfsCommonLow", camel(s)), gfs_common_ci[1, s], 2, percent = pct); add_number(paste0("gfsCommonHigh", camel(s)), gfs_common_ci[2, s], 2, percent = pct) }
# Same with the question gap of GFS wave 2 (own seed, restored afterwards so that the random draws of the rest of the script are unchanged)
gfs_common_two <- gfs_common |> select(-ladder, -satisfaction, -question, -log_gdp_gfs) |> inner_join(gfs2 |> select(code, ladder, satisfaction, question, log_gdp_gfs = log_gdp_ppp), by = "code")
saved_seed_two <- .Random.seed; set.seed(20261216)
gfs_common_two_main <- gfs_common_stats(gfs_common_two)
gfs_common_two_ci <- apply(t(sapply(1:n_bootstrap, function(b) suppressWarnings(gfs_common_stats(gfs_common_two[sample.int(nrow(gfs_common_two), nrow(gfs_common_two), replace = TRUE), ])))),
                           2, quantile, c(0.025, 0.975), na.rm = TRUE)
assign(".Random.seed", saved_seed_two, envir = globalenv())
print(round(rbind(gfs_common_two_main, gfs_common_two_ci), 3))
add_number("nGFSCommonTwo", nrow(gfs_common_two), 0)
for (s in c("cor_gap_question", "var_share_question")) { pct <- s == "var_share_question"
  add_number(paste0("gfsCommonTwo", camel(s)), gfs_common_two_main[s], 2, percent = pct)
  add_number(paste0("gfsCommonTwoLow", camel(s)), gfs_common_two_ci[1, s], 2, percent = pct); add_number(paste0("gfsCommonTwoHigh", camel(s)), gfs_common_two_ci[2, s], 2, percent = pct) }
# GFS vs. the survey experiment, in the countries covered by both (0-10 scales in both)
gfs_fabre <- fabre_means(fabre) |> select(code, variant, mean) |> pivot_wider(names_from = variant, values_from = mean) |> mutate(question_fabre = wvs_0 - gallup_0) |>
  inner_join(gfs1 |> select(code, question), by = "code")
add_number("nGFSFabre", nrow(gfs_fabre), 0); add_number("gfsFabreMeanQuestion", mean(gfs_fabre$question), 2); add_number("fabreGFSMeanQuestion", mean(gfs_fabre$question_fabre), 2)
add_number("listGFSFabre", paste(sort(country_of_iso3[gfs_fabre$code]), collapse = ", "))

# Figure: GFS country means of the ladder and of life satisfaction vs. GDP, wave 1
gfs_long <- gfs1 |> select(code, gdp_ppp, ladder, satisfaction) |> pivot_longer(c(ladder, satisfaction), names_to = "question", values_to = "mean") |>
  mutate(question = c(ladder = "Life evaluation (0-10)", satisfaction = "Life satisfaction (0-10)")[question])
p_gfs <- ggplot(gfs_long, aes(x = gdp_ppp, y = mean, color = question, shape = question, label = code)) + geom_point(size = 2.2) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.5, formula = y ~ x) + geom_text_repel(seed = 1, max.time = Inf, max.iter = 10000, size = 2, show.legend = FALSE, max.overlaps = 30) +
  scale_x_log10(labels = scales::label_comma()) + scale_color_manual(values = c("#1f78b4", "#e6550d"), name = NULL) + scale_shape_manual(values = c(16, 17), name = NULL) +
  labs(x = "GDP per capita, PPP (constant 2021 $, log scale)", y = "Mean answer, same respondents (GFS wave 1)") + theme_minimal() + theme(legend.position = "bottom")
save_figure(p_gfs, "gfs_ladder_satisfaction_vs_gdp", width = 7, height = 4.5)
write.csv(gfs_cm, paste0(tables_folder, "gfs_country_means.csv"), row.names = FALSE)
assign(".Random.seed", saved_seed_gfs, envir = .GlobalEnv)


##### 3.7 Pooled model of the income gradient by question, scale and survey; additional descriptives #####
# SUMMARY OF THE LOGIC
# (a) Pooled model. Country mean answers from four sources are stacked: Gallup (ladder 0-10) and WVS/EVS (satisfaction 1-10) in the latest year observed by
#     both surveys (as in Section 3.3), GFS wave 1 (ladder and satisfaction, both 0-10) and the four variants of the survey experiment; 1-10 answers are
#     stretched to 0-10. The mean answer is regressed on country fixed effects, fixed effects for each source x question x scale (levels), and the country's
#     log GDP p.c. (averaged over its observations, centered) interacted with the question (ladder), the scale (1-10) and the source (Gallup = reference).
#     As country fixed effects absorb the cross-country gradient common to all measures, the interactions are identified by how within-country differences
#     between measures vary with income: the question effect on the gradient by the GFS and the experiment, the scale effect by the experiment, and the survey
#     effects by comparisons of the same question across surveys. Main specification: each source gets the same total weight (otherwise the 95 countries of the Gallup World Poll 2007-2009 dominate the
#     estimation of the question effect); the unweighted model is a robustness check. The Gallup - WVS difference in gradients, delta_ladder - delta_scale - delta_WVS, is then
#     decomposed into these three terms. Standard errors clustered by country; shares with a country bootstrap.
#     The Gallup World Poll waves of 2007-2009 that asked both questions (country means from the World Database of Happiness, see below) enter as a
#     fifth source, with its own gradient term; specifications drop the experiment, the GFS or the Gallup World Poll 2007-2009 in turn.
# (a0) Gallup World Poll 2007-2009: same statistics as for the GFS (R² of each question, question gap vs. GDP, share of the WVS - Gallup gap), also
#     restricted to the GFS countries for a direct comparison of the two surveys.
# (b) Happiest countries in Gallup (7 indicators x each year and all years), to complement the WVS counts of Section 2.3.
# (c) Other correlates for all WVS indicators, and for the Gallup mean ladder (WVS variables of the same country-year).
saved_seed_pooled <- .Random.seed; set.seed(20261214)

## (a0) Gallup World Poll 2007-2009 (both questions asked to the same respondents)
# Country means of life satisfaction ("All things considered, how satisfied are you with your life as a whole these days?", 0-10) and of the ladder in the
# Gallup World Poll, compiled by the World Database of Happiness (Veenhoven, Erasmus University Rotterdam) from Gallup's published results ("Gallup World
# View", 2008) and from data provided by Gallup on request (2009). Only means and standard deviations are available, not the distributions. The extract
# data/wdh_gallup_world_poll.csv was obtained on 16 December 2026 with the database's search API (POST https://worlddatabaseofhappiness.eur.nl/wp-json/wdoh/search
# with form = "distributional"), keeping the Gallup World Poll findings for the ladder (WDH code C-BW-c-sq-l-11-c) and life satisfaction (O-SLW-c-sq-n-11-a).
# Several findings for the same country-year and measure are averaged. The WDH reports the ladder for fewer country-years than life satisfaction.
# Main specification: life satisfaction from the WDH matched with our tabulation of the ladder for the same country-year (more country-years).
# Robustness: both questions from the WDH for the same country-year (same source and weighting, fewer country-years).
wdh <- read.csv(paste0(data_folder, "wdh_gallup_world_poll.csv"), na.strings = "", colClasses = c(iso2 = "character")) |>
  filter(!iso2 %in% c("XY", "ZZ")) |> mutate(code = countrycode(iso2, "iso2c", "iso3c", custom_match = c(XK = "XKX"))) |> group_by(code, year, measure) |> summarise(mean = mean(mean), .groups = "drop") |>
  pivot_wider(names_from = measure, values_from = mean)
gwp <- wdh |> filter(!is.na(life_satisfaction)) |> select(code, year, satisfaction = life_satisfaction) |>
  inner_join(gallup_main |> select(code, year, ladder = satisfied_mean, gdp_ppp, region), by = c("code", "year")) |>
  mutate(log_gdp_ppp = log10(gdp_ppp), question = satisfaction - ladder, country = country_of_iso3[code])
gwp_ours <- wdh |> filter(!is.na(life_satisfaction), !is.na(ladder), !is.na(code)) |> rename(satisfaction = life_satisfaction) |> add_gdp() |> # robustness: both from the WDH
  filter(!is.na(gdp_ppp)) |> mutate(log_gdp_ppp = log10(gdp_ppp), question = satisfaction - ladder)
gwp_check <- wdh |> inner_join(gallup_main |> select(code, year, ladder_ours = satisfied_mean), by = c("code", "year")) |> filter(!is.na(ladder))
add_number("nGWPWDHLadderCheck", nrow(gwp_check), 0); add_number("corGWPWDHLadder", cor(gwp_check$ladder, gwp_check$ladder_ours), 3)
add_number("madGWPWDHLadder", mean(abs(gwp_check$ladder - gwp_check$ladder_ours)), 2)
#' R² of the two questions, gap statistics and difference, for a set of country means with columns ladder, satisfaction, question, log_gdp_ppp
#' @param d Data frame. @return Named vector.
two_question_stats <- function(d) { r2 <- function(y) cor(y, d$log_gdp_ppp)^2
  c(r2_ladder = r2(d$ladder), r2_satisfaction = r2(d$satisfaction), r2_diff = r2(d$ladder) - r2(d$satisfaction), mean_question = mean(d$question),
    slope_question = unname(coef(lm(d$question ~ d$log_gdp_ppp))[2]), poor_question = mean(d$question[d$log_gdp_ppp < log10(30000)]),
    rich_question = mean(d$question[d$log_gdp_ppp >= log10(30000)])) }
#' Point estimate and country-bootstrap 95% CI of two_question_stats (one observation per country-year, countries resampled)
#' @param d Data frame with a code column. @return Matrix (estimate, low, high) x statistics.
two_question_boot <- function(d) { by_c <- split(d, d$code)
  b <- t(sapply(1:n_bootstrap, function(i) two_question_stats(bind_rows(by_c[sample(names(by_c), replace = TRUE)]))))
  rbind(est = two_question_stats(d), apply(b, 2, quantile, c(0.025, 0.975), na.rm = TRUE)) }
gwp_stats <- two_question_boot(gwp)
gwp_stats_ours <- two_question_stats(gwp_ours)
print(round(gwp_stats, 3)); print(round(gwp_stats_ours, 3)); print(gwp |> group_by(region) |> summarise(n = n(), gap = mean(question)))
add_number("nGWP", nrow(gwp), 0); add_number("nGWPCountries", length(unique(gwp$code)), 0); add_number("yearsGWP", paste0(min(gwp$year), "--", max(gwp$year)))
add_number("nGWPPoor", sum(gwp$log_gdp_ppp < log10(30000)), 0); add_number("nGWPWDH", nrow(gwp_ours), 0); add_number("nGWPWDHCountries", length(unique(gwp_ours$code)), 0)
for (s in colnames(gwp_stats)) { pct <- grepl("^r2", s); dg <- if (pct) 2 else 2
  add_number(paste0("gwp", camel(s)), gwp_stats["est", s], dg, percent = pct)
  add_number(paste0("gwpLow", camel(s)), gwp_stats[2, s], dg, percent = pct); add_number(paste0("gwpHigh", camel(s)), gwp_stats[3, s], dg, percent = pct) }
for (s in c("r2_ladder", "r2_satisfaction", "slope_question")) add_number(paste0("gwpWDH", camel(s)), gwp_stats_ours[s], 2, percent = grepl("^r2", s))
for (r in c("Africa", "Asia", "Eastern Europe", "Latin America", "Western")) add_number(paste0("gwpGap", camel(r)), mean(gwp$question[gwp$region == r]), 1)
# Share of the cross-country variance of the WVS - Gallup gap (latest common year) accounted for by the Gallup World Poll question gap (latest GWP year)
gwp_latest <- gwp |> group_by(code) |> slice_max(year, with_ties = FALSE) |> ungroup()
gwp_common <- common |> group_by(code) |> slice_max(year, with_ties = FALSE) |> ungroup() |> select(code, gap) |> inner_join(gwp_latest |> select(code, question), by = "code")
gwp_common_stats <- function(d) c(cor_gap_question = cor(d$gap, d$question), var_share_question = cov(d$gap, d$question) / var(d$gap))
gwp_common_ci <- apply(t(sapply(1:n_bootstrap, function(b) gwp_common_stats(gwp_common[sample.int(nrow(gwp_common), replace = TRUE), ]))), 2, quantile, c(0.025, 0.975))
add_number("nGWPCommon", nrow(gwp_common), 0)
for (s in names(gwp_common_stats(gwp_common))) { pct <- s == "var_share_question"
  add_number(paste0("gwpCommon", camel(s)), gwp_common_stats(gwp_common)[s], 2, percent = pct)
  add_number(paste0("gwpCommonLow", camel(s)), gwp_common_ci[1, s], 2, percent = pct); add_number(paste0("gwpCommonHigh", camel(s)), gwp_common_ci[2, s], 2, percent = pct) }
# Direct comparison with the GFS in the countries covered by both surveys
gfs_gwp <- gwp_latest |> select(code, country, gwp_ladder = ladder, gwp_satisfaction = satisfaction, gwp_question = question, gwp_lg = log_gdp_ppp) |>
  inner_join(gfs1 |> select(code, gfs_ladder = ladder, gfs_satisfaction = satisfaction, gfs_question = question, gfs_lg = log_gdp_ppp), by = "code")
r2_in <- function(y, x) cor(y, x)^2
gfs_gwp_stats <- c(n = nrow(gfs_gwp), gwp_r2_ladder = r2_in(gfs_gwp$gwp_ladder, gfs_gwp$gwp_lg), gwp_r2_satisfaction = r2_in(gfs_gwp$gwp_satisfaction, gfs_gwp$gwp_lg),
                   gfs_r2_ladder = r2_in(gfs_gwp$gfs_ladder, gfs_gwp$gfs_lg), gfs_r2_satisfaction = r2_in(gfs_gwp$gfs_satisfaction, gfs_gwp$gfs_lg),
                   gwp_slope_question = unname(coef(lm(gwp_question ~ gwp_lg, gfs_gwp))[2]), gfs_slope_question = unname(coef(lm(gfs_question ~ gfs_lg, gfs_gwp))[2]),
                   cor_questions = cor(gfs_gwp$gwp_question, gfs_gwp$gfs_question), cor_ladders = cor(gfs_gwp$gwp_ladder, gfs_gwp$gfs_ladder),
                   cor_satisfactions = cor(gfs_gwp$gwp_satisfaction, gfs_gwp$gfs_satisfaction))
print(gfs_gwp |> select(country, gwp_question, gfs_question) |> mutate(across(where(is.numeric), \(x) round(x, 2)))); print(round(gfs_gwp_stats, 3))
add_number("nGFSGWP", gfs_gwp_stats["n"], 0); add_number("listGFSGWP", paste(sort(gfs_gwp$country), collapse = ", "))
for (s in names(gfs_gwp_stats)[-1]) add_number(paste0("gfsGWP", camel(s)), gfs_gwp_stats[s], 2, percent = grepl("r2", s))
write.csv(gwp, paste0(tables_folder, "gwp_2007_2009_country_means.csv"), row.names = FALSE)

## (a) Pooled model
common_latest <- common |> group_by(code) |> slice_max(year, with_ties = FALSE) |> ungroup()
pooled <- bind_rows(
  common_latest |> transmute(code, source = "Gallup", is_ladder = 1, scale_1_10 = 0, y = gallup, log_gdp = log_gdp_ppp),
  common_latest |> transmute(code, source = "WVS", is_ladder = 0, scale_1_10 = 1, y = (wvs - 1) * 10 / 9, log_gdp = log_gdp_ppp),
  gfs1 |> transmute(code, source = "GFS", is_ladder = 1, scale_1_10 = 0, y = ladder, log_gdp = log_gdp_ppp),
  gfs1 |> transmute(code, source = "GFS", is_ladder = 0, scale_1_10 = 0, y = satisfaction, log_gdp = log_gdp_ppp),
  fabre_means(fabre) |> left_join(gdp_ten |> select(code, log_gdp_2025), by = "code") |>
    transmute(code, source = "New", is_ladder = as.numeric(grepl("gallup", variant)), scale_1_10 = as.numeric(grepl("_1$", variant)), y = mean_0_10, log_gdp = log_gdp_2025),
  gwp |> transmute(code, source = "GWP", is_ladder = 1, scale_1_10 = 0, y = ladder, log_gdp = log_gdp_ppp), # all country-years with both questions
  gwp |> transmute(code, source = "GWP", is_ladder = 0, scale_1_10 = 0, y = satisfaction, log_gdp = log_gdp_ppp)) |>
  filter(!is.na(y), !is.na(log_gdp)) |>
  group_by(code) |> mutate(lg = mean(log_gdp)) |> ungroup() |> mutate(lg = lg - mean(lg), item = paste(source, is_ladder, scale_1_10), is_satisfaction = 1 - is_ladder,
                                                                     src_wvs = as.numeric(source == "WVS"), src_gfs = as.numeric(source == "GFS"), src_new = as.numeric(source == "New"),
                                                                     src_gwp = as.numeric(source == "GWP"))
#' Pooled model of country mean answers (see the summary above)
#' @param d Stacked data. @param terms Gradient interactions included.
#' @param equal_sources If TRUE, each source gets the same total weight (weight 1 / number of observations of the source), so that sources covering many
#'   countries (the Gallup World Poll 2007-2009) do not dominate the estimation of the question effect. @return fixest model.
pooled_model <- function(d, terms, equal_sources = TRUE) {
  d <- d |> group_by(source) |> mutate(w = if (equal_sources) 1 / n() else 1) |> ungroup() |> mutate(w = w / mean(w))
  feols(as.formula(paste("y ~", paste0("lg:", terms, collapse = " + "), "| code + item")), data = d, weights = ~w, cluster = ~code) }
all_terms <- c("is_satisfaction", "scale_1_10", "src_wvs", "src_gfs", "src_new", "src_gwp") # reference: Gallup's measure (life evaluation, 0-10, Gallup survey)
pooled_specs <- list(all = list(data = pooled, terms = all_terms, equal = TRUE), # main specification: equal weight per source
                     unweighted = list(data = pooled, terms = all_terms, equal = FALSE),
                     no_gwp = list(data = pooled |> filter(source != "GWP"), terms = setdiff(all_terms, "src_gwp"), equal = TRUE),
                     no_gfs = list(data = pooled |> filter(source != "GFS"), terms = setdiff(all_terms, "src_gfs"), equal = TRUE),
                     no_new = list(data = pooled |> filter(source != "New"), terms = setdiff(all_terms, c("src_new", "scale_1_10")), equal = TRUE)) # scale effect not identified (only the WVS uses 1-10)
pooled_models <- lapply(pooled_specs, function(sp) pooled_model(sp$data, sp$terms, sp$equal))
print(etable(pooled_models))
#' Decomposition of the Gallup - WVS difference in income gradients implied by a pooled model
#' @param m Model. @return Named vector: difference, question, scale, survey components and shares.
pooled_decomposition <- function(m) {
  b <- coef(m); get <- function(k) if (paste0("lg:", k) %in% names(b)) unname(b[paste0("lg:", k)]) else 0
  question <- -get("is_satisfaction"); scale <- -get("scale_1_10"); survey <- -get("src_wvs"); total <- question + scale + survey # Gallup - WVS = -(WVS features)
  c(total = total, question = question, scale = scale, survey = survey, share_question = question / total, share_scale = scale / total, share_survey = survey / total)
}
pooled_dec <- pooled_decomposition(pooled_models$all)
by_code <- split(pooled, pooled$code)
pooled_boot <- t(sapply(1:n_bootstrap, function(b) { draw <- sample(names(by_code), replace = TRUE)
  d <- bind_rows(lapply(seq_along(draw), function(i) by_code[[draw[i]]] |> mutate(code = paste0(code, "_", i))))
  tryCatch(pooled_decomposition(pooled_model(d, pooled_specs$all$terms)), error = function(e) rep(NA, 7)) }))
pooled_ci <- apply(pooled_boot, 2, quantile, c(0.025, 0.975), na.rm = TRUE)
print(round(rbind(pooled_dec, pooled_ci, t(sapply(pooled_models[-1], pooled_decomposition))), 3))
# Observed difference in gradients between Gallup and the WVS (stretched to 0-10) across the same country-years, for comparison
observed_diff <- unname(coef(lm(gallup ~ log_gdp_ppp, common_latest))[2] - coef(lm(I((wvs - 1) * 10 / 9) ~ log_gdp_ppp, common_latest))[2])
# Table: one column per model, then the decomposition of the Gallup - WVS difference in gradients
pooled_rows <- c("is_satisfaction" = "Life satisfaction $\\times$ log GDP", "scale_1_10" = "Scale 1--10 $\\times$ log GDP", "src_wvs" = "WVS/EVS $\\times$ log GDP",
                 "src_gfs" = "GFS $\\times$ log GDP", "src_new" = "New survey $\\times$ log GDP",
                 "src_gwp" = "Gallup World Poll 2007--09 $\\times$ log GDP")
cell <- function(m, k) { ct <- coeftable(m); r <- paste0("lg:", k); if (!r %in% rownames(ct)) return(c("", "")) else c(with_stars(ct[r, 1], ct[r, 4], 2), paste0("(", fmt2(ct[r, 2]), ")")) }
dec_cells <- function(m, s, pct = FALSE) { d <- pooled_decomposition(m); if (pct) sub("^-", "\\\\ensuremath{-}", paste0(round(100 * d[s]), "\\%")) else fmt2(d[s]) }
lines <- c("\\begin{tabular}{lccccc}", "\\toprule", "& (1) Equal weight & (2) Unweighted & (3) Without & (4) Without & (5) Without \\\\ & per source & & GWP 2007--09 & GFS & new survey \\\\", "\\midrule",
           unlist(lapply(names(pooled_rows), function(k) c(paste(paste(c(pooled_rows[k], sapply(pooled_models, function(m) cell(m, k)[1])), collapse = " & "), "\\\\"),
                                                           paste(paste(c("", sapply(pooled_models, function(m) cell(m, k)[2])), collapse = " & "), "\\\\[2pt]")))),
           paste("Observations (country $\\times$ measure) &", paste(sapply(pooled_models, nobs), collapse = " & "), "\\\\"),
           paste("Countries &", paste(sapply(pooled_specs, function(sp) length(unique(sp$data$code))), collapse = " & "), "\\\\"), "\\midrule",
           "\\multicolumn{6}{l}{\\textit{Gallup $-$ WVS/EVS difference in income gradients, and its decomposition}} \\\\",
           paste("Difference &", paste(sapply(pooled_models, dec_cells, "total"), collapse = " & "), "\\\\"),
           paste("\\quad due to the question &", paste(sapply(pooled_models, dec_cells, "share_question", TRUE), collapse = " & "), "\\\\"),
           paste("\\quad due to the scale &", paste(sapply(names(pooled_models), function(nm) if ("scale_1_10" %in% pooled_specs[[nm]]$terms) dec_cells(pooled_models[[nm]], "share_scale", TRUE) else "--"), collapse = " & "), "\\\\"),
           paste("\\quad due to the survey &", paste(sapply(pooled_models, dec_cells, "share_survey", TRUE), collapse = " & "), "\\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(lines, paste0(tables_folder, "pooled_jhs.tex"))
for (s in names(pooled_dec)) { pct <- grepl("^share", s)
  add_number(paste0("pooled", camel(s)), pooled_dec[s], 2, percent = pct); add_number(paste0("pooledLow", camel(s)), pooled_ci[1, s], 2, percent = pct); add_number(paste0("pooledHigh", camel(s)), pooled_ci[2, s], 2, percent = pct) }
for (nm in c("unweighted", "no_new", "no_gfs", "no_gwp")) { d <- pooled_decomposition(pooled_models[[nm]]); add_number(paste0("pooledShareQuestion", camel(nm)), d["share_question"], 2, percent = TRUE)
  add_number(paste0("pooledShareSurvey", camel(nm)), d["share_survey"], 2, percent = TRUE) }
ct_all <- coeftable(pooled_models$all)
for (k in all_terms) { add_number(paste0("pooledCoef", camel(k)), ct_all[paste0("lg:", k), 1], 2); add_p(paste0("pPooled", camel(k)), ct_all[paste0("lg:", k), 4]) }
add_number("nPooledObs", nobs(pooled_models$all), 0); add_number("nPooledCountries", length(unique(pooled$code)), 0); add_number("pooledObservedDiff", observed_diff, 2)
add_number("nPooledGallupWVS", nrow(common_latest), 0)

## (b) Happiest countries in Gallup: country-year with the highest value of each indicator (lowest for the shares of unsatisfied), each year and all years
gallup_happiest <- expand.grid(indicator = satisfaction_variables, year = c(as.character(sort(unique(gallup_main$year))), "all"), stringsAsFactors = FALSE)
gallup_happiest$country <- sapply(seq_len(nrow(gallup_happiest)), function(i) {
  d <- if (gallup_happiest$year[i] == "all") gallup_main else gallup_main[gallup_main$year == as.numeric(gallup_happiest$year[i]), ]
  best <- if (gallup_happiest$indicator[i] %in% c("unsatisfied", "dissatisfied")) which.min(d[[gallup_happiest$indicator[i]]]) else which.max(d[[gallup_happiest$indicator[i]]])
  paste(d$country[best], d$year[best]) })
gallup_happiest_counts <- sort(table(sub(" [0-9]{4}$", "", gallup_happiest$country)), decreasing = TRUE)
print(gallup_happiest_counts[1:8])
write_latex_table(data.frame(country = names(gallup_happiest_counts)[1:10], occurrences = as.character(as.vector(gallup_happiest_counts)[1:10]),
                             region = region5_of(countrycode(names(gallup_happiest_counts)[1:10], "country.name", "iso3c", warn = FALSE))),
                  "happiest_countries_gallup.tex", header = "Country & Occurrences as happiest & Region", align = "lcl")
add_number("gallupHappiestFirst", names(gallup_happiest_counts)[1]); add_number("gallupHappiestFirstN", as.vector(gallup_happiest_counts)[1], 0)
add_number("gallupHappiestSecond", names(gallup_happiest_counts)[2]); add_number("gallupHappiestSecondN", as.vector(gallup_happiest_counts)[2], 0)
add_number("gallupHappiestThird", names(gallup_happiest_counts)[3]); add_number("gallupHappiestThirdN", as.vector(gallup_happiest_counts)[3], 0)
add_number("nGallupHappiestCells", nrow(gallup_happiest), 0)
add_number("gallupHappiestMeanAll", gallup_happiest$country[gallup_happiest$indicator == "satisfied_mean" & gallup_happiest$year == "all"])
add_number("gallupHappiestTopTenAll", gallup_happiest$country[gallup_happiest$indicator == "completely_satisfied" & gallup_happiest$year == "all"])

## (c) Other correlates for all WVS indicators and for the Gallup mean ladder (WVS variables of the same country-year)
correlates_all_rows <- bind_rows(lapply(wellbeing_variables, function(y) {
  sh <- shapley_r2(wvs_main, y, list(income = "log10(gdp_ppp)", region = "factor(region)", other = "freedom"))
  data.frame(data = "WVS/EVS", indicator = wellbeing_names[y], t(sapply(names(correlates), function(v) summary(lm(as.formula(paste(y, "~", v)), data = wvs_main))$r.squared)),
             sh_income = sh[1], sh_region = sh[2], sh_freedom = sh[3], check.names = FALSE, row.names = NULL) }))
gallup_correlates <- gallup_main |> select(code, year, satisfied_mean, gdp_ppp, region, growth, log_median_income, log_hfce) |>
  inner_join(wvs_main |> select(code, year, freedom, god, homosexuality, democracy), by = c("code", "year"))
sh_gallup <- shapley_r2(gallup_correlates, "satisfied_mean", list(income = "log10(gdp_ppp)", region = "factor(region)", other = "freedom"))
correlates_all_rows <- bind_rows(correlates_all_rows, data.frame(data = "Gallup", indicator = "Life evaluation (mean)",
  t(sapply(names(correlates), function(v) summary(lm(as.formula(paste("satisfied_mean ~", v)), data = gallup_correlates))$r.squared)),
  sh_income = sh_gallup[1], sh_region = sh_gallup[2], sh_freedom = sh_gallup[3], check.names = FALSE, row.names = NULL))
print(correlates_all_rows)
write_latex_table(correlates_all_rows, "correlates_all_jhs.tex", align = "llcccccccccc", midrule_before = length(wellbeing_variables) + 1,
                  header = paste("Data & Indicator & \\multicolumn{7}{c}{$R^2$ of each variable alone} & \\multicolumn{3}{c}{Shapley: income, region, freedom} \\\\ \\cmidrule(lr){3-9} \\cmidrule(lr){10-12} & &",
                                 "Median inc. & HFCE & Freedom & God & Homosex. & Democracy & Growth & Income & Region & Freedom"))
add_number("RtwoFreedomGallup", summary(lm(satisfied_mean ~ freedom, gallup_correlates))$r.squared, 2, percent = TRUE)
add_number("shapleyFreedomGallup", sh_gallup[3], 2, percent = TRUE); add_number("shapleyFreedomGallupIncome", sh_gallup[1], 2, percent = TRUE); add_number("shapleyFreedomGallupRegion", sh_gallup[2], 2, percent = TRUE)
add_number("nGallupCorrelates", sum(complete.cases(gallup_correlates[, c("satisfied_mean", "freedom", "gdp_ppp", "region")])), 0)
fr <- correlates_all_rows$sh_freedom[correlates_all_rows$data == "WVS/EVS"]; add_number("shapleyFreedomMin", min(fr), 2, percent = TRUE); add_number("shapleyFreedomMax", max(fr), 2, percent = TRUE)
add_number("shapleyFreedomMinName", correlates_all_rows$indicator[correlates_all_rows$data == "WVS/EVS"][which.min(fr)])
assign(".Random.seed", saved_seed_pooled, envir = .GlobalEnv)


##### 4. Export numbers #####
writeLines(paste0("\\newcommand{\\", names(numbers), "}{", unlist(numbers), "\\xspace}"), paste0(tables_folder, "numbers.tex"))
writeLines(capture.output(sessionInfo()), paste0(tables_folder, "session_info.txt"))
