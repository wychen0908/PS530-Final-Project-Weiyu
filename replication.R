suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(countrycode)
  library(survival)
  library(ggplot2)
})
dir.create("output", showWarnings = FALSE)
set.seed(5302026)
raw <- read_csv("data/fdi_markets_2003_2020.csv", col_types = cols(.default = col_character()), show_col_types = FALSE, name_repair = "unique")
duplicate_rows <- sum(duplicated(raw))
f <- raw %>% transmute(id = row_number(), year = as.integer(Year), month = coalesce(match(substr(trimws(Month), 1, 3), month.abb), match(substr(trimws(`Project Date`), 1, 3), month.abb)), company = `Investing company`, parent = `Parent company`, origin = `Source country`, host = `Destination country`, activity = Activity)
rm(raw)
f <- f %>% mutate(iso = countrycode(host, "country.name", "iso3c", warn = FALSE), source = countrycode(origin, "country.name", "iso3c", warn = FALSE), firm = paste(source, company, sep = "::"), time = year * 12 + month, post = as.integer(year >= 2017))
write_csv(f %>% filter(is.na(month)) %>% count(year, origin), "output/unresolved_months.csv")
activities <- c("Manufacturing", "Research & Development", "Sales, Marketing & Support")
eligible <- f %>% filter(year %in% 2014:2019, source %in% c("CHN", "JPN", "KOR"), activity %in% activities, source != iso)
both <- eligible %>%
  group_by(firm) %>%
  summarise(periods = n_distinct(post), .groups = "drop") %>%
  filter(periods == 2)
projects <- semi_join(eligible, both, by = "firm")
write_csv(count(projects, source, post), "output/sample_before_covariates.csv")
shares <- f %>%
  filter(!is.na(iso), source != iso) %>%
  group_by(iso, year) %>%
  summarise(total = n(), chinese = sum(source == "CHN", na.rm = TRUE), .groups = "drop") %>%
  mutate(share = chinese / total)
w <- read_csv("data/wdi_2013_2020.csv", col_types = cols(.default = col_character()), show_col_types = FALSE) %>%
  filter(!is.na(`Country Code`), !is.na(`Series Code`)) %>%
  pivot_longer(matches("YR"), names_to = "year", values_to = "value") %>%
  mutate(year = parse_number(year), value = suppressWarnings(as.numeric(value))) %>%
  select(iso = `Country Code`, year, `Series Code`, value) %>%
  pivot_wider(names_from = `Series Code`, values_from = value)
e <- read_excel("data/fraser_efw.xlsx", sheet = "EFW Ratings", skip = 3) %>% transmute(iso = ISO_Code, year = Year, legal = `Area 2 Legal System & Property Rights -- With Gender Adjustment`)
k <- read_csv("data/chinn_ito_kaopen.csv", show_col_types = FALSE) %>% transmute(iso = ccode, year, kaopen)
p <- read_csv("data/oecd_patents_inventor_2013_2020.csv", show_col_types = FALSE) %>%
  filter(PATENT_AUTHORITIES == "9P50_1") %>%
  transmute(iso = REF_AREA, year = TIME_PERIOD, patents = OBS_VALUE)
g <- read_csv("data/cepii_geodist.csv", show_col_types = FALSE) %>% transmute(source = iso_o, iso = iso_d, ldist = log(distcap))
cy <- w %>%
  left_join(e, by = c("iso", "year")) %>%
  left_join(k, by = c("iso", "year")) %>%
  left_join(p, by = c("iso", "year")) %>%
  left_join(shares, by = c("iso", "year")) %>%
  left_join(shares %>% transmute(iso, year = year + 1, lagshare = share), by = c("iso", "year")) %>%
  mutate(lgdp = log(`NY.GDP.MKTP.PP.CD`), lpc = log(`NY.GDP.PCAP.CD`), growth = `NY.GDP.MKTP.KD.ZG`, lpat = log(patents), lrd = log(`GB.XPD.RSDV.GD.ZS`), llegal = log(legal))
vars <- c("share", "lgdp", "lpc", "growth", "lpat", "lrd", "llegal", "kaopen", "ldist", "prior")
cv <- vars[!vars %in% c("ldist", "prior")]
write_csv(cy %>% filter(year %in% 2014:2019) %>% summarise(across(all_of(cv), ~ sum(!is.finite(.)))) %>% pivot_longer(everything(), names_to = "variable", values_to = "missing_or_nonfinite"), "output/missingness.csv")
cy <- cy %>% filter(year %in% 2014:2019, if_all(all_of(cv), is.finite))
history <- f %>%
  filter(!is.na(time), !is.na(iso), source != iso) %>%
  group_by(firm, iso) %>%
  summarise(first = min(time), .groups = "drop")
# Unknown dates do not become fabricated prior histories. Drop focal dates missing.
choices <- projects %>%
  filter(source %in% c("JPN", "KOR"), !is.na(time)) %>%
  rename(chosen_iso = iso) %>%
  inner_join(cy, by = "year", relationship = "many-to-many") %>%
  filter(source != iso) %>%
  left_join(g, by = c("source", "iso")) %>%
  left_join(history, by = c("firm", "iso")) %>%
  mutate(prior = as.integer(!is.na(first) & first < time), choice = as.integer(iso == chosen_iso)) %>%
  filter(is.finite(ldist)) %>%
  group_by(id) %>%
  filter(sum(choice) == 1, n() > 1) %>%
  ungroup()
stopifnot(all(tapply(choices$choice, choices$id, sum) == 1), !anyDuplicated(choices[c("id", "iso")]))
write_csv(choices %>% group_by(post) %>% summarise(projects = n_distinct(id), firms = n_distinct(firm), rows = n(), chosen_hosts = n_distinct(iso[choice == 1]), candidates = n_distinct(iso), prior_chosen = mean(prior[choice == 1]), share_mean = mean(share), share_sd = sd(share), .groups = "drop"), "output/sample_final.csv")
write_csv(choices %>% count(choice, prior), "output/prior_diagnostic.csv")
write_csv(choices %>% distinct(year, iso) %>% arrange(year, iso), "output/choice_countries.csv")
fit <- function(d, v = vars) clogit(as.formula(paste("choice~", paste(v, collapse = "+"), "+strata(id)")), data = d, method = "efron", cluster = firm, model = TRUE)
main <- lapply(0:1, function(t) fit(filter(choices, post == t)))
increments <- c(.1, rep(log(1.1), 2), 1, rep(log(1.1), 3), 1, log(1.1), 1)
labels <- c("Chinese project share: +10 percentage points", "GDP PPP: +10 percent", "GDP per capita: +10 percent", "GDP growth: +1 percentage point", "PCT inventor patent applications: +10 percent", "R&D/GDP: +10 percent relative", "Legal system index: +10 percent relative", "KAOPEN: +1 index unit", "Capital distance: +10 percent", "Earlier investment: no to yes")
tab <- bind_rows(lapply(1:2, function(i) {
  b <- coef(main[[i]])
  s <- sqrt(diag(vcov(main[[i]])))
  data.frame(period = c("2014-2016", "2017-2019")[i], variable = names(b), contrast = labels, beta = unname(b), se_cluster = s, se_iid = sqrt(diag(main[[i]]$naive.var)), ratio = exp(b * increments), lower = exp((b - 1.96 * s) * increments), upper = exp((b + 1.96 * s) * increments))
}))
write_csv(tab, "output/coefficients.csv")
# Saturated period interactions preserve the split-period point estimates.
for (v in vars) choices[[paste0(v, "_post")]] <- choices[[v]] * choices$post
pooled <- fit(choices, c(vars, paste0(vars, "_post")))
delta <- coef(pooled)["share_post"]
delta_se <- sqrt(vcov(pooled)["share_post", "share_post"])
write_csv(data.frame(change = delta, se = delta_se, lower = delta - 1.96 * delta_se, upper = delta + 1.96 * delta_se), "output/period_change.csv")
# Timing comparison uses exactly the same projects and alternatives in both fits.
common <- choices %>%
  group_by(id) %>%
  filter(all(is.finite(lagshare))) %>%
  ungroup()
ext <- list()
for (t in 0:1) {
  for (spec in c("current_common", "lagged_common", "without_prior")) {
    d <- if (spec == "without_prior") filter(choices, post == t) else filter(common, post == t)
    if (spec == "lagged_common") d$share <- d$lagshare
    m <- fit(d, if (spec == "without_prior") setdiff(vars, "prior") else vars)
    ext[[paste(t, spec)]] <- data.frame(post = t, spec = spec, projects = n_distinct(d$id), beta = coef(m)["share"], se = sqrt(vcov(m)["share", "share"]))
  }
}
extensions <- bind_rows(ext)
write_csv(extensions, "output/extensions.csv")
# Firm pairs bootstrap, preserving all projects and both periods. Integer weights
# are constant within a choice set; Cox denominator adds only a beta-free constant.
B <- as.integer(Sys.getenv("PS530_BOOT", "199"))
firms <- unique(choices$firm)
boot <- matrix(NA_real_, B, 3, dimnames = list(NULL, c("pre", "post", "change")))
for (b in seq_len(B)) {
  counts <- tabulate(sample.int(length(firms), length(firms), replace = TRUE), nbins = length(firms))
  d <- choices
  d$weight <- counts[match(d$firm, firms)]
  d <- d[d$weight > 0, ]
  for (t in 0:1) {
    dd <- d[d$post == t, ]
    mm <- try(clogit(as.formula(paste("choice~", paste(vars, collapse = "+"), "+strata(id)")), data = dd, weights = weight, method = "breslow"), silent = TRUE)
    if (!inherits(mm, "try-error")) boot[b, t + 1] <- coef(mm)["share"]
  }
  boot[b, 3] <- boot[b, 2] - boot[b, 1]
  if (b %% 25 == 0) message("Bootstrap ", b, "/", B)
}
write_csv(as.data.frame(boot), "output/bootstrap_draws.csv")
write_csv(data.frame(parameter = colnames(boot), lower = apply(boot, 2, quantile, .025, na.rm = TRUE), upper = apply(boot, 2, quantile, .975, na.rm = TRUE), successful = colSums(is.finite(boot))), "output/bootstrap_intervals.csv")
ggsave("output/coefficients.png", ggplot(tab, aes(ratio, contrast, color = period)) +
  geom_vline(xintercept = 1, linetype = 2) +
  geom_point(position = position_dodge(width = .5)) +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y", width = .15, position = position_dodge(width = .5)) +
  scale_x_log10() +
  labs(x = "Multiplier of choice odds relative to an unchanged alternative (95% firm-cluster interval)", y = NULL, color = "Period") +
  theme_bw(base_size = 11), width = 10, height = 6, dpi = 160)
saveRDS(list(choices = choices, projects = projects, main = main, pooled = pooled, tab = tab, extensions = extensions, boot = boot, duplicate_rows = duplicate_rows), "output/analysis.rds")
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
write_csv(data.frame(file = list.files("data", full.names = TRUE), md5 = unname(tools::md5sum(list.files("data", full.names = TRUE)))), "output/input_checksums.csv")
message("Analysis complete.")
