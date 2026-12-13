###############################################################################
#  מעבדה בסטטיסטיקה - קבוצת BPD5 - שבוע 8
#  השוואת חמש השיטות על קובץ הבדיקה, ובחירת המודל הסופי שיומלץ לרופא.
#
#  שלבי העבודה (סעיף בקוד לכל שלב, לפי הסדר. פירוט והחלטות: README.md):
#    0. הכנה: הגדרות, כלי עזר, נתונים, חמש השיטות, כלי הערכה, בדיקות     <- בוצע
#    1. חמש השיטות על קובץ הבדיקה: אחוז מתחת לכל אחוזון, בכל שבוע         <- בוצע
#    2. ערכים חוזרים: עד כמה אפשר לדייק בקובץ הבדיקה     <- בוצע
#    3. בחירת המודל הסופי: דיוק, ואחריו השיקולים הנוספים     <- בוצע
#    4. המודל הסופי: קובץ הבדיקה מול קובץ האימון     <- בוצע
#    5. אפיון ההתאמה לפי שבוע הריון     <- בוצע
#    6. אפיון ההתאמה לפי גיל האם     <- בוצע
#    7. אפיון ההתאמה לפי מספר הריון     <- בוצע
#    8. המודל הסופי מול המודל שהציע ה-AI בשבוע 1     <- בוצע
#
#  להריץ מתיקיית השורש: Rscript "week 8/bpd_week8.R"
#  R בסיסי בלבד. quantreg לא נדרשת: המקדמים נקראים מהפלטים של שבוע 7.
#
#  *** כלל השבוע: קובץ הבדיקה נפתח פעם אחת ***
#  בסעיף 0 מסתכלים רק על המבנה של test.csv (גודל, שבועות, חוסרים), ולא מריצים
#  עליו שום מודל. הכלל לבחירת המודל (README, החלטה 2) נכתב לפני שלב 1.
###############################################################################

## ======================== 0. הכנה ==========================================

# ---- 0א. הגדרות --------------------------------------------------------------
TRAIN_PATH <- file.path("week 3", "train.csv")
TEST_PATH  <- file.path("week 3", "test.csv")
OUT_DIR    <- file.path("week 8", "output")
week_out   <- function(n, file) file.path(paste("week", n), "output", file)

PERCENTILES <- c(0.03, 0.05, 0.10, 0.95, 0.975)   # אותם אחוזונים כמו בשבועות 4-7
PCT         <- 100 * PERCENTILES
PCT_LABELS  <- paste0("P", PCT)
BOOT_REPS   <- 1000                                # כמו בשבועות 5 ו-7

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

save_table <- function(df, name) {
  write.csv(df, file.path(OUT_DIR, paste0(name, ".csv")), row.names = FALSE)
}

# ---- 0ב. צבעים ועזרים לגרפים (כמו בשבועות 4-7) -------------------------------
# משמעות קבועה: כתום = המודל שנבחר, כחול = Hadlock, ירוק = Kurmanavicius,
# אפור-כחלחל = חלופה שנשקלה (כל שיטה שלא נבחרה, וגם המודל של ה-AI),
# אפור = הנתונים או ערך רצוי. עד שלב 3 אין מודל נבחר, ולכן אין כתום.
COL_NEW  <- "#C2510F"
COL_OLD  <- "#0B6AA8"
COL_OLD2 <- "#009E73"
COL_ALT  <- "#4F606C"
COL_BULK <- "grey30"
alpha_col <- function(col, a) adjustcolor(col, alpha.f = a)

# עברית בגרפים: מכשיר הגרפים של R לא מסדר טקסט מימין לשמאל, ולכן heb() הופכת
# את המילים והאותיות לסדר החזותי. מספרים ושמות באנגלית נשארים כמו שהם.
# לעטוף בה כל טקסט עברי בגרף.
heb <- function(x) {
  fix_word <- function(w) {
    if (!grepl("[א-ת]", w)) return(w)
    runs <- regmatches(w, gregexpr("[A-Za-z0-9.%|]+|[^A-Za-z0-9.%|]+", w))[[1]]
    is_ltr <- grepl("^[A-Za-z0-9.%|]", runs)
    runs[!is_ltr] <- vapply(runs[!is_ltr], function(r)
      chartr("()[]", ")(][", paste(rev(strsplit(r, "")[[1]]), collapse = "")), "")
    paste(rev(runs), collapse = "")
  }
  one <- function(s) paste(rev(vapply(strsplit(s, " ", fixed = TRUE)[[1]], fix_word, "")),
                           collapse = " ")
  vapply(x, one, "", USE.NAMES = FALSE)
}

# גרפים שנכנסים למצגת מקבלים pointsize = PLOT_PT_SLIDE
PLOT_PT_SLIDE <- 16
# ב-Windows משתמשים במכשיר cairo, כדי ש-heb() תעבוד אותו דבר כמו ב-Mac
PNG_TYPE <- if (.Platform$OS.type == "windows") "cairo" else getOption("bitmapType")
save_plot <- function(name, draw, width = 10, height = 6, pointsize = 12) {
  png(file.path(OUT_DIR, paste0(name, ".png")), width = width, height = height,
      units = "in", res = 150, pointsize = pointsize, type = PNG_TYPE)
  tryCatch(draw(), finally = dev.off())
  invisible(NULL)
}
week_axis <- function() {
  axis(1, at = seq(14, 40, 2))
  axis(1, at = 14:40, labels = FALSE, tcl = -0.25)
}
soft_grid <- function(y_at) abline(v = seq(14, 40, 2), h = y_at, col = "grey92")

# ---- 0ג. הנתונים -------------------------------------------------------------
# bpd במ"מ, pregweek = גיל מדויק בשבועות (ימים חלקי 7), week = שבוע שלם
# (יום 280 מצורף לשבוע 39).
train <- read.csv(TRAIN_PATH, stringsAsFactors = FALSE)
test  <- read.csv(TEST_PATH, stringsAsFactors = FALSE)
required <- c("bpd", "pregweek", "week", "preg_id", "snumber", "year",
              "mom_date", "expected", "preg_num")
stopifnot(all(required %in% names(train)), identical(names(train), names(test)),
          !anyNA(train[c("bpd", "pregweek", "week", "preg_id")]),
          !anyNA(test[c("bpd", "pregweek", "week", "preg_id")]),
          max(train$year) < min(test$year))
WEEKS <- sort(unique(train$week))                       # 14-39
stopifnot(identical(WEEKS, sort(unique(test$week))))

# הריונות שהתחילו ב-2007 ונמשכו ל-2008 נמצאים בשני הקבצים (שבוע 3, סעיף 9).
# מסמנים אותם, כדי שאפשר יהיה לבדוק את קובץ הבדיקה גם בלעדיהם (החלטה 4).
test$in_train  <- test$preg_id %in% train$preg_id
train$in_train <- TRUE

# ---- 0ד. גיל האם ומספר הריון ----------------------------------------------------
# הגדרות זמניות, לפי ההמלצות בהחלטות 6 ו-7. אפשר לשנות אותן כאן בלבד.
# גיל האם: לפי תאריך הלידה המשוער (expected, תאריך SAS) ולא לפי תאריך הבדיקה,
# כדי שהריון לא יעבור קבוצה באמצע. mom_date הוא תאריך הלידה של האם.
AGE_BREAKS <- c(-Inf, 25, 30, 35, 40, Inf)
AGE_LABELS <- c("<25", "25-29", "30-34", "35-39", "40+")
AGE_VALID  <- c(15, 50)      # גיל מחוץ לטווח = כנראה טעות רישום, נחשב חסר
PREG_LABELS   <- c("1", "2", "3", "4+")
PREG_NUM_MAX  <- 20          # מעל זה = כנראה טעות רישום (למשל 83), נחשב חסר
UNKNOWN <- "unknown"

add_groups <- function(d) {
  due <- as.Date(d$expected, origin = "1960-01-01")
  age <- as.numeric(due - as.Date(d$mom_date, "%d/%m/%Y")) / 365.25
  age[!is.na(age) & (age < AGE_VALID[1] | age > AGE_VALID[2])] <- NA
  d$mom_age <- age
  g <- as.character(cut(age, AGE_BREAKS, AGE_LABELS, right = FALSE))
  d$age_group <- factor(ifelse(is.na(g), UNKNOWN, g), levels = c(AGE_LABELS, UNKNOWN))

  # מספר הריון: ערך אחד לכל הריון. אם הוא נרשם רק בחלק מהמדידות, משלימים
  # מהשאר. אם נרשמו באותו הריון ערכים סותרים, הוא נחשב לא ידוע.
  num <- d$preg_num
  num[!is.na(num) & (num < 1 | num > PREG_NUM_MAX)] <- NA
  one_value <- tapply(num, d$preg_id, function(z) {
    z <- unique(z[!is.na(z)])
    if (length(z) == 1) z else NA
  })
  d$preg_order <- as.vector(one_value[as.character(d$preg_id)])
  g <- ifelse(d$preg_order >= 4, "4+", as.character(d$preg_order))
  d$preg_group <- factor(ifelse(is.na(g), UNKNOWN, g), levels = c(PREG_LABELS, UNKNOWN))
  d
}
train <- add_groups(train)
test  <- add_groups(test)
files <- list(train = train, test = test)

# ---- 0ה. מבנה הקבצים (בלי להריץ מודלים על קובץ הבדיקה) --------------------------
# כמה מהנתונים שמהם ה-AI בנה את הטבלה בשבוע 1 שייכים לשנים של קובץ הבדיקה
raw <- read.csv("rawdata.csv")[, c("bpd", "pregweek", "year")]
raw <- raw[complete.cases(raw), ]
data_check <- do.call(rbind, lapply(names(files), function(f) {
  d <- files[[f]]
  same_week <- paste(d$preg_id, d$week)
  data.frame(file = f, check = c(
    "measurements", "pregnancies", "measurements_per_pregnancy", "first_year", "last_year",
    "min_measurements_per_week", "max_measurements_per_week", "bpd_whole_mm_pct",
    "measurements_with_another_from_same_pregnancy_and_week",
    "pregnancies_in_both_files", "measurements_of_pregnancies_in_both_files"),
    value = c(nrow(d), length(unique(d$preg_id)), nrow(d) / length(unique(d$preg_id)),
              min(d$year), max(d$year), min(table(d$week)), max(table(d$week)),
              100 * mean(d$bpd == round(d$bpd)),
              sum(same_week %in% same_week[duplicated(same_week)]),
              length(intersect(train$preg_id, test$preg_id)),
              sum(d$preg_id %in% intersect(train$preg_id, test$preg_id))))
}))
data_check <- rbind(data_check, data.frame(file = "rawdata", check = "rows_from_test_years_pct",
                                           value = 100 * mean(raw$year >= min(test$year))))
save_table(data_check, "00_data_check")
cat("\nFiles:\n"); print(data_check, digits = 5, row.names = FALSE)

# גודל הקבוצות לפי גיל האם ומספר הריון, והמספר הצפוי של מדידות מתחת ל-P3
group_sizes <- do.call(rbind, lapply(names(files), function(f) {
  do.call(rbind, lapply(c("age_group", "preg_group"), function(v) {
    n <- table(files[[f]][[v]])
    data.frame(file = f, variable = v, group = names(n), n_scans = as.vector(n),
               pct_of_file = 100 * as.vector(n) / sum(n),
               n_pregnancies = as.vector(tapply(files[[f]]$preg_id, files[[f]][[v]],
                                                function(z) length(unique(z)), default = 0)),
               expected_below_P3 = 0.03 * as.vector(n))
  }))
}))
save_table(group_sizes, "00_group_sizes")
cat("\nGroups:\n"); print(group_sizes, digits = 3, row.names = FALSE)

# ---- 0ו. השיטות ------------------------------------------------------------------
# ממשק אחיד: לכל שיטה פונקציה q(d, p) שמחזירה את ערך האחוזון p (במ"מ) לכל שורה
# של d. שיטות רציפות משתמשות ב-d$pregweek, וטבלאות שבועיות ב-d$week.
# כל השיטות נקראות מהפלטים של השבוע שבו נבנו, ושום דבר לא מותאם כאן מחדש.

# תרגום שם האיבר ("1", "w", "w^2", "(w-21)^3+") לחזקה ולקשר, כמו בשבוע 7
parse_terms <- function(tab) {
  kn <- suppressWarnings(as.numeric(sub("^\\(w-([0-9.]+)\\).*$", "\\1", tab$term)))
  pw <- rep(3, nrow(tab))                                  # w^3 וכל (w-t)^3+
  pw[tab$term == "1"] <- 0
  pw[tab$term == "w"] <- 1
  pw[tab$term == "w^2"] <- 2
  data.frame(term = tab$term, power = pw, knot = kn, coef = tab$coef)
}
eval_terms <- function(terms, w) {
  value <- numeric(length(w))
  for (i in seq_len(nrow(terms))) {
    base <- if (is.na(terms$knot[i])) w else pmax(w - terms$knot[i], 0)
    value <- value + terms$coef[i] * base^terms$power[i]
  }
  value
}
# נוסחה של שבוע 4: חותך, ואיברים מהצורה (w/10)^חזקה
eval_fp <- function(tab, coef_col, w) {
  value <- rep(tab[[coef_col]][tab$term == "intercept"], length(w))
  for (i in which(tab$term != "intercept")) {
    power <- as.numeric(sub("^\\(w/10\\)\\^", "", tab$term[i]))
    value <- value + tab[[coef_col]][i] * (w / 10)^power
  }
  value
}
# אחוזון בהנחת נורמליות: תוחלת ועוד z כפול סטיית תקן
normal_q <- function(mean_fun, sd_fun)
  function(d, p) mean_fun(d$pregweek) + qnorm(p) * sd_fun(d$pregweek)

# (1) רגרסיה פולינומיאלית (fractional polynomials, שבוע 4)
w4_mean <- read.csv(week_out(4, "04_mean_final_model.csv"))
w4_sd   <- read.csv(week_out(4, "05_sd_final_model.csv"))
fp_q <- normal_q(function(w) eval_fp(w4_mean, "coef", w), function(w) eval_fp(w4_sd, "coef_sd", w))

# (2) רגרסיה בעזרת splines (שבוע 5). קובץ סטיית התקן כבר כולל את sqrt(pi/2)
w5_mean <- parse_terms(read.csv(week_out(5, "04_mean_final_model.csv")))
w5_sd   <- parse_terms(read.csv(week_out(5, "05_sd_final_model.csv")))
spline_q <- normal_q(function(w) eval_terms(w5_mean, w), function(w) eval_terms(w5_sd, w))

# (3) ממוצע וסטיית תקן לפי שבוע, ו-(4) אחוזונים אמפיריים לפי שבוע (שבוע 6)
w6_table <- read.csv(week_out(6, "03_weekly_empirical.csv"))
weekly_q <- function(column) function(d, p) {
  tab <- w6_table[w6_table$percentile == 100 * p, ]
  tab[[column]][match(d$week, tab$week)]
}

# (5) רגרסיית אחוזונים (שבוע 7): נוסחה נפרדת לכל אחוזון
w7_models <- read.csv(week_out(7, "04_final_models.csv"))
quantreg_q <- function(d, p)
  eval_terms(parse_terms(w7_models[w7_models$percentile == 100 * p, ]), d$pregweek)

# חמש השיטות שמתחרות, לפי סדר השבועות
METHODS <- list(polynomial = fp_q, spline = spline_q, weekly_normal = weekly_q("normal"),
                weekly_empirical = weekly_q("empirical"), quantile_regression = quantreg_q)
METHOD_LABELS <- c(polynomial = "רגרסיה פולינומיאלית", spline = "רגרסיה עם splines",
                   weekly_normal = "ממוצע וסטיית תקן לפי שבוע",
                   weekly_empirical = "אחוזונים לפי שבוע",
                   quantile_regression = "רגרסיית אחוזונים")

# נקודות ייחוס, לא מתחרות: העקומות הקיימות (Intro1.pdf)
REFERENCES <- list(
  hadlock = normal_q(function(w) 10 * (-3.08 + 0.41 * w - 0.000061 * w^3),
                     function(w) rep(3, length(w))),
  kurmanavicius = normal_q(function(w) -28.04 + 4.179 * w - 0.0006414 * w^3,
                           function(w) 1.648 + 0.06531 * w))

# המודל של ה-AI משבוע 1 (לשלב 8): טבלת אחוזונים אמפיריים לפי שבוע, כפי שפורסמה.
# ה-AI הגדיר שבוע כחלק השלם של הגיל, ולכן יום 280 נמצא אצלו בשבוע 40.
w1_table <- read.csv(file.path("week1", "output", "03_empirical_clean.csv"), check.names = FALSE)
ai_week1_q <- function(d, p)
  w1_table[[paste0("P", 100 * p)]][match(floor(d$pregweek + 1e-9), w1_table$week)]

# ---- 0ז. כלי הערכה ------------------------------------------------------------------
# כל הכלים מקבלים את הקובץ d, כך שאותו קוד בדיוק משמש לאימון ולבדיקה.

# מטריצת ערכי האחוזונים: שורה לכל מדידה, עמודה לכל אחוזון
q_matrix <- function(q, d) sapply(PERCENTILES, function(p) q(d, p))

# "מתחת" = קטן ממש מהסף. מדידה ששווה לסף לא נספרת (שבוע 7, החלטה 9).
# הסבילות מונעת מרעש עיגול של המחשב להחליט.
EQ_TOL <- 1e-6
below_matrix <- function(q, d) (d$bpd < q_matrix(q, d) - EQ_TOL) * 1
equal_matrix <- function(q, d) (abs(d$bpd - q_matrix(q, d)) <= EQ_TOL) * 1

# אחוז מתחת לסף בכל קבוצה g (שבוע, גיל האם, מספר הריון), עם שני רווחי סמך:
#   בינומי (Clopper-Pearson): כמו בניסוי בינומי, מניח שהמדידות בלתי תלויות.
#   bootstrap לפי הריון: מגרילים הריונות שלמים, ולכן נכון גם כשיש תלות.
# g = NULL: כל הקובץ כקבוצה אחת.
coverage_by_group <- function(flags, d, g = NULL, reps = BOOT_REPS, seed = 2026) {
  g  <- if (is.null(g)) factor(rep("All", nrow(d))) else factor(g)
  gi <- as.integer(g)
  n  <- as.vector(table(g))
  rates <- function(wt) rowsum(flags * wt, gi) / as.vector(rowsum(wt, gi))
  count <- as.vector(rowsum(flags, gi))
  preg  <- match(d$preg_id, unique(d$preg_id))
  set.seed(seed)
  boot <- replicate(reps, {
    wt <- tabulate(sample.int(max(preg), max(preg), replace = TRUE), nbins = max(preg))[preg]
    as.vector(rates(wt))
  })
  boot <- matrix(boot, ncol = reps)
  out <- data.frame(group = rep(levels(g), length(PCT)), percentile = rep(PCT, each = nlevels(g)),
                    n_scans = rep(n, length(PCT)), n_below = count)
  out$observed_pct   <- 100 * out$n_below / out$n_scans
  out$difference_pp  <- out$observed_pct - out$percentile
  out$binom_low_pct  <- 100 * ifelse(count == 0, 0, qbeta(0.025, count, out$n_scans - count + 1))
  out$binom_high_pct <- 100 * ifelse(count == out$n_scans, 1,
                                     qbeta(0.975, count + 1, out$n_scans - count))
  out$boot_low_pct   <- 100 * apply(boot, 1, quantile, 0.025, names = FALSE, na.rm = TRUE)
  out$boot_high_pct  <- 100 * apply(boot, 1, quantile, 0.975, names = FALSE, na.rm = TRUE)
  out$in_binom_ci <- out$binom_low_pct <= out$percentile & out$percentile <= out$binom_high_pct
  out$in_boot_ci  <- out$boot_low_pct <= out$percentile & out$percentile <= out$boot_high_pct
  out
}

# קנס האחוזונים מההרצאה, כמו בשבועות 4-7: לכל אחוזון, ממוצע על השבועות של
# |אחוז מתחת - p| חלקי sqrt(p(1-p)), ואחר כך ממוצע על האחוזונים. נמוך = טוב.
penalty_by_pct <- function(flags, d) {
  weekly <- rowsum(flags, d$week) / as.vector(table(d$week))
  sapply(seq_along(PERCENTILES), function(j) {
    p <- PERCENTILES[j]
    mean(abs(weekly[, j] - p)) / sqrt(p * (1 - p))
  })
}
penalty_total <- function(flags, d) mean(penalty_by_pct(flags, d))

# ---- 0ח. כמה סטייה צפויה מרעש בלבד ---------------------------------------------------
# גם עקומה מושלמת לא תיתן בדיוק p בכל שבוע, כי בכל שבוע יש מספר סופי של מדידות.
# מספר המדידות מתחת לעקומה מושלמת הוא Binomial(n, p). מכאן, לכל קובץ:
#   - הסטייה (בנקודות אחוז) שרעש לבדו לא עובר ב-95% מהמקרים, בערך
#   - הקנס הממוצע של עקומה מושלמת. הוא גבוה יותר בקובץ הקטן, ולכן אסור להשוות
#     ישירות את הקנס של שני הקבצים (החלטה 5).
# החישוב משתמש רק במספר המדידות בכל שבוע, ולא בערכי BPD.
mean_abs_dev <- function(n, p) sum(dbinom(0:n, n, p) * abs(0:n / n - p))
noise <- do.call(rbind, lapply(names(files), function(f) {
  n <- as.vector(table(files[[f]]$week))
  do.call(rbind, lapply(PERCENTILES, function(p) data.frame(
    file = f, week = WEEKS, n_scans = n, percentile = 100 * p, expected_below = n * p,
    noise_pp_95 = 100 * 1.96 * sqrt(p * (1 - p) / n),
    expected_penalty = sapply(n, mean_abs_dev, p = p) / sqrt(p * (1 - p)))))
}))
save_table(noise, "00_expected_noise")
noise_summary <- do.call(rbind, lapply(names(files), function(f) {
  z <- noise[noise$file == f, ]
  data.frame(file = f, perfect_curve_penalty = mean(z$expected_penalty),
             combinations = nrow(z), outside_ci_by_chance = 0.05 * nrow(z),
             mean_noise_pp_P3 = mean(z$noise_pp_95[z$percentile == 3]),
             mean_noise_pp_P10 = mean(z$noise_pp_95[z$percentile == 10]))
}))
save_table(noise_summary, "00_expected_noise_summary")
cat("\nNoise expected from a perfect curve:\n")
print(noise_summary, digits = 3, row.names = FALSE)

# ---- 0ט. בדיקות שהכלים נכונים (על קובץ האימון בלבד) -------------------------------------
# כל שיטה, כפי שנטענה כאן, צריכה לשחזר בדיוק את מה שהשבוע שלה שמר על קובץ האימון:
# אותו אחוז מתחת לעקומה, בכל שבוע ובכל אחוזון.
weekly_rates <- function(q) {
  as.vector(100 * rowsum(below_matrix(q, train), train$week) / as.vector(table(train$week)))
}
saved_rates <- function(tab, value) {
  tab <- tab[tab$week != "All", ]
  tab <- tab[order(tab$percentile, as.numeric(tab$week)), ]
  stopifnot(nrow(tab) == length(WEEKS) * length(PCT))
  tab[[value]]
}
w4_saved <- read.csv(week_out(4, "07_percentile_coverage.csv"))
w5_saved <- read.csv(week_out(5, "07_percentile_coverage.csv"))
w6_saved <- read.csv(week_out(6, "04_weekly_coverage_by_week.csv"))
w7_saved <- read.csv(week_out(7, "07_coverage.csv"))
w6_pick  <- function(m) saved_rates(w6_saved[w6_saved$method == m & w6_saved$evaluation == "in_sample", ], "below_pct")
w7_pick  <- function(m) w7_saved[w7_saved$model == m & w7_saved$evaluation == "fitted", ]
w6_pen   <- read.csv(week_out(6, "08_penalty.csv"))
w7_pen   <- read.csv(week_out(7, "07_penalty.csv"))

# ה-bootstrap משחזר את רווחי הסמך של שבוע 7 (אותו seed ואותו סדר הריונות)
qr_cov <- coverage_by_group(below_matrix(quantreg_q, train), train, train$week)

max_diff <- function(a, b) max(abs(a - b))
prep_checks <- data.frame(check = c(
    "polynomial: weekly % below = week 4 output",
    "spline: weekly % below = week 5 output",
    "weekly normal: weekly % below = week 6 output",
    "weekly empirical: weekly % below = week 6 output",
    "quantile regression: weekly % below = week 7 output",
    "hadlock: weekly % below = week 7 output",
    "kurmanavicius: weekly % below = week 7 output",
    "penalty of weekly normal = week 6 output",
    "penalty of quantile regression = week 7 output",
    "bootstrap CI (low) of quantile regression = week 7 output",
    "bootstrap CI (high) of quantile regression = week 7 output",
    "AI week 1 table covers every training measurement (missing thresholds)"),
  value = c(
    max_diff(weekly_rates(METHODS$polynomial),
             saved_rates(w4_saved[w4_saved$model == "Fractional polynomials", ], "observed_pct")),
    max_diff(weekly_rates(METHODS$spline), saved_rates(w5_saved[w5_saved$model == "spline", ], "observed_pct")),
    max_diff(weekly_rates(METHODS$weekly_normal), w6_pick("week_normal")),
    max_diff(weekly_rates(METHODS$weekly_empirical), w6_pick("week_empirical")),
    max_diff(weekly_rates(METHODS$quantile_regression), saved_rates(w7_pick("quantile regression"), "observed_pct")),
    max_diff(weekly_rates(REFERENCES$hadlock), saved_rates(w7_pick("hadlock"), "observed_pct")),
    max_diff(weekly_rates(REFERENCES$kurmanavicius), saved_rates(w7_pick("kurmanavicius"), "observed_pct")),
    abs(penalty_total(below_matrix(METHODS$weekly_normal, train), train) -
          w6_pen$penalty[w6_pen$method == "week_normal" & w6_pen$evaluation == "in_sample"]),
    abs(penalty_total(below_matrix(quantreg_q, train), train) -
          w7_pen$penalty[w7_pen$model == "quantile regression" & w7_pen$evaluation == "fitted"]),
    max_diff(qr_cov$boot_low_pct, saved_rates(w7_pick("quantile regression"), "ci_low_pct")),
    max_diff(qr_cov$boot_high_pct, saved_rates(w7_pick("quantile regression"), "ci_high_pct")),
    sum(is.na(q_matrix(ai_week1_q, train)))))
prep_checks$passed <- abs(prep_checks$value) < 1e-6
save_table(prep_checks, "00_prep_checks")
cat("\nPreparation checks (training file only):\n")
print(prep_checks, digits = 3, row.names = FALSE)
stopifnot(all(prep_checks$passed))

cat("\nStage 0 done. No model was run on the test file.\n")

## ======================== 1. חמש השיטות על קובץ הבדיקה ========================
# מטרה: לכל שיטה, שבוע ואחוזון: אחוז המדידות בקובץ הבדיקה שמתחת לסף, עם רווח סמך.
# לפי החלטות 1-4 ב-README, שנקבעו לפני ההרצה.
# פלטים: 01_test_coverage.csv, 01_test_table.csv, 01_test_summary.csv,
#        01_test_coverage.png (נוצר בסוף סעיף 3, אחרי שידוע מי נבחר)

# ---- 1א. אחוז מתחת לכל סף, בכל שבוע ובכל הקובץ -----------------------------------
ALL_MODELS <- c(METHODS, REFERENCES)
flags_test <- lapply(ALL_MODELS, below_matrix, d = test)
stopifnot(!anyNA(unlist(flags_test)))
test_coverage <- do.call(rbind, lapply(names(ALL_MODELS), function(m) rbind(
  data.frame(method = m, coverage_by_group(flags_test[[m]], test)),
  data.frame(method = m, coverage_by_group(flags_test[[m]], test, test$week)))))
names(test_coverage)[names(test_coverage) == "group"] <- "week"
save_table(test_coverage, "01_test_coverage")

# ---- 1ב. הטבלה הפשוטה: שורה לכל שיטה, עמודה לכל אחוזון ------------------------------
overall <- test_coverage[test_coverage$week == "All", ]
test_table <- do.call(rbind, lapply(names(ALL_MODELS), function(m) {
  z <- overall[overall$method == m, ]
  data.frame(method = m, t(setNames(z$observed_pct, PCT_LABELS)))
}))
save_table(test_table, "01_test_table")
cat("\nTEST FILE: % of measurements below each percentile, all weeks:\n")
print(test_table, digits = 3, row.names = FALSE)

# ---- 1ג. סיכום לכל שיטה, לפי שבוע ---------------------------------------------------
# בתוך שבוע משתמשים ברווח הבינומי (החלטה 3)
by_week <- test_coverage[test_coverage$week != "All", ]
test_summary <- do.call(rbind, lapply(names(ALL_MODELS), function(m) {
  z <- by_week[by_week$method == m, ]
  worst <- which.max(abs(z$difference_pp))
  out <- tapply(!z$in_binom_ci, factor(z$percentile, levels = PCT), sum)
  data.frame(method = m, penalty = penalty_total(flags_test[[m]], test),
             t(setNames(penalty_by_pct(flags_test[[m]], test), paste0("penalty_", PCT_LABELS))),
             outside_ci_of_130 = sum(out), t(setNames(as.vector(out), paste0("outside_", PCT_LABELS))),
             mean_abs_error_pp = mean(abs(z$difference_pp)),
             max_error_pp = z$difference_pp[worst], max_error_week = z$week[worst],
             max_error_percentile = z$percentile[worst],
             equal_to_threshold_pct = 100 * mean(equal_matrix(ALL_MODELS[[m]], test)))
}))
save_table(test_summary, "01_test_summary")
cat("\nTEST FILE: summary by week (a perfect curve has a penalty of about",
    round(noise_summary$perfect_curve_penalty[noise_summary$file == "test"], 4), "):\n")
print(test_summary, digits = 3, row.names = FALSE)


## ======================== 2. ערכים חוזרים בקובץ הבדיקה =======================
# מטרה: להראות שגם הסף הטוב ביותר לא יכול לתת בדיוק p, כי ערכי BPD חוזרים.
# אותו חישוב כמו בשבוע 6 (סעיף 5 שם), על קובץ הבדיקה.
# פלטים: 02_test_ties.csv, 02_test_ties_summary.csv

# עם סף אחד לכל שבוע, אחוז המדידות מתחתיו יכול לקבל רק ערכים מסוימים: 0, ואחרי
# כל ערך BPD שונה קופצים באחוז המדידות ששוות לו. מחפשים את האפשרי הקרוב ביותר ל-p.
test_ties <- do.call(rbind, lapply(WEEKS, function(w) {
  z <- test$bpd[test$week == w]
  values <- sort(unique(z))
  share  <- as.vector(table(factor(z, levels = values))) / length(z)
  below  <- c(0, cumsum(share))                       # כל האחוזים האפשריים
  do.call(rbind, lapply(PERCENTILES, function(p) {
    k <- which(below[-1] >= p - 1e-12)[1]             # הערך שבו נופל האחוזון
    best <- below[which.min(abs(below - p))]
    data.frame(week = w, percentile = 100 * p, n_scans = length(z), distinct_values = length(values),
               tie_value_mm = values[k], measurements_at_value = round(share[k] * length(z)),
               below_value_pct = 100 * below[k], up_to_value_pct = 100 * below[k + 1],
               best_possible_pct = 100 * best, best_error_pp = 100 * abs(best - p))
  }))
}))
save_table(test_ties, "02_test_ties")
test_ties_summary <- do.call(rbind, lapply(PCT, function(p) {
  z <- test_ties[test_ties$percentile == p, ]
  f <- by_week[by_week$method == "quantile_regression" & by_week$percentile == p, ]
  data.frame(percentile = p, weeks_exact = sum(z$best_error_pp < 1e-9),
             mean_jump_pp = mean(z$up_to_value_pct - z$below_value_pct),
             max_jump_pp = max(z$up_to_value_pct - z$below_value_pct),
             mean_best_error_pp = mean(z$best_error_pp), max_best_error_pp = max(z$best_error_pp),
             quantile_regression_mean_error_pp = mean(abs(f$difference_pp)))
}))
save_table(test_ties_summary, "02_test_ties_summary")
cat("\nTIES on the test file (one threshold per week):\n")
print(test_ties_summary, digits = 3, row.names = FALSE)


## ======================== 3. בחירת המודל הסופי ================================
# מטרה: להכריז על מודל אחד, לפי הכלל של החלטה 2: קודם דיוק לפי שבוע, ורק בין
# שיטות שאי אפשר להבדיל ביניהן, השיקולים הנוספים. הכלל נקבע לפני ההרצה.
# פלטים: 03_considerations.csv, 03_choice.csv, 03_choice_sensitivity.csv,
#        03_choice.png

# ---- 3א. השיקולים הנוספים, וסדר ההכרעה בתיקו -----------------------------------------
# תכונות של השיטות, לא תוצאות. הסדר: סף שמשתנה בתוך השבוע, נוסחה, אחוזונים נוספים,
# מעט מקדמים.
considerations <- data.frame(
  method = c("polynomial", "spline", "weekly_normal", "weekly_empirical", "quantile_regression"),
  changes_within_week = c(TRUE, TRUE, FALSE, FALSE, TRUE),
  formula             = c(TRUE, TRUE, FALSE, FALSE, TRUE),
  any_percentile      = c(TRUE, TRUE, TRUE, FALSE, FALSE),
  n_coefficients      = c(nrow(w4_mean) + nrow(w4_sd), nrow(w5_mean) + nrow(w5_sd),
                          2 * length(WEEKS), nrow(w6_table), nrow(w7_models)))
considerations <- considerations[order(!considerations$changes_within_week, !considerations$formula,
                                       !considerations$any_percentile, considerations$n_coefficients), ]
considerations$tie_rank <- seq_len(nrow(considerations))
save_table(considerations, "03_considerations")

# ---- 3ב. הפעלת הכלל -------------------------------------------------------------------
# קנס של כל השיטות ב-reps הגרלות של הריונות עם החזרה. אותן הגרלות לכל השיטות.
# מחזיר מטריצה: שורה לכל הגרלה, עמודה לכל שיטה.
boot_penalties <- function(flag_list, d, reps = BOOT_REPS, seed = 2026) {
  flags <- do.call(cbind, flag_list)
  p     <- rep(PERCENTILES, length(flag_list))
  owner <- rep(seq_along(flag_list), each = length(PERCENTILES))
  preg  <- match(d$preg_id, unique(d$preg_id))
  set.seed(seed)
  out <- t(replicate(reps, {
    wt <- tabulate(sample.int(max(preg), max(preg), replace = TRUE), nbins = max(preg))[preg]
    weekly <- rowsum(flags * wt, d$week) / as.vector(rowsum(wt, d$week))
    by_col <- colMeans(abs(sweep(weekly, 2, p))) / sqrt(p * (1 - p))
    as.vector(tapply(by_col, owner, mean))
  }))
  colnames(out) <- names(flag_list)
  out
}
apply_rule <- function(d) {
  flag_list <- lapply(METHODS, below_matrix, d = d)
  penalty <- sapply(flag_list, penalty_total, d = d)
  leader  <- names(which.min(penalty))
  diffs   <- boot_penalties(flag_list, d)
  diffs   <- diffs - diffs[, leader]
  tab <- data.frame(method = names(METHODS), penalty = penalty, is_leader = names(METHODS) == leader,
                    diff_from_leader = penalty - penalty[leader],
                    boot_mean_diff = colMeans(diffs),
                    diff_low  = apply(diffs, 2, quantile, 0.025, names = FALSE),
                    diff_high = apply(diffs, 2, quantile, 0.975, names = FALSE))
  tab$tied_with_leader <- tab$is_leader | (tab$diff_low <= 0 & 0 <= tab$diff_high)
  # לבדיקת רגישות בלבד, לא חלק מהכלל: באיזה חלק מההגרלות המובילה טובה יותר, והטווח
  # אחרי תיקון ההטיה שצוינה מראש (מזיזים אותו כך שהמרכז יהיה ההפרש שנצפה)
  shift <- tab$diff_from_leader - tab$boot_mean_diff
  tab$leader_better_pct <- ifelse(tab$is_leader, NA, 100 * colMeans(diffs > 0))
  tab$centred_low  <- tab$diff_low + shift
  tab$centred_high <- tab$diff_high + shift
  tab$tie_rank <- considerations$tie_rank[match(tab$method, considerations$method)]
  candidates <- tab[tab$tied_with_leader, ]
  tab$rule_choice <- tab$method == candidates$method[which.min(candidates$tie_rank)]
  tab[order(tab$penalty), ]
}
choice <- apply_rule(test)
# ההכרזה (README, החלטה 2א): הצוות בחר ברגרסיית אחוזונים, המדויקת ביותר, אף שהכלל
# בחר ברגרסיה הפולינומיאלית. זו סטייה מהכלל אחרי שראינו את התוצאות, והיא מתועדת.
# שלבים 4-8 משתמשים רק ב-FINAL.
FINAL <- "quantile_regression"
choice$final_model <- choice$method == FINAL
save_table(choice, "03_choice")
cat("\nCHOICE on the test file (decision 2):\n")
print(choice, digits = 3, row.names = FALSE)
cat("Rule's choice:", choice$method[choice$rule_choice], "| Final model (decision 2a):", FINAL, "\n")

# ---- 3ג. רגישות: בלי ההריונות שנמצאים גם באימון (החלטה 4) --------------------------------
choice_new_only <- apply_rule(test[!test$in_train, ])
save_table(choice_new_only, "03_choice_sensitivity")
cat("\nSame rule without pregnancies that are also in the training file (",
    sum(!test$in_train), " measurements):\n", sep = "")
print(choice_new_only, digits = 3, row.names = FALSE)

# ---- 3ד. גרפים ---------------------------------------------------------------------------
method_col <- function(m) if (m == FINAL) COL_NEW else COL_ALT

# ההפרש של כל שיטה מהמובילה, עם הטווח של 95% מההגרלות
save_plot("03_choice", function() {
  z <- choice[!choice$is_leader, ]
  z <- z[order(-z$penalty), ]
  y <- seq_len(nrow(z))
  par(mar = c(5, 1.5, 4, 15))
  plot(NA, xlim = range(0, z$diff_low, z$diff_high), ylim = c(0.5, nrow(z) + 0.5), yaxt = "n",
       xlab = heb("הפרש הקנס מהשיטה המובילה"), ylab = "",
       main = heb("האם ההפרש מהשיטה המובילה יכול להיות מקרי"))
  abline(v = 0, lty = 2, col = "grey50")
  cols <- sapply(z$method, method_col)
  segments(z$diff_low, y, z$diff_high, y, col = cols, lwd = 3)
  points(z$diff_from_leader, y, pch = 16, cex = 1.6, col = cols)
  axis(4, at = y, labels = heb(METHOD_LABELS[z$method]), las = 1, tick = FALSE)
  mtext(heb(paste("המובילה:", METHOD_LABELS[choice$method[choice$is_leader]])), side = 3, line = 0.3)
}, width = 10, height = 5, pointsize = PLOT_PT_SLIDE)

# אחוז מתחת לסף בכל שבוע: שורה לכל שיטה, עמודה לכל אחוזון. הרצועה האפורה היא
# הסטייה שרעש לבדו לא עובר ב-95% מהמקרים בערך. נקודה מלאה: היעד מחוץ לרווח הסמך.
save_plot("01_test_coverage", function() {
  par(mfrow = c(length(METHODS), length(PCT)), mar = c(2, 2.6, 2.4, 0.5), oma = c(2.5, 2, 0.5, 0.5))
  for (m in names(METHODS)) for (p in PCT) {
    z  <- by_week[by_week$method == m & by_week$percentile == p, ]
    ns <- noise[noise$file == "test" & noise$percentile == p, ]
    same_p <- by_week[by_week$method %in% names(METHODS) & by_week$percentile == p, ]
    plot(NA, xlim = range(WEEKS), ylim = range(same_p$observed_pct), xlab = "", ylab = "", las = 1)
    polygon(c(ns$week, rev(ns$week)), c(p - ns$noise_pp_95, rev(p + ns$noise_pp_95)),
            col = "grey88", border = NA)
    abline(h = p, col = "grey50", lty = 2)
    lines(as.numeric(z$week), z$observed_pct, col = alpha_col(method_col(m), 0.5))
    points(as.numeric(z$week), z$observed_pct, pch = 21, col = method_col(m), cex = 1.1,
           bg = ifelse(z$in_binom_ci, "white", method_col(m)))
    title(main = paste0(heb(METHOD_LABELS[m]), "  P", p), cex.main = 0.95)
    box()
  }
  mtext(heb("שבוע הריון"), side = 1, outer = TRUE, line = 1)
  mtext(heb("אחוז המדידות מתחת לסף"), side = 2, outer = TRUE, line = 0.5)
}, width = 16, height = 13, pointsize = 13)


# העקומות של המודל הסופי על נתוני קובץ הבדיקה, ולצידן Hadlock (השיטה שבשימוש היום)
save_plot("03_final_curves", function() {
  par(mar = c(4.5, 4.8, 3, 5))
  w <- data.frame(pregweek = seq(14, 40, 0.05))
  plot(test$pregweek, test$bpd, pch = 16, cex = 0.35, col = alpha_col(COL_BULK, 0.18), xaxt = "n", las = 1,
       xlim = c(14, 40), xlab = heb("שבוע הריון"), ylab = heb("BPD במ\"מ"),
       main = heb("המודל הסופי על נתוני קובץ הבדיקה"))
  week_axis()
  for (p in PERCENTILES) {
    lines(w$pregweek, REFERENCES$hadlock(w, p), col = COL_OLD, lwd = 1.5, lty = 2)
    lines(w$pregweek, METHODS[[FINAL]](w, p), col = COL_NEW, lwd = 2.5)
  }
  ends <- sapply(PERCENTILES, function(p) METHODS[[FINAL]](data.frame(pregweek = 40), p))
  axis(4, at = c(mean(ends[1:3]), mean(ends[4:5])), labels = c("P3, P5, P10", "P95, P97.5"), las = 1,
       tick = FALSE, line = -0.8, cex.axis = 0.7, col.axis = COL_NEW)
  legend("topleft", bty = "n", lwd = c(2.5, 1.5, NA), lty = c(1, 2, NA), pch = c(NA, NA, 16),
         col = c(COL_NEW, COL_OLD, COL_BULK), legend = c(heb("המודל הסופי"), "Hadlock", heb("מדידות")))
}, width = 11, height = 6.5, pointsize = PLOT_PT_SLIDE)


# אותו גרף בגרסה למצגת: פחות קווים, ועיצוב כמו בגרפי PowerPoint של שאר השקפים
# (רשת אפורה דקה, בלי מסגרת, כותרת כחולה-כהה, תווית ליד כל קו). P10 ו-P95 מודגשים
# כי רק אותם משווים ל-Hadlock. הרקע האפור: שבועות 22-25.
save_plot("03_final_curves_slide", function() {
  ink <- "#4F606C"; navy <- "#14303F"
  par(mar = c(3.4, 3.6, 2, 6.2), mgp = c(2.2, 0.6, 0), col.axis = ink, col.lab = ink, cex.axis = 0.9, cex.lab = 0.95)
  w <- data.frame(pregweek = seq(14, 40, 0.05))
  plot(NA, xlim = c(14, 40), ylim = c(20, 105), xaxt = "n", yaxt = "n", bty = "n", xaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("BPD במ\"מ"))
  title(main = heb("המודל הסופי על 13,291 המדידות של קובץ הבדיקה"), col.main = navy, font.main = 1, cex.main = 1.1)
  rect(22, 20, 26, 105, col = "#EEF3F6", border = NA)
  abline(h = seq(20, 100, 20), col = "#E3E8EC")
  axis(2, at = seq(20, 100, 20), las = 1, tick = FALSE)
  axis(1, at = seq(14, 40, 2), col = "#B9C3CA"); axis(1, at = 14:40, labels = FALSE, tcl = -0.25, col = "#B9C3CA")
  points(test$pregweek, test$bpd, pch = 16, cex = 0.3, col = alpha_col("#8C969E", 0.25))
  for (p in PERCENTILES) {
    main_p <- p %in% c(0.10, 0.95)
    lines(w$pregweek, METHODS[[FINAL]](w, p), col = if (main_p) COL_NEW else "#E3A07A", lwd = if (main_p) 3.5 else 2)
  }
  for (p in c(0.10, 0.95)) lines(w$pregweek, REFERENCES$hadlock(w, p), col = COL_OLD, lwd = 2.5, lty = 2)
  # תוויות בצד ימין, מרווחות כדי שלא ייגעו זו בזו
  at <- c(80.5, 85.5, 90.5, 96.5, 101.5)
  text(40.3, at, PCT_LABELS, xpd = NA, adj = 0, cex = 0.85, col = ifelse(PCT %in% c(10, 95), COL_NEW, "#C98158"),
       font = ifelse(PCT %in% c(10, 95), 2, 1))
  text(24, 100, heb("שבועות 22 עד 25"), col = ink, cex = 0.85)
  legend(14.3, 104, bty = "n", lwd = c(3.5, 2, 2.5, NA), lty = c(1, 1, 2, NA), pch = c(NA, NA, NA, 16), cex = 0.88,
         col = c(COL_NEW, "#E3A07A", COL_OLD, "#8C969E"), text.col = ink,
         legend = c(heb("המודל הסופי P10 ו P95"), heb("המודל הסופי שאר האחוזונים"), "Hadlock P10, P95", heb("מדידות")))
}, width = 12.1, height = 4.1, pointsize = 15)


## ======================== 4. קובץ הבדיקה מול קובץ האימון =====================
# מטרה: האם היה חשוב לחלק לאימון ולבדיקה, או שטיב המודל דומה בשני הקבצים?
# לפי החלטה 5. קובץ האימון גדול פי 3.3 ולכן הרעש בו קטן יותר, ומשווים רק אחרי
# שמנטרלים את הגודל.
# פלטים: 04_train_vs_test.csv, 04_penalty_vs_noise.csv, 04_same_size.csv,
#        04_by_year.csv, 04_train_vs_test.png, 04_same_size.png
final_q     <- METHODS[[FINAL]]
flags_final <- lapply(files, function(d) below_matrix(final_q, d))

# ---- 4א. אחוז מתחת לכל סף, בכל השבועות יחד, וההפרש בין הקבצים -----------------------------
# רווח סמך להפרש: bootstrap לפי הריון, בנפרד בכל קובץ
boot_overall <- function(flags, d, seed) {
  preg <- match(d$preg_id, unique(d$preg_id))
  set.seed(seed)
  t(replicate(BOOT_REPS, {
    wt <- tabulate(sample.int(max(preg), max(preg), replace = TRUE), nbins = max(preg))[preg]
    100 * colSums(flags * wt) / sum(wt)
  }))
}
diff_boot <- boot_overall(flags_final$test, test, 2026) - boot_overall(flags_final$train, train, 2027)
train_vs_test <- data.frame(percentile = PCT,
  train_pct = 100 * colMeans(flags_final$train), test_pct = 100 * colMeans(flags_final$test))
train_vs_test$test_minus_train_pp <- train_vs_test$test_pct - train_vs_test$train_pct
train_vs_test$ci_low_pp  <- apply(diff_boot, 2, quantile, 0.025, names = FALSE)
train_vs_test$ci_high_pp <- apply(diff_boot, 2, quantile, 0.975, names = FALSE)
save_table(train_vs_test, "04_train_vs_test")
cat("\nTRAIN vs TEST, final model, % below (all weeks):\n")
print(train_vs_test, digits = 3, row.names = FALSE)

# ---- 4ב. הקנס לפי שבוע, מול עקומה מושלמת באותו קובץ -----------------------------------------
count_outside <- function(flags, d) {           # צירופי שבוע ואחוזון מחוץ לרווח הבינומי
  x <- rowsum(flags, d$week)
  n <- matrix(as.vector(table(d$week)), nrow(x), ncol(x))
  p <- matrix(PERCENTILES, nrow(x), ncol(x), byrow = TRUE)
  low  <- ifelse(x == 0, 0, qbeta(0.025, x, n - x + 1))
  high <- ifelse(x == n, 1, qbeta(0.975, x + 1, n - x))
  sum(low > p | high < p)
}
penalty_vs_noise <- do.call(rbind, lapply(names(files), function(f) data.frame(
  file = f, penalty = penalty_total(flags_final[[f]], files[[f]]),
  perfect_curve_penalty = noise_summary$perfect_curve_penalty[noise_summary$file == f],
  outside_ci_of_130 = count_outside(flags_final[[f]], files[[f]]))))
penalty_vs_noise$excess <- penalty_vs_noise$penalty - penalty_vs_noise$perfect_curve_penalty
save_table(penalty_vs_noise, "04_penalty_vs_noise")
stopifnot(penalty_vs_noise$outside_ci_of_130[2] ==
            test_summary$outside_ci_of_130[test_summary$method == FINAL])
cat("\nPenalty by week against a perfect curve:\n")
print(penalty_vs_noise, digits = 3, row.names = FALSE)

# ---- 4ג. גודל מול גודל: דגימות של הריונות מהאימון ---------------------------------------------
# בכל דגימה 5,544 הריונות מהאימון (כמו בקובץ הבדיקה), בלי החזרה
n_test_preg <- length(unique(test$preg_id))
train_ids   <- unique(train$preg_id)
set.seed(2026)
same_size <- as.data.frame(t(replicate(BOOT_REPS, {
  keep <- train$preg_id %in% sample(train_ids, n_test_preg)
  c(n_scans = sum(keep), penalty = penalty_total(flags_final$train[keep, ], train[keep, ]),
    outside_ci_of_130 = count_outside(flags_final$train[keep, ], train[keep, ]))
})))
summarise_same <- function(x, observed) data.frame(
  train_samples_mean = mean(x), train_samples_low = quantile(x, 0.025, names = FALSE),
  train_samples_high = quantile(x, 0.975, names = FALSE), train_samples_max = max(x), test = observed)
same_size_summary <- rbind(
  data.frame(measure = "measurements", summarise_same(same_size$n_scans, nrow(test))),
  data.frame(measure = "penalty", summarise_same(same_size$penalty, penalty_vs_noise$penalty[2])),
  data.frame(measure = "outside_ci_of_130",
             summarise_same(same_size$outside_ci_of_130, penalty_vs_noise$outside_ci_of_130[2])))
save_table(same_size_summary, "04_same_size")
cat("\nTraining samples of the same size as the test file:\n")
print(same_size_summary, digits = 3, row.names = FALSE)

# ---- 4ד. כל שנה בנפרד: האם רק שנות הבדיקה חורגות --------------------------------------------------
# הקנס של כל שנה פחות הקנס של עקומה מושלמת עם אותו מספר מדידות בכל שבוע.
# שנת 2010 לא נכנסת: יש בה 6 מדידות.
perfect_penalty <- function(d) {
  n <- as.vector(table(d$week))
  mean(sapply(PERCENTILES, function(p) mean(sapply(n, mean_abs_dev, p = p)) / sqrt(p * (1 - p))))
}
by_year <- do.call(rbind, lapply(names(files), function(f) {
  d <- files[[f]]
  do.call(rbind, lapply(setdiff(sort(unique(d$year)), 2010), function(y) {
    k <- d$year == y
    stopifnot(all(WEEKS %in% d$week[k]))
    data.frame(file = f, year = y, n_scans = sum(k), min_per_week = min(table(d$week[k])),
               penalty = penalty_total(flags_final[[f]][k, ], d[k, ]),
               perfect_curve_penalty = perfect_penalty(d[k, ]),
               t(setNames(100 * colMeans(flags_final[[f]][k, ]), PCT_LABELS)))
  }))
}))
by_year$excess <- by_year$penalty - by_year$perfect_curve_penalty
save_table(by_year, "04_by_year")
cat("\nFinal model by year:\n"); print(by_year, digits = 3, row.names = FALSE)

# ---- 4ה. גרפים ----------------------------------------------------------------------------------------
save_plot("04_train_vs_test", function() {
  par(mfrow = c(2, 3), mar = c(4, 4.2, 2.5, 0.8))
  weekly <- lapply(names(files), function(f)
    100 * rowsum(flags_final[[f]], files[[f]]$week) / as.vector(table(files[[f]]$week)))
  for (j in seq_along(PCT)) {
    ns <- noise[noise$file == "test" & noise$percentile == PCT[j], ]
    plot(NA, xlim = range(WEEKS), ylim = range(weekly[[1]][, j], weekly[[2]][, j], PCT[j] + ns$noise_pp_95 * 0.9,
                                              PCT[j] - ns$noise_pp_95 * 0.9),
         las = 1, xlab = heb("שבוע הריון"), ylab = heb("אחוז מתחת לסף"), main = PCT_LABELS[j])
    polygon(c(WEEKS, rev(WEEKS)), c(PCT[j] - ns$noise_pp_95, rev(PCT[j] + ns$noise_pp_95)),
            col = "grey90", border = NA)
    abline(h = PCT[j], lty = 2, col = "grey50")
    lines(WEEKS, weekly[[1]][, j], col = COL_NEW, lwd = 2, lty = 3)
    lines(WEEKS, weekly[[2]][, j], col = COL_NEW, lwd = 2.5)
    box()
  }
  plot.new()
  legend("center", bty = "n", cex = 1.1, lwd = c(2.5, 2, 1, NA), lty = c(1, 3, 2, NA), seg.len = 2.5,
         pch = c(NA, NA, NA, 15), pt.cex = 2.5, col = c(COL_NEW, COL_NEW, "grey50", "grey90"),
         legend = heb(c("קובץ הבדיקה", "קובץ האימון", "היעד", "רעש צפוי בקובץ הבדיקה")))
}, width = 14, height = 8, pointsize = PLOT_PT_SLIDE)

save_plot("04_same_size", function() {
  par(mar = c(5, 5, 3, 1))
  obs <- penalty_vs_noise$penalty[2]
  h <- hist(same_size$penalty, breaks = 25, plot = FALSE)
  plot(h, xlim = c(0.025, 0.07), xaxt = "n", col = "grey80", border = "white", las = 1,
       xlab = heb("קנס האחוזונים"), ylab = heb("מספר הדגימות"),
       main = heb("המודל הסופי: קובץ הבדיקה מול דגימות מהאימון באותו גודל"))
  axis(1, at = seq(0.03, 0.07, 0.01))
  abline(v = obs, col = COL_NEW, lwd = 3)
  text(obs, max(h$counts) * 0.9, heb("קובץ הבדיקה"), col = COL_NEW, pos = 2)
  text(mean(same_size$penalty), max(h$counts) * 0.35, heb("דגימות מהאימון"), col = COL_BULK)
}, width = 10, height = 5.5, pointsize = PLOT_PT_SLIDE)


## ======================== 5. אפיון לפי שבוע הריון ============================
# מטרה: באילו שבועות העקומות מתאימות פחות טוב, ולאיזה כיוון.
# לפי החלטה 8: הטיה = היעד מחוץ לרווח הבינומי, וגם שבוע סמוך מחוץ לרווח באותו
# כיוון. חריגה של שבוע בודד = חשד.
# כיוון: over = אומדן ביתר, הסף גבוה מדי ויותר מדי מדידות מתחתיו. under = בחסר.
# פלטים: 05_by_week.csv, 05_bias_runs.csv, 05_by_week.png

# בכמה מ"מ צריך להזיז את הסף בקבוצה כדי שבדיוק p מהמדידות יהיו מתחתיו, בקירוב.
# שלילי = צריך להוריד את הסף. גס, כי ה-BPD נרשם במ"מ שלמים.
shift_needed <- function(keep, p, d = test) {
  z <- d[keep, ]
  quantile(z$bpd - final_q(z, p / 100), p / 100, type = 1, names = FALSE)
}
direction_of <- function(difference) ifelse(difference > 0, "over", "under")

week_bias <- by_week[by_week$method == FINAL, c("week", "percentile", "n_scans", "n_below", "observed_pct",
                                                "difference_pp", "binom_low_pct", "binom_high_pct", "in_binom_ci")]
week_bias$week <- as.numeric(week_bias$week)
week_bias <- week_bias[order(week_bias$percentile, week_bias$week), ]
week_bias$direction <- direction_of(week_bias$difference_pp)
week_bias$status <- "ok"
for (p in PCT) {
  k <- which(week_bias$percentile == p)
  # +1 = חורג ביתר, -1 = חורג בחסר, 0 = תקין
  s <- ifelse(week_bias$in_binom_ci[k], 0, sign(week_bias$difference_pp[k]))
  neighbour <- c(FALSE, s[-1] == s[-length(s)]) | c(s[-1] == s[-length(s)], FALSE)
  week_bias$status[k] <- ifelse(s == 0, "ok", ifelse(neighbour, "bias", "suspicion"))
}
save_table(week_bias, "05_by_week")

# רצפים: שורה לכל רצף של שבועות מוטים, או לחשד בודד
bias_runs <- do.call(rbind, lapply(PCT, function(p) {
  z <- week_bias[week_bias$percentile == p, ]
  key <- ifelse(z$status == "ok", "ok", paste(z$status, z$direction))
  run <- cumsum(c(TRUE, key[-1] != key[-length(key)] | z$status[-1] == "suspicion"))
  do.call(rbind, lapply(split(z, run), function(r) {
    if (r$status[1] == "ok") return(NULL)
    data.frame(percentile = p, from_week = min(r$week), to_week = max(r$week), status = r$status[1],
               direction = r$direction[1], n_scans = sum(r$n_scans),
               observed_pct = 100 * sum(r$n_below) / sum(r$n_scans),
               shift_needed_mm = shift_needed(test$week %in% r$week, p))
  }))
}))
save_table(bias_runs, "05_bias_runs")
cat("\nBIAS BY WEEK (final model, test file):\n"); print(bias_runs, digits = 3, row.names = FALSE)

# הגרף: מפה של שבועות ואחוזונים. משולש למעלה = ביתר, למטה = בחסר. מלא = הטיה.
save_plot("05_by_week", function() {
  par(mar = c(7.5, 5, 3, 1))
  plot(NA, xlim = c(14, 39), ylim = c(0.6, length(PCT) + 0.4), xaxt = "n", yaxt = "n",
       xlab = heb("שבוע הריון"), ylab = "", main = heb("המודל הסופי: באילו שבועות האחוזון מוטה"))
  axis(1, at = WEEKS, labels = FALSE, tcl = -0.25); axis(1, at = seq(14, 38, 2))
  axis(2, at = seq_along(PCT), labels = rev(PCT_LABELS), las = 1, tick = FALSE)
  abline(h = seq_along(PCT), col = "grey92")
  y <- length(PCT) + 1 - match(week_bias$percentile, PCT)
  ok <- week_bias$status == "ok"
  points(week_bias$week[ok], y[ok], pch = 16, cex = 0.5, col = "grey60")
  z <- week_bias[!ok, ]
  points(z$week, y[!ok], pch = ifelse(z$direction == "over", 24, 25), cex = 1.9, lwd = 2, col = COL_NEW,
         bg = ifelse(z$status == "bias", COL_NEW, "white"))
  legend("bottom", inset = c(0, -0.62), xpd = NA, ncol = 5, bty = "n", cex = 0.85,
         pch = c(24, 25, 24, 25, 16), pt.cex = c(1.6, 1.6, 1.6, 1.6, 0.6), pt.lwd = 2,
         col = c(rep(COL_NEW, 4), "grey60"), pt.bg = c(COL_NEW, COL_NEW, "white", "white", NA),
         legend = heb(c("הטיה ביתר", "הטיה בחסר", "חשד ביתר", "חשד בחסר", "תקין")))
}, width = 13, height = 5.2, pointsize = PLOT_PT_SLIDE)

# ---- כלי משותף לשלבים 6-7 -----------------------------------------------------------------
# האחוז הצפוי בכל קבוצה של g, אילו רק המשתנה by היה משפיע: לכל מדידה לוקחים את
# האחוז הכולל בקבוצת ה-by שלה, וממצעים בתוך הקבוצה של g. אם הצפוי דומה לנצפה,
# ההבדל בין הקבוצות נובע מההרכב שלהן ולא מהמשתנה g עצמו.
expected_pct <- function(flags, g, by) {
  by <- factor(by)
  rate <- rowsum(flags, as.integer(by)) / as.vector(table(by))
  100 * rowsum(rate[as.integer(by), , drop = FALSE], as.integer(g)) / as.vector(table(g))
}
# לפי החלטה 8: הטיה = היעד מחוץ לרווח הסמך (bootstrap לפי הריון) בקובץ הבדיקה,
# וגם סטייה לאותו כיוון בקובץ האימון.
characterise <- function(variable, levels_used, other) {
  parts <- lapply(files, function(d) {
    k <- d[[variable]] %in% levels_used
    d <- d[k, ]; d[[variable]] <- factor(d[[variable]], levels = levels_used)
    flags <- below_matrix(final_q, d)
    out <- coverage_by_group(flags, d, d[[variable]])
    out$expected_from_weeks_pct <- as.vector(expected_pct(flags, d[[variable]], d$week))
    out$expected_from_other_pct <- as.vector(expected_pct(flags, d[[variable]], d[[other]]))
    out
  })
  te <- parts$test; tr <- parts$train
  stopifnot(identical(te$group, tr$group), identical(te$percentile, tr$percentile))
  out <- data.frame(te[c("group", "percentile", "n_scans", "observed_pct", "difference_pp",
                         "boot_low_pct", "boot_high_pct", "in_boot_ci")],
                    train_n_scans = tr$n_scans, train_observed_pct = tr$observed_pct,
                    train_low_pct = tr$boot_low_pct, train_high_pct = tr$boot_high_pct,
                    train_in_ci = tr$in_boot_ci,
                    expected_from_weeks_pct = te$expected_from_weeks_pct,
                    expected_from_other_pct = te$expected_from_other_pct)
  out$direction <- direction_of(out$difference_pp)
  same <- sign(out$difference_pp) == sign(tr$difference_pp)
  out$status <- ifelse(out$in_boot_ci, "ok", ifelse(same, "bias", "suspicion"))
  out$shift_needed_mm <- mapply(function(g, p) shift_needed(test[[variable]] == g, p),
                                out$group, out$percentile)
  out
}
# גרף: לוח לכל אחוזון, הקבוצות בציר x. מלא = בדיקה, חלול = אימון.
plot_groups <- function(tab, labels, xlab, main) {
  par(mfrow = c(2, 3), mar = c(4.5, 4.2, 2.5, 0.8), oma = c(0, 0, 2, 0))
  lv <- unique(tab$group); x <- seq_along(lv)
  for (p in PCT) {
    z <- tab[tab$percentile == p, ]
    plot(NA, xlim = c(0.6, length(lv) + 0.4), xaxt = "n", las = 1, xlab = heb(xlab), ylab = heb("אחוז מתחת לסף"),
         ylim = range(z$boot_low_pct, z$boot_high_pct, z$train_low_pct, z$train_high_pct), main = paste0("P", p))
    axis(1, at = x, labels = labels)
    abline(h = p, lty = 2, col = "grey50")
    segments(x + 0.12, z$train_low_pct, x + 0.12, z$train_high_pct, col = alpha_col(COL_NEW, 0.45), lwd = 2)
    points(x + 0.12, z$train_observed_pct, pch = 21, bg = "white", col = COL_NEW, cex = 1.2)
    segments(x - 0.12, z$boot_low_pct, x - 0.12, z$boot_high_pct, col = COL_NEW, lwd = 3)
    points(x - 0.12, z$observed_pct, pch = 16, col = COL_NEW, cex = 1.5)
  }
  plot.new()
  legend("center", bty = "n", cex = 1.1, pch = c(16, 21, NA), lty = c(1, 1, 2), lwd = c(3, 2, 1),
         col = c(COL_NEW, COL_NEW, "grey50"), pt.bg = "white",
         legend = heb(c("קובץ הבדיקה", "קובץ האימון", "היעד")))
  mtext(heb(main), outer = TRUE, font = 2, line = 0.3)
}
show_groups <- function(tab) print(tab[c("group", "percentile", "n_scans", "observed_pct", "boot_low_pct",
  "boot_high_pct", "train_observed_pct", "train_in_ci", "expected_from_weeks_pct",
  "expected_from_other_pct", "status", "direction", "shift_needed_mm")], digits = 3, row.names = FALSE)


## ======================== 6. אפיון לפי גיל האם ================================
# מטרה: האם ההתאמה שונה בין קבוצות גיל. לפי החלטות 3, 6, 8.
# expected_from_weeks_pct: מה היה צפוי רק בגלל שבועות הבדיקה של הקבוצה.
# expected_from_other_pct: מה היה צפוי רק בגלל מספר ההריון של הקבוצה.
# פלטים: 06_by_mom_age.csv, 06_by_mom_age.png
by_age <- characterise("age_group", AGE_LABELS, other = "preg_group")
save_table(by_age, "06_by_mom_age")
cat("\nBY MOTHER'S AGE:\n"); show_groups(by_age)
save_plot("06_by_mom_age", function()
  plot_groups(by_age, AGE_LABELS, "גיל האם", "המודל הסופי לפי גיל האם"),
  width = 14, height = 8, pointsize = PLOT_PT_SLIDE)


## ======================== 7. אפיון לפי מספר הריון =============================
# מטרה: האם ההתאמה שונה בין הריון ראשון, שני, שלישי ורביעי ומעלה.
# לפי החלטות 3, 7, 8. הקבוצה "unknown" גדולה, ולכן היא מופיעה כקבוצה נפרדת.
# expected_from_other_pct: מה היה צפוי רק בגלל גיל האם של הקבוצה.
# פלטים: 07_by_preg_num.csv, 07_by_preg_num.png, 07_bias_summary.csv
by_preg <- characterise("preg_group", c(PREG_LABELS, UNKNOWN), other = "age_group")
save_table(by_preg, "07_by_preg_num")
cat("\nBY PREGNANCY NUMBER:\n"); show_groups(by_preg)
save_plot("07_by_preg_num", function()
  plot_groups(by_preg, c(PREG_LABELS, heb("לא ידוע")), "מספר הריון", "המודל הסופי לפי מספר הריון"),
  width = 14, height = 8, pointsize = PLOT_PT_SLIDE)

# סיכום אחד לרופא: כל ההטיות והחשדות משלבים 5-7
group_rows <- function(tab, variable) {
  z <- tab[tab$status != "ok", ]
  if (!nrow(z)) return(NULL)
  data.frame(variable = variable, group = z$group, percentile = z$percentile, status = z$status,
             direction = z$direction, observed_pct = z$observed_pct, shift_needed_mm = z$shift_needed_mm)
}
bias_summary <- rbind(
  data.frame(variable = "week", group = ifelse(bias_runs$from_week == bias_runs$to_week, bias_runs$from_week,
                                               paste(bias_runs$from_week, bias_runs$to_week, sep = " to ")),
             bias_runs[c("percentile", "status", "direction", "observed_pct", "shift_needed_mm")]),
  group_rows(by_age, "mother_age"), group_rows(by_preg, "pregnancy_number"))
save_table(bias_summary, "07_bias_summary")


## ======================== 8. מול המודל של ה-AI משבוע 1 =========================
# מטרה: האם המודל של ה-AI היה סביר, ומה הוא פספס. לפי החלטה 9, על קובץ הבדיקה:
#   ai_published   = הטבלה כפי שפורסמה בשבוע 1. נבנתה מכל השנים, כולל שנות הבדיקה.
#   ai_train_years = אותו ניקוי ואותה שיטה, רק על שנות האימון. השוואה הוגנת.
# פלטים: 08_ai_table_train_years.csv, 08_ai_vs_final.csv, 08_ai_difference.csv,
#        08_day_in_week.csv, 08_ai_thresholds.csv, 08_ai_vs_final.png

# ---- 8א. שחזור השיטה של ה-AI (week1/02_clean.R, week1/03_percentiles.R) --------------------
# ניקוי: רק BPD בין 10 ל-120, ואחר כך הסרת ערכים שרחוקים מחציון השבוע ביותר מ-5
# סטיות תקן חסינות. אחר כך quantile רגיל של R בכל שבוע שלם.
ai_method <- function(d) {
  d$week <- floor(d$pregweek)
  d <- d[d$bpd >= 10 & d$bpd <= 120, ]
  med <- tapply(d$bpd, d$week, median)
  spread <- tapply(d$bpd, d$week, mad)
  key <- as.character(d$week)
  d <- d[!(abs((d$bpd - med[key]) / spread[key]) > 5) %in% TRUE, ]
  out <- data.frame(week = 14:42, n = sapply(14:42, function(w) sum(d$week == w)),
                    t(sapply(14:42, function(w) quantile(d$bpd[d$week == w], PERCENTILES, names = FALSE))))
  names(out)[-(1:2)] <- PCT_LABELS
  out
}
# השחזור על כל השנים חייב לתת בדיוק את הטבלה שפורסמה
ai_rebuilt <- ai_method(raw)
stopifnot(max_diff(as.matrix(ai_rebuilt), as.matrix(w1_table)) < 1e-9)
ai_train_table <- ai_method(raw[raw$year <= max(train$year), ])
save_table(ai_train_table, "08_ai_table_train_years")
ai_train_q <- function(d, p)
  ai_train_table[[paste0("P", 100 * p)]][match(floor(d$pregweek + 1e-9), ai_train_table$week)]

# ---- 8ב. ההשוואה על קובץ הבדיקה ----------------------------------------------------------------
COMPARE  <- setNames(list(final_q, ai_week1_q, ai_train_q, REFERENCES$hadlock),
                     c("final", "ai_published", "ai_train_years", "hadlock"))
flags_ai <- lapply(COMPARE, below_matrix, d = test)
stopifnot(!anyNA(unlist(flags_ai)))
ai_vs_final <- do.call(rbind, lapply(names(COMPARE), function(m) {
  f  <- flags_ai[[m]]
  wk <- 100 * rowsum(f, test$week) / as.vector(table(test$week)) - rep(PCT, each = length(WEEKS))
  data.frame(model = m, t(setNames(100 * colMeans(f), PCT_LABELS)),
             penalty = penalty_total(f, test), outside_ci_of_130 = count_outside(f, test),
             mean_abs_error_pp = mean(abs(wk)), max_abs_error_pp = max(abs(wk)),
             t(setNames(100 * colMeans(equal_matrix(COMPARE[[m]], test)), paste0("equal_", PCT_LABELS))))
}))
save_table(ai_vs_final, "08_ai_vs_final")
cat("\nAI (week 1) vs FINAL, test file:\n"); print(ai_vs_final, digits = 3, row.names = FALSE)

# ההפרש בקנס מהמודל הסופי, עם הטווח של 95% מההגרלות (אותו כלי כמו בשלב 3)
ai_boot <- boot_penalties(flags_ai, test)
ai_difference <- do.call(rbind, lapply(names(COMPARE)[-1], function(m) {
  d <- ai_boot[, m] - ai_boot[, "final"]
  data.frame(model = m, diff_from_final = ai_vs_final$penalty[ai_vs_final$model == m] - ai_vs_final$penalty[1],
             diff_low = quantile(d, 0.025, names = FALSE), diff_high = quantile(d, 0.975, names = FALSE),
             final_better_pct = 100 * mean(d > 0))
}))
save_table(ai_difference, "08_ai_difference")
cat("\nPenalty difference from the final model:\n"); print(ai_difference, digits = 3, row.names = FALSE)

# ---- 8ג. מה ה-AI פספס: הטיה בתוך השבוע -----------------------------------------------------------
# סף אחד לכל השבוע, אבל העובר גדל. יום 0 = היום הראשון בשבוע. יום 280 לא נכנס, כי הוא
# היחיד בשבוע 40.
day <- floor(test$pregage_days %% 7)      # floor: במדידה אחת מספר הימים לא שלם
in_days <- test$pregage_days < 280
day_in_week <- do.call(rbind, lapply(names(COMPARE), function(m)
  data.frame(model = m, coverage_by_group(flags_ai[[m]][in_days, ], test[in_days, ], day[in_days]))))
names(day_in_week)[names(day_in_week) == "group"] <- "day_in_week"
save_table(day_in_week, "08_day_in_week")
cat("\n% below P10 by day in the week:\n")
print(xtabs(observed_pct ~ model + day_in_week, day_in_week[day_in_week$percentile == 10, ]), digits = 3)

# ---- 8ד. הספים עצמם, במ"מ: ה-AI מול המודל הסופי באמצע כל שבוע -------------------------------------
ai_thresholds <- do.call(rbind, lapply(PERCENTILES, function(p) {
  mid <- data.frame(pregweek = WEEKS + 0.5, week = WEEKS)
  data.frame(week = WEEKS, percentile = 100 * p, ai_mm = ai_week1_q(mid, p), final_mid_week_mm = final_q(mid, p),
             final_first_day_mm = final_q(data.frame(pregweek = WEEKS), p),
             final_last_day_mm = final_q(data.frame(pregweek = WEEKS + 6 / 7), p))
}))
ai_thresholds$ai_minus_final_mm <- ai_thresholds$ai_mm - ai_thresholds$final_mid_week_mm
save_table(ai_thresholds, "08_ai_thresholds")
cat("\nAI minus final (mid-week), mm:\n")
print(tapply(ai_thresholds$ai_minus_final_mm, ai_thresholds$percentile, summary))

# ---- 8ה. הגרף: סף אחד לשבוע מול עקומה, ומה זה עושה בתוך השבוע ---------------------------------------
save_plot("08_ai_vs_final", function() {
  par(mfrow = c(1, 2), mar = c(5, 4.5, 3, 1))
  w <- seq(20, 24.999, 1 / 7)
  z <- data.frame(pregweek = w, week = floor(w))
  a <- ai_week1_q(z, 0.10); f <- final_q(z, 0.10)
  plot(NA, xlim = c(20, 25), ylim = range(a, f), las = 1, xlab = heb("שבוע הריון"), ylab = heb("הסף במ\"מ"),
       main = heb("הסף של P10"))
  for (k in 20:24) segments(k, ai_week1_q(data.frame(pregweek = k), 0.10), k + 1, col = COL_ALT, lwd = 3)
  lines(w, f, col = COL_NEW, lwd = 3)
  legend("topleft", bty = "n", lwd = 3, col = c(COL_ALT, COL_NEW), legend = heb(c("AI שבוע 1", "המודל הסופי")))
  d <- day_in_week[day_in_week$percentile == 10, ]
  plot(NA, xlim = c(1, 7), ylim = c(0, max(d$observed_pct[d$model != "hadlock"]) * 1.15), las = 1,
       xlab = heb("היום בתוך השבוע"), ylab = heb("אחוז מתחת לסף"), main = heb("אחוז המדידות מתחת ל P10"))
  abline(h = 10, lty = 2, col = "grey50")
  for (m in c("ai_published", "final")) {
    k <- d$model == m
    lines(as.numeric(d$day_in_week[k]) + 1, d$observed_pct[k], type = "o", pch = 16, lwd = 3,
          col = if (m == "final") COL_NEW else COL_ALT)
  }
}, width = 13, height = 5.8, pointsize = PLOT_PT_SLIDE)
