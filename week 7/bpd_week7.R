###############################################################################
#  מעבדה בסטטיסטיקה - קבוצת BPD5 - שבוע 7
#  רגרסיית קוונטילים: התאמה ישירה של כל אחוזון (3, 5, 10, 95, 97.5) כפונקציה
#  של גיל ההריון, בלי הנחת נורמליות. מודל פולינומיאלי או ספליין לכל אחוזון.
#
#  שלבי העבודה (סעיף בקוד לכל שלב, לפי הסדר. פירוט והחלטות: README.md):
#    0. הכנה: הגדרות, כלי עזר, נתונים, חלוקה להריונות, מודלים להשוואה,
#       בסיסים (פולינום וספליין), כלי הערכה, ובדיקות שהכלים נכונים   <- בוצע
#    1. מנוע רגרסיית הקוונטילים, ובדיקות שהוא נכון
#    2. המועמדים לכל אחוזון (פולינומים וספליינים), וציון על הריונות מוסתרים
#    3. בחירת המודל לכל אחוזון, ויציבות הבחירה
#    4. המודלים הסופיים: נוסחה לכל אחוזון, וטבלת אחוזונים לכל שבוע
#    5. בדיקות תקינות של העקומות: חציות, עלייה לאורך ההריון, קצוות
#    6. הגרף המרכזי: הנתונים ועל גבם עקומות האחוזונים
#    7. טיב ההתאמה, בלי קובץ הבדיקה
#    8. סיכום: רגרסיית קוונטילים מול השיטה הנורמלית של שבוע 5
#
#  להריץ מתיקיית השורש: Rscript "week 7/bpd_week7.R". זמן ריצה: כ-8 דקות.
#
#  *** לפני ההרצה הראשונה: להתקין את החבילה quantreg (פעם אחת בכל מחשב) ***
#      Rscript -e "install.packages('quantreg', repos = 'https://cloud.r-project.org')"
#  זו החריגה היחידה מכלל "R בסיסי בלבד" (README, החלטה 1). בלעדיה הקוד נעצר
#  מיד עם הודעה.
###############################################################################

# בדיקה ראשונה, לפני כל דבר אחר: האם quantreg מותקנת
HAS_QUANTREG <- requireNamespace("quantreg", quietly = TRUE)
if (!HAS_QUANTREG) stop(
  "\n\nThe package 'quantreg' is not installed. Install it once, then run again:\n",
  "  Rscript -e \"install.packages('quantreg', repos = 'https://cloud.r-project.org')\"\n",
  "(README of week 7, decision 1)\n", call. = FALSE)

## ======================== 0. הכנה ==========================================

# ---- 0א. הגדרות --------------------------------------------------------------
TRAIN_PATH  <- file.path("week 3", "train.csv")
OUT_DIR     <- file.path("week 7", "output")
WEEK5_DIR   <- file.path("week 5", "output")
WEEK6_DIR   <- file.path("week 6", "output")

PERCENTILES <- c(0.03, 0.05, 0.10, 0.95, 0.975)   # אותם אחוזונים כמו בשבועות 4–6
PCT         <- 100 * PERCENTILES
PCT_LABELS  <- paste0("P", PCT)
K_FOLDS     <- 5
BOOT_REPS   <- 1000                                # כמו בשבוע 5
CURVE_WEEKS <- c(14, 40)                           # טווח העקומות, כמו בשבוע 5

set.seed(2026)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

save_table <- function(df, name) {
  write.csv(df, file.path(OUT_DIR, paste0(name, ".csv")), row.names = FALSE)
}

# ---- 0ב. צבעים ועזרים לגרפים (כמו בשבועות 4–6) -------------------------------
# משמעות קבועה: כתום = המודל החדש (רגרסיית הקוונטילים), כחול = Hadlock,
# ירוק = Kurmanavicius, אפור-כחלחל = חלופה שנשקלה (למשל הספליין הנורמלי של
# שבוע 5), אפור = הנתונים או ערך רצוי.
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

# גרפים שנכנסים למצגת מקבלים pointsize = PLOT_PT_SLIDE, כמו בשבועות 5–6
PLOT_PT_SLIDE <- 16
# ב-Windows מכשיר ה-png הרגיל כן מסדר עברית מימין לשמאל, ואז heb() הופכת אותה
# בחזרה. מכשיר cairo מתנהג כמו ב-Mac (לא מסדר), ולכן ב-Windows משתמשים בו, כדי
# ש-heb() תעבוד אותו דבר אצל כולן. ב-Mac לא משתנה כלום.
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
# קובץ האימון משבוע 3. קובץ הבדיקה לא נטען: הוא שמור לשלב מאוחר יותר.
# bpd במ"מ, pregweek = גיל מדויק בשבועות (ימים חלקי 7), week = שבוע שלם.
train <- read.csv(TRAIN_PATH, stringsAsFactors = FALSE)
required <- c("bpd", "pregweek", "week", "pregage_days", "preg_id")
missing_cols <- setdiff(required, names(train))
if (length(missing_cols)) stop("חסרות עמודות: ", paste(missing_cols, collapse = ", "))
if (anyNA(train[required])) stop("יש ערכים חסרים בעמודות הנדרשות")

WEEKS <- sort(unique(train$week))                       # 14–39
n_preg <- length(unique(train$preg_id))
# כמה מדידות "בזנב" של כל אחוזון: זה כמות המידע שיש לרגרסיה על כל עקומה
tail_n <- round(nrow(train) * pmin(PERCENTILES, 1 - PERCENTILES))
data_check <- data.frame(
  check = c("measurements", "pregnancies", "measurements_per_pregnancy", "missing_values",
            "weeks", "pregweek_range", "bpd_whole_mm_pct",
            "min_measurements_per_week", "max_measurements_per_week",
            paste0("tail_measurements_", PCT_LABELS),
            paste0("tail_measurements_week14_", PCT_LABELS)),
  value = c(nrow(train), n_preg, round(nrow(train) / n_preg, 2), 0,
            paste(range(WEEKS), collapse = "-"),
            paste(round(range(train$pregweek), 3), collapse = "-"),
            round(100 * mean(train$bpd == round(train$bpd)), 1),
            min(table(train$week)), max(table(train$week)),
            tail_n,
            round(sum(train$week == 14) * pmin(PERCENTILES, 1 - PERCENTILES))))
save_table(data_check, "00_data_check")
cat("Train:", nrow(train), "scans |", n_preg, "pregnancies\n")
cat("Scans in each tail (all weeks):", paste(PCT_LABELS, tail_n, collapse = " | "), "\n")

# חלוקה קבועה של ההריונות ל-5 קבוצות, זהה לשבועות 4–6 (אותו seed ואותה שיטה).
# כל המדידות של הריון נמצאות באותה קבוצה. כל cross-validation בשבוע הזה משתמש בה.
set.seed(2026)
ug <- unique(train$preg_id)
fold <- sample(rep(seq_len(K_FOLDS), length.out = length(ug)))[match(train$preg_id, ug)]
preg_idx <- match(train$preg_id, ug)
week_idx <- match(train$week, WEEKS)
# היום בתוך השבוע (0 = היום הראשון), לבדיקה של שבוע 6. יום 280 = 7.
train$day_in_week <- train$pregage_days - 7 * train$week

# ---- 0ד. מודלים להשוואה ---------------------------------------------------------
# ממשק אחיד: לכל מודל פונקציה q(w, p) שמחזירה את האחוזון p בגיל w (במ"מ).
# כך גם המודלים הנורמליים וגם רגרסיית הקוונטילים נבדקים באותו קוד בדיוק.
normal_q <- function(mean_fun, sd_fun) function(w, p) mean_fun(w) + qnorm(p) * sd_fun(w)

# Hadlock (1984), בס"מ -> מ"מ. סטיית תקן קבועה 3 מ"מ. השיטה שבשימוש בישראל.
had_q <- normal_q(function(w) 10 * (-3.08 + 0.41 * w - 0.000061 * w^3),
                  function(w) rep(3, length(w)))
# Kurmanavicius (1999), מ"מ (Intro1.pdf)
kur_q <- normal_q(function(w) -28.04 + 4.179 * w - 0.0006414 * w^3,
                  function(w) 1.648 + 0.06531 * w)

# המודל הסופי של שבוע 5 (ספליין קובי, קשרים 21, 23, 26, בהנחת נורמליות),
# נקרא מהנוסחאות שבפלטים של שבוע 5. קובץ סטיית התקן כבר כולל את sqrt(pi/2).
# תרגום שם האיבר ("1", "w", "w^2", "(w-21)^3+") לחזקה ולקשר
parse_terms <- function(tab) {
  kn <- suppressWarnings(as.numeric(sub("^\\(w-([0-9.]+)\\).*$", "\\1", tab$term)))
  pw <- rep(3, nrow(tab))                                  # w^3 וכל (w-t)^3+
  pw[tab$term == "1"] <- 0
  pw[tab$term == "w"] <- 1
  pw[tab$term == "w^2"] <- 2
  data.frame(term = tab$term, power = pw, knot = kn, coef = tab$coef)
}
eval_terms <- function(terms, w) {
  as.vector(sapply(seq_len(nrow(terms)), function(i) {
    base <- if (is.na(terms$knot[i])) w else pmax(w - terms$knot[i], 0)
    base^terms$power[i]
  }, simplify = "matrix") %*% terms$coef)
}
w5_mean_terms <- parse_terms(read.csv(file.path(WEEK5_DIR, "04_mean_final_model.csv")))
w5_sd_terms   <- parse_terms(read.csv(file.path(WEEK5_DIR, "05_sd_final_model.csv")))
w5_q <- normal_q(function(w) eval_terms(w5_mean_terms, w),
                 function(w) eval_terms(w5_sd_terms, w))

ref_models <- list(week5_spline = w5_q, hadlock = had_q, kurmanavicius = kur_q)

# ---- 0ה. בסיסים: פולינום וספליין --------------------------------------------
# רגרסיית קוונטילים היא רגרסיה ליניארית במקדמים, כמו lm: מכניסים לה מטריצת
# משתנים. כאן נבנות המטריצות לשתי המשפחות שהמטלה מתירה. בזמן ההתאמה השבוע
# מחולק ב-10, כמו בשבועות 4–5, כדי שהעמודות לא יהיו בסדרי גודל שונים מאוד.
# העקומה לא משתנה, והמקדמים מומרים חזרה לשבועות בנוסחה.

# פולינום מדרגה d: w, w^2, ..., w^d (בלי חותך)
poly_basis <- function(x, degree) {
  z <- x / 10
  matrix(sapply(seq_len(degree), function(j) z^j), nrow = length(z))
}
# ספליין קובי רגיל, בבסיס של חזקות קטומות כמו בשבוע 5:
# w, w^2, w^3, ועמודה (w - t)^3+ לכל קשר t. בלי קשרים = פולינום מדרגה 3.
tpow3 <- function(z, t) pmax(z - t, 0)^3
spline_basis <- function(x, knots) {
  z <- x / 10
  cbind(z, z^2, z^3, matrix(vapply(knots / 10, function(t) tpow3(z, t), numeric(length(z))),
                            nrow = length(z)))
}
# מפרט מודל = משפחה + פרמטר. מטריצה מלאה כולל חותך:
#   list(family = "poly", degree = 3)   או   list(family = "spline", knots = c(21, 26))
design <- function(spec, x) {
  B <- if (spec$family == "poly") poly_basis(x, spec$degree) else spline_basis(x, sort(spec$knots))
  cbind(1, B)
}
spec_label <- function(spec) {
  if (spec$family == "poly") return(paste0("poly deg ", spec$degree))
  paste0("spline | knots: ", if (length(spec$knots)) paste(sort(spec$knots), collapse = ", ") else "none")
}
# המקדמים (על z = w/10) כנוסחה בשבועות: טבלת איברים כמו בשבוע 5
spec_terms <- function(spec, coef_z) {
  if (spec$family == "poly") {
    pw <- 0:spec$degree
    return(data.frame(term = c("1", "w", if (spec$degree > 1) paste0("w^", 2:spec$degree)),
                      power = pw, knot = NA_real_, coef = coef_z / 10^pw))
  }
  kn <- sort(spec$knots)
  data.frame(term = c("1", "w", "w^2", "w^3", sprintf("(w-%g)^3+", kn)),
             power = c(0:3, rep(3, length(kn))), knot = c(rep(NA, 4), kn),
             coef = coef_z / 10^c(0:3, rep(3, length(kn))))
}
# הנוסחה כטקסט, ל-README ולמצגת (5 ספרות משמעותיות, כמו בשבוע 5)
terms_formula <- function(terms, digits = 5) {
  s <- terms$coef
  mag <- formatC(abs(s), digits = digits, format = "fg")
  parts <- ifelse(terms$term == "1", mag, paste0(mag, "*", terms$term))
  out <- paste0(ifelse(s < 0, "- ", "+ "), parts, collapse = " ")
  sub("^- ", "-", sub("^\\+ ", "", out))
}

# ---- 0ו. כלי הערכה (משותפים לשלבים 2, 3 ו-7) ----------------------------------
# "מתחת לעקומה" = bpd < העקומה, כמו בשבוע 6 (החלטה 3 שם). לצידו מדווחים גם <=.

# הקנס של רגרסיית קוונטילים (check / pinball loss): שארית חיובית מקבלת משקל p,
# שארית שלילית משקל 1-p. האחוזון p הוא בדיוק הערך שממזער אותו. נמוך = טוב.
pinball <- function(y, q, p) { u <- y - q; mean(u * (p - (u < 0))) }

# מטריצת "מתחת לעקומה": שורה לכל מדידה, עמודה לכל אחוזון.
# Q = מטריצת ערכי העקומות (אותו מבנה).
below_matrix <- function(Q) sweep(Q, 1, train$bpd, function(q, y) y < q) * 1

# קנס האחוזונים מההרצאה, כמו בשבועות 4–6: לכל אחוזון, ממוצע על השבועות של
# |אחוז מתחת - p| חלקי sqrt(p(1-p)), ואחר כך ממוצע על האחוזונים.
penalty_by_pct <- function(Q, idx = rep(TRUE, nrow(train))) {
  sapply(seq_along(PERCENTILES), function(j) {
    p <- PERCENTILES[j]
    wk <- tapply((train$bpd < Q[, j])[idx], train$week[idx], mean)
    mean(abs(wk - p)) / sqrt(p * (1 - p))
  })
}
penalty_total <- function(Q, idx = rep(TRUE, nrow(train))) mean(penalty_by_pct(Q, idx))
# טעות התקן של הקנס: סטיית התקן של הקנס בין 5 הקבוצות, חלקי שורש 5 (כמו בשבוע 5)
penalty_se <- function(Q, folds = fold)
  sd(sapply(seq_len(K_FOLDS), function(k) penalty_total(Q, folds == k))) / sqrt(K_FOLDS)

# ערכי העקומות של מודל להשוואה, לכל מדידה ולכל אחוזון
q_matrix <- function(qfun, w = train$pregweek)
  sapply(PERCENTILES, function(p) qfun(w, p))

# תחזיות מחוץ למדגם, לפי הריונות: fitter(rows, p) מתאים על השורות rows ומחזיר
# פונקציה של data.frame חדש. מחזיר את ערך העקומה לכל מדידה, ממודל שלא ראה את
# ההריון שלה. עובד לכל שיטה: רגרסיית קוונטילים, ספליין נורמלי או טבלה שבועית.
cv_predict <- function(fitter, p, folds = fold) {
  pred <- numeric(nrow(train))
  for (k in seq_len(K_FOLDS)) {
    f <- fitter(folds != k, p)
    pred[folds == k] <- f(train[folds == k, , drop = FALSE])
  }
  pred
}

# אחוז המדידות מתחת לעקומה, בכלל הנתונים (שורה ראשונה) ובכל שבוע, במשקלים
# נתונים. משמש גם את ה-bootstrap. מטריצה: (1 + שבועות) x אחוזונים.
cov_rates <- function(flags, wt = rep(1, nrow(train))) {
  num <- rbind(colSums(flags * wt), rowsum(flags * wt, week_idx))
  num / c(sum(wt), as.vector(rowsum(wt, week_idx)))
}
# רווחי סמך ב-bootstrap לפי הריון, כמו בשבוע 5: בכל חזרה מגרילים הריונות עם
# החזרה, וכל המדידות של הריון שהוגרל נכנסות יחד. מחזיר מערך חזרות x שורות x אחוזונים.
boot_cov <- function(flags, reps = BOOT_REPS, seed = 2026) {
  set.seed(seed)
  out <- array(NA_real_, c(reps, length(WEEKS) + 1, ncol(flags)))
  for (b in seq_len(reps)) {
    wt <- tabulate(sample.int(n_preg, n_preg, replace = TRUE), nbins = n_preg)[preg_idx]
    out[b, , ] <- cov_rates(flags, wt)
  }
  out
}

# ---- 0ז. החבילה quantreg (README, החלטה 1) ------------------------------------
# נבדק כבר בראש הקובץ (HAS_QUANTREG). כאן רק נרשם בטבלת הבדיקות שלמטה.

# ---- 0ח. בדיקות שהכלים נכונים ------------------------------------------------
w_grid <- seq(14, 40, 0.25)

# (1) הנוסחה של שבוע 5 משוחזרת: קנס האחוזונים שלה על כל קובץ האימון זהה למה
#     ששבוע 5 שמר (07_penalty_all.csv). בודק את parse_terms, את eval_terms ואת
#     penalty_total בבת אחת.
w5_saved <- read.csv(file.path(WEEK5_DIR, "07_penalty_all.csv"))
w5_saved_pen <- w5_saved$penalty_all_data[w5_saved$model == "spline"]
w5_pen <- penalty_total(q_matrix(w5_q))

# (2) cv_predict והחלוקה להריונות זהים לשבוע 6: האחוזון האמפירי השבועי
#     (quantile type 1, שבוע 6 החלטה 2), על הריונות מוסתרים, נותן בדיוק את
#     הקנס ששבוע 6 שמר (08_penalty.csv, week_empirical, cv).
weekly_empirical_fitter <- function(rows, p) {
  thr <- tapply(train$bpd[rows], train$week[rows], quantile, probs = p, type = 1, names = FALSE)
  function(d) as.vector(thr[as.character(d$week)])
}
Q_emp_cv <- sapply(PERCENTILES, function(p) cv_predict(weekly_empirical_fitter, p))
w6_pen <- read.csv(file.path(WEEK6_DIR, "08_penalty.csv"))
w6_emp_saved <- w6_pen$penalty[w6_pen$method == "week_empirical" & w6_pen$evaluation == "cv"]

# (3) בסיס הספליין: בלי קשרים הוא פולינום מדרגה 3, ונוסחת השבועות = העקומה
X_s0 <- design(list(family = "spline", knots = numeric(0)), train$pregweek)
X_p3 <- design(list(family = "poly", degree = 3), train$pregweek)
spec_chk <- list(family = "spline", knots = c(21, 26))
b_chk <- .lm.fit(design(spec_chk, train$pregweek), train$bpd)$coefficients
b_chk_p <- .lm.fit(design(list(family = "poly", degree = 4), train$pregweek), train$bpd)$coefficients

# (4) כיוון הקנס של רגרסיית הקוונטילים: בכל אחוזון, האחוזון האמפירי של כל
#     הנתונים נותן קנס נמוך יותר מאשר ערך גבוה או נמוך ממנו ב-1 מ"מ
pin_ok <- all(sapply(PERCENTILES, function(p) {
  q <- quantile(train$bpd, p, type = 1, names = FALSE)
  pinball(train$bpd, q, p) <= min(pinball(train$bpd, q - 1, p), pinball(train$bpd, q + 1, p))
}))

# (5) ה-bootstrap רץ ונותן רווח סמך שמכיל את הערך הנצפה (50 חזרות, בדיקה בלבד)
B_w5 <- below_matrix(q_matrix(w5_q))
bt <- boot_cov(B_w5, reps = 50)
obs_all <- cov_rates(B_w5)[1, ]
ci <- apply(bt[, 1, ], 2, quantile, c(0.025, 0.975))
boot_ok <- all(ci[1, ] <= obs_all & obs_all <= ci[2, ])

prep_checks <- data.frame(check = c(
    "week 5 model reloaded: in-sample penalty = week 5 output",
    "CV helper + folds: weekly empirical CV penalty = week 6 output",
    "spline basis with no knots = cubic polynomial (same column space)",
    "spline: formula in weeks = fitted curve",
    "polynomial: formula in weeks = fitted curve",
    "pinball loss is minimized at the empirical quantile",
    "bootstrap helper: 95% CI contains the observed rate",
    "quantreg installed"),
  value = c(abs(w5_pen - w5_saved_pen),
            abs(penalty_total(Q_emp_cv) - w6_emp_saved),
            max(abs(X_s0 - X_p3)),
            max(abs(eval_terms(spec_terms(spec_chk, b_chk), w_grid) -
                    design(spec_chk, w_grid) %*% b_chk)),
            max(abs(eval_terms(spec_terms(list(family = "poly", degree = 4), b_chk_p), w_grid) -
                    design(list(family = "poly", degree = 4), w_grid) %*% b_chk_p)),
            as.numeric(!pin_ok), as.numeric(!boot_ok), as.numeric(!HAS_QUANTREG)))
prep_checks$passed <- abs(prep_checks$value) < 1e-6
save_table(prep_checks, "00_prep_checks")
cat("\nPreparation checks:\n")
print(prep_checks, digits = 3, row.names = FALSE)
# כל הבדיקות חייבות לעבור, כולל quantreg (README, החלטה 1: הוחלט להתקין)
stopifnot(all(prep_checks$passed))

# ---- 0ט. נקודות ייחוס משבועות 5–6 -------------------------------------------
# קנס האחוזונים של השיטות הקודמות, על כל הנתונים ועל הריונות מוסתרים, באותה
# חלוקה. נקרא מהפלטים של שבוע 6 (שם כבר נאסף גם הספליין של שבוע 5).
# זה הרף שרגרסיית הקוונטילים צריכה לעבור (README, החלטה 6).
reference_penalties <- w6_pen[order(w6_pen$evaluation, w6_pen$penalty), ]
save_table(reference_penalties, "00_reference_penalties")
cat("\nReference penalties from weeks 5-6 (lower = better):\n")
print(reference_penalties, digits = 3, row.names = FALSE)

# האחוזון האמפירי של כל שבוע (type 1, כמו בשבוע 6), על כל קובץ האימון.
# נקודות ייחוס לגרפים: עקומה טובה עוברת קרוב אליהן, בלי לעקוב אחרי הרעש שלהן.
weekly_empirical <- data.frame(week = WEEKS, n = as.vector(table(train$week)),
                               mean_age = as.vector(tapply(train$pregweek, train$week, mean)),
                               t(sapply(WEEKS, function(w)
                                 quantile(train$bpd[train$week == w], PERCENTILES, type = 1, names = FALSE))))
names(weekly_empirical)[-(1:3)] <- PCT_LABELS
save_table(weekly_empirical, "00_weekly_empirical_reference")

cat("\nStage 0 done.\n")

## ======================== 1. מנוע רגרסיית הקוונטילים ========================
# מטרה: פונקציה אחת שמתאימה רגרסיית קוונטילים לאחוזון p, לכל מפרט מודל
# (פולינום או ספליין), ומחזירה מקדמים, נוסחה בשבועות ופונקציית תחזית.
# ההחלטה: README, החלטה 1 (quantreg). פלטים: 01_engine_checks.csv,
# 01_timing.csv, 01_first_look_coverage.csv, 01_first_look.png

# ---- 1א. המנוע -----------------------------------------------------------------
# rq.fit מקבלת מטריצה ו-y, כמו lm.fit. method = "br" (simplex) מחזירה את הפתרון
# המדויק. "fn" (interior point) מהירה יותר בנתונים גדולים. הבחירה: סעיף 1ג.
QR_METHOD <- "br"

# התאמה של מפרט אחד לאחוזון p, על השורות rows של קובץ האימון
fit_qr <- function(spec, p, rows = rep(TRUE, nrow(train)), method = QR_METHOD) {
  X <- design(spec, train$pregweek[rows])
  coef_z <- quantreg::rq.fit(X, train$bpd[rows], tau = p, method = method)$coefficients
  list(spec = spec, p = p, coef_z = coef_z, terms = spec_terms(spec, coef_z),
       predict = function(w) as.vector(design(spec, w) %*% coef_z))
}
# אותו מפרט בצורה ש-cv_predict (סעיף 0ו) מקבלת: מתאים על rows, וחוזה לפי pregweek
qr_fitter <- function(spec, method = QR_METHOD) function(rows, p) {
  f <- fit_qr(spec, p, rows, method)
  function(d) f$predict(d$pregweek)
}

# ---- 1ב. בדיקות שהמנוע נכון -----------------------------------------------------
# שני מפרטים לבדיקה בלבד, לא הבחירה: פולינום מדרגה 3, והספליין עם הקשרים של שבוע 5
chk_specs <- list(poly3 = list(family = "poly", degree = 3),
                  spline_w5 = list(family = "spline", knots = c(21, 23, 26)))
chk_fits <- lapply(chk_specs, function(s) lapply(PERCENTILES, function(p) fit_qr(s, p)))

# (1) מודל עם חותך בלבד = האחוזון האמפירי של כל הנתונים. בכל חמשת האחוזונים
#     n·p אינו מספר שלם, ולכן הפתרון יחיד ושווה ל-quantile type 1.
intercept_gap <- max(sapply(PERCENTILES, function(p)
  abs(quantreg::rq.fit(matrix(1, nrow(train), 1), train$bpd, tau = p)$coefficients -
      quantile(train$bpd, p, type = 1, names = FALSE))))

# (2) התכונה של השיטה: על הנתונים שעליהם הותאם, אחוז המדידות שמתחת לעקומה
#     (<) לכל היותר p, ואחוז המדידות עד העקומה כולל (<=) לפחות p. הערך =
#     החריגה הגדולה ביותר מהתכונה (צריך להיות 0).
#     העקומה עוברת בדיוק דרך כמה מדידות, ובגלל ערכים חוזרים (אותו גיל ואותו
#     BPD) אלה יכולות להיות עשרות מדידות. שגיאת עיגול של המחשב מזיזה אותן
#     בכ-10^-14 מ"מ, ולכן כאן "על העקומה" = במרחק של פחות מ-10^-8 מ"מ.
#     מספר המדידות שעל העקומה נשמר לטבלה (README, החלטה 9).
ON_CURVE_TOL <- 1e-8
on_curve <- do.call(rbind, lapply(names(chk_fits), function(nm) do.call(rbind, lapply(chk_fits[[nm]], function(f) {
  r <- train$bpd - f$predict(train$pregweek)
  data.frame(spec = spec_label(f$spec), percentile = 100 * f$p,
             below_pct = 100 * mean(r < -ON_CURVE_TOL), on_curve_n = sum(abs(r) <= ON_CURVE_TOL),
             at_or_below_pct = 100 * mean(r <= ON_CURVE_TOL))
}))))
save_table(on_curve, "01_in_sample_property")
property_gap <- max(0, on_curve$below_pct - on_curve$percentile,
                    on_curve$percentile - on_curve$at_or_below_pct) / 100

# (3) הנוסחה בשבועות (שתיכנס למצגת) = העקומה
formula_gap <- sapply(chk_fits, function(fl)
  max(sapply(fl, function(f) max(abs(eval_terms(f$terms, w_grid) - f$predict(w_grid))))))

# (4) העקומה ממזערת את הקנס של רגרסיית הקוונטילים: הזזה של העקומה ב-0.5 מ"מ
#     למעלה או למטה רק מעלה את הקנס. הערך = כמה פעמים זה לא קרה.
shift_fail <- sum(unlist(lapply(chk_fits, function(fl) sapply(fl, function(f) {
  q <- f$predict(train$pregweek)
  pinball(train$bpd, q, f$p) > min(pinball(train$bpd, q + 0.5, f$p), pinball(train$bpd, q - 0.5, f$p))
}))))

# (5) qr_fitter עובד עם cv_predict: תחזית לכל מדידה, בלי ערכים חסרים
cv_chk <- cv_predict(qr_fitter(chk_specs$poly3), 0.10)

# ---- 1ג. זמן ריצה, ו-br מול fn ----------------------------------------------------
# זמן התאמה אחת על כל קובץ האימון, ב-P3, לשני המפרטים ולשתי השיטות. ההבדל בין
# העקומות של שתי השיטות במ"מ, על רשת 14-40.
timing <- do.call(rbind, lapply(names(chk_specs), function(nm) {
  s <- chk_specs[[nm]]
  t_br <- system.time(f_br <- fit_qr(s, 0.03, method = "br"))[["elapsed"]]
  t_fn <- system.time(f_fn <- fit_qr(s, 0.03, method = "fn"))[["elapsed"]]
  data.frame(spec = spec_label(s), coefs = ncol(design(s, 20)), seconds_br = t_br, seconds_fn = t_fn,
             max_curve_diff_mm = max(abs(f_br$predict(w_grid) - f_fn$predict(w_grid))))
}))
save_table(timing, "01_timing")
cat("\nTiming of one fit on all training data (P3):\n")
print(timing, digits = 3, row.names = FALSE)

engine_checks <- data.frame(check = c(
    "intercept only = empirical quantile (type 1), all 5 percentiles",
    "in-sample: % below <= p <= % at or below (max violation)",
    "poly 3: formula in weeks = fitted curve",
    "spline 21, 23, 26: formula in weeks = fitted curve",
    "shifting the curve by 0.5 mm does not lower the pinball loss (failures)",
    "qr_fitter + cv_predict: no missing predictions",
    "br vs fn: same curves (max difference, mm)"),
  value = c(intercept_gap, property_gap, formula_gap[["poly3"]], formula_gap[["spline_w5"]],
            shift_fail, sum(is.na(cv_chk)), max(timing$max_curve_diff_mm)),
  tolerance = c(1e-6, 1e-9, 1e-6, 1e-6, 0, 0, 0.01))
engine_checks$passed <- abs(engine_checks$value) <= engine_checks$tolerance
save_table(engine_checks, "01_engine_checks")
cat("\nQuantile regression engine checks:\n")
print(engine_checks, digits = 3, row.names = FALSE)
stopifnot(all(engine_checks$passed))

# ---- 1ד. מבט ראשון: פולינום מדרגה 3 לכל חמשת האחוזונים ---------------------------
# דוגמה בלבד, כדי לראות את השיטה עובדת. הבחירה האמיתית בסעיפים 2-3.
# לצד הגרף, אחוז המדידות מתחת לכל עקומה בשלוש בדיקות:
#   in_sample_all   על כל הנתונים שעליהם הותאם: יוצא p כמעט בדיוק, בכל מודל
#   in_sample_week  אותו דבר, אבל לפי שבוע: קנס האחוזונים
#   cv_week         לפי שבוע, על הריונות מוסתרים: זו הבדיקה האמיתית
look_fits <- chk_fits$poly3
Q_look_in <- sapply(look_fits, function(f) f$predict(train$pregweek))
Q_look_cv <- sapply(PERCENTILES, function(p) cv_predict(qr_fitter(chk_specs$poly3), p))
first_look <- data.frame(percentile = PCT,
                         in_sample_all_pct = 100 * colMeans(train$bpd < Q_look_in),
                         cv_all_pct = 100 * colMeans(train$bpd < Q_look_cv),
                         penalty_in_sample = penalty_by_pct(Q_look_in),
                         penalty_cv = penalty_by_pct(Q_look_cv),
                         max_weekly_gap_cv_pp = sapply(seq_along(PERCENTILES), function(j)
                           100 * max(abs(tapply(train$bpd < Q_look_cv[, j], train$week, mean) - PERCENTILES[j]))))
save_table(first_look, "01_first_look_coverage")
# אותו דבר לפי שבוע, על הריונות מוסתרים: איפה בדיוק העקומה טועה
first_look_by_week <- data.frame(week = WEEKS, n = as.vector(table(train$week)),
                                 100 * apply(train$bpd < Q_look_cv, 2, function(b) tapply(b, train$week, mean)))
names(first_look_by_week)[-(1:2)] <- paste0("cv_below_", PCT_LABELS)
save_table(first_look_by_week, "01_first_look_by_week")
cat("\nFirst look, cubic polynomial (example only):\n")
print(first_look, digits = 4, row.names = FALSE)
cat("Total penalty, cv:", round(penalty_total(Q_look_cv), 4),
    "| week 5 spline, cv:", round(w6_pen$penalty[w6_pen$method == "week5_spline_reference" &
                                                  w6_pen$evaluation == "cv"], 4), "\n")

save_plot("01_first_look", function() {
  w <- seq(14, 40, 0.1)
  lwds <- c(2.5, 1.8, 1.2, 1.8, 2.5)
  plot(train$pregweek, train$bpd, pch = 16, cex = 0.22, col = alpha_col(COL_BULK, 0.12),
       xlim = c(14, 40), ylim = c(10, 110), xaxt = "n", yaxt = "n",
       xlab = heb("שבוע הריון"), ylab = heb("BPD (מ\"מ)"),
       main = heb("מבט ראשון: רגרסיית קוונטילים עם פולינום מדרגה 3 לכל אחוזון"),
       panel.first = soft_grid(seq(10, 110, 10)))
  week_axis()
  axis(2, at = seq(10, 110, 10), las = 1)
  for (j in seq_along(PERCENTILES)) {
    lines(w, had_q(w, PERCENTILES[j]), col = COL_OLD, lwd = lwds[j], lty = 2)
    lines(w, look_fits[[j]]$predict(w), col = COL_NEW, lwd = lwds[j])
    points(weekly_empirical$mean_age, weekly_empirical[[PCT_LABELS[j]]], pch = 21,
           bg = "white", col = COL_BULK, cex = 0.7)
  }
  legend("topleft", bty = "n", lty = c(1, 2, NA, 1, 1, 1), lwd = c(2.5, 2.5, NA, lwds[1:3]),
         pch = c(NA, NA, 21, NA, NA, NA), pt.bg = "white",
         col = c(COL_NEW, COL_OLD, COL_BULK, rep("grey35", 3)), seg.len = 3,
         legend = c(heb("רגרסיית קוונטילים: פולינום מדרגה 3"), "Hadlock",
                    heb("האחוזון של כל שבוע בנפרד"), heb("אחוזונים 3 ו־97.5"),
                    heb("אחוזונים 5 ו־95"), heb("אחוזון 10")))
}, pointsize = PLOT_PT_SLIDE)

cat("\nStage 1 done.\n")

## ======================== 2. המועמדים וציון על הריונות מוסתרים ===============
# מטרה: לכל אחד מחמשת האחוזונים, ציון לכל מודל מועמד על הריונות שהמודל לא ראה.
# ההחלטות: README, החלטות 2-4. פלט: 02_candidates.csv (מועמד x אחוזון).

# ---- 2א. המועמדים (README, החלטה 3) -------------------------------------------
# פולינומים מדרגה 1-4, וספליינים קוביים ברשימה קצרה. ספליין בלי קשרים זהה
# לפולינום מדרגה 3, ולכן לא נכנס פעמיים. שיטות המיקום כמו בשבוע 5, מעוגלות
# לשבוע שלם.
round_week <- function(x) floor(x + 0.5)
knot_list <- c(
  list("week 5: 21, 23, 26" = c(21, 23, 26)),
  setNames(lapply(1:3, function(K) round_week(quantile(train$pregweek, (1:K) / (K + 1), names = FALSE))),
           paste0("quantiles, ", 1:3, " knots")),
  setNames(lapply(1:3, function(K) round_week(CURVE_WEEKS[1] + diff(CURVE_WEEKS) * (1:K) / (K + 1))),
           paste0("equal width, ", 1:3, " knots")),
  list("clinical: 20, 30" = c(20, 30), "routine scans: 22, 32" = c(22, 32)))
candidates <- c(
  setNames(lapply(1:4, function(d) list(family = "poly", degree = d)), paste0("poly ", 1:4)),
  lapply(knot_list, function(k) list(family = "spline", knots = k)))
# אותו מיקום קשרים משתי שיטות שונות נשאר פעם אחת
dup <- duplicated(sapply(candidates, spec_label))
candidates <- candidates[!dup]
cand_info <- data.frame(candidate = names(candidates),
                        spec = sapply(candidates, spec_label),
                        family = sapply(candidates, `[[`, "family"),
                        coefs = sapply(candidates, function(s) ncol(design(s, 20))))
cat("\nCandidates:\n")
print(cand_info, row.names = FALSE)

# ---- 2ב. הציון (README, החלטה 4) ------------------------------------------------
# לכל מועמד ואחוזון, על הריונות מוסתרים:
#   pinball      הקנס של רגרסיית הקוונטילים, ממוצע על כל המדידות. קריטריון הבחירה.
#   pinball_se   טעות התקן שלו: סטיית התקן של הקנס בין 5 הקבוצות, חלקי שורש 5
#   below_pct    אחוז המדידות מתחת לעקומה, בכל הנתונים
#   penalty      קנס האחוזונים מההרצאה, לאחוזון הזה בלבד (לפי שבוע)
#   max_weekly_gap_pp  השבוע שבו אחוז המדידות מתחת לעקומה הכי רחוק מ-p
score_q <- function(q, j, folds = fold) {
  p <- PERCENTILES[j]
  per_fold <- sapply(seq_len(K_FOLDS), function(k) pinball(train$bpd[folds == k], q[folds == k], p))
  wk <- tapply(train$bpd < q, train$week, mean)
  c(pinball = pinball(train$bpd, q, p), pinball_se = sd(per_fold) / sqrt(K_FOLDS),
    below_pct = 100 * mean(train$bpd < q),
    penalty = mean(abs(wk - p)) / sqrt(p * (1 - p)),
    max_weekly_gap_pp = 100 * max(abs(wk - p)),
    setNames(per_fold, paste0("pf", seq_len(K_FOLDS))))   # pinball בכל קבוצה, לטעות תקן מזווגת
}
# תחזיות על הריונות מוסתרים לכל המועמדים: רשימה של מטריצות (מדידה x אחוזון).
# בחיפוש משתמשים ב-method = "fn": אותן עקומות כמו "br" (הבדל של פחות מ-10^-9
# מ"מ, 01_timing.csv), ופי 3 מהר יותר. המודלים הסופיים (סעיף 4) ב-"br".
SEARCH_METHOD <- "fn"
t_cv <- system.time(
  Q_cv <- lapply(candidates, function(s)
    sapply(PERCENTILES, function(p) cv_predict(qr_fitter(s, method = SEARCH_METHOD), p))))[["elapsed"]]
cat("\nCV fits:", length(candidates) * length(PERCENTILES) * K_FOLDS, "in", round(t_cv), "seconds\n")

# ---- 2ג. נקודות ייחוס, לא מועמדות ---------------------------------------------------
# הספליין הנורמלי של שבוע 5, מותאם מחדש בכל סיבוב כמו בשבוע 5: תוחלת = ספליין
# 21, 23, 26 בריבועים פחותים. סטיית תקן = sqrt(pi/2) כפול ספליין של |השארית|
# עם אותם קשרים. האחוזון = תוחלת + qnorm(p) כפול סטיית תקן.
w5_spec <- list(family = "spline", knots = c(21, 23, 26))
week5_fitter <- function(rows, p) {
  X <- design(w5_spec, train$pregweek[rows])
  b_mean <- .lm.fit(X, train$bpd[rows])$coefficients
  b_sd <- .lm.fit(X, abs(train$bpd[rows] - X %*% b_mean))$coefficients
  function(d) {
    Xd <- design(w5_spec, d$pregweek)
    as.vector(Xd %*% b_mean + qnorm(p) * sqrt(pi / 2) * Xd %*% b_sd)
  }
}
Q_w5_cv <- sapply(PERCENTILES, function(p) cv_predict(week5_fitter, p))
# בדיקה: זה בדיוק הקנס ששבוע 5 שמר על הריונות מוסתרים
w5_cv_saved <- w6_pen$penalty[w6_pen$method == "week5_spline_reference" & w6_pen$evaluation == "cv"]
stopifnot(abs(penalty_total(Q_w5_cv) - w5_cv_saved) < 1e-9)
ref_cv <- list("week 5 normal spline" = Q_w5_cv, "weekly empirical (week 6)" = Q_emp_cv)

# ---- 2ד. הטבלה --------------------------------------------------------------------
score_table <- function(Q_list, kind) do.call(rbind, lapply(names(Q_list), function(nm)
  do.call(rbind, lapply(seq_along(PERCENTILES), function(j)
    data.frame(candidate = nm, kind = kind, percentile = PCT[j], t(score_q(Q_list[[nm]][, j], j)))))))
cand_table <- merge(score_table(Q_cv, "candidate"), cand_info, by = "candidate", sort = FALSE)
ref_table <- score_table(ref_cv, "reference")
ref_table$spec <- ref_table$candidate; ref_table$family <- "reference"
ref_table$coefs <- c("week 5 normal spline" = 14, "weekly empirical (week 6)" = 26)[ref_table$candidate]

## ======================== 3. בחירת המודל לכל אחוזון ==========================
# מטרה: מודל אחד לכל אחוזון, לפי כלל שנקבע מראש, ובדיקה שהבחירה יציבה.
# הכלל (README, החלטות 2 ו-4), נקבע לפני שראינו את התוצאות:
#   א. בכל אחוזון בנפרד: המודל עם הכי מעט מקדמים שה-pinball שלו לא גבוה
#      מהטוב ביותר ועוד טעות תקן אחת. בתיקו במספר המקדמים: ה-pinball הנמוך.
#   ב. מבנה משותף: המודל עם הכי מעט מקדמים שעומד בסף של א בכל חמשת
#      האחוזונים. אם אין כזה: המודל שהחריגה הגדולה ביותר שלו מהסף, ביחידות
#      של טעות תקן, הקטנה ביותר.
#   ג. הבחירה הסופית: בכל אחוזון שבו המבנה המשותף עומד בסף, הוא נבחר. רק
#      באחוזון שבו הוא לא עומד בסף נבחר המודל מ-א.
# שינוי אחרי שראינו את התוצאות (README, החלטה 4א): הסף מחושב בטעות תקן
# מזווגת ולא בטעות התקן הרגילה. עם הרגילה הסף רחב מדי: הבחירה לא יציבה בין
# חלוקות, ובחלקן נבחר פולינום מדרגה 3. הכלל המקורי עדיין מחושב ומדווח
# (preset_* בטבלאות).
# פלטים: 02_candidates.csv, 03_choice.csv, 03_penalty_preview.csv, 03_stability.csv

# טעות תקן מזווגת: כל המודלים נבדקים על אותן מדידות, ולכן ההבדל ביניהם בכל
# קבוצה רועש הרבה פחות מהציון עצמו. כאן: סטיית התקן של ההפרש (מועמד פחות
# הטוב ביותר) בין 5 הקבוצות, חלקי שורש 5.
add_paired <- function(tab) {
  pf <- paste0("pf", seq_len(K_FOLDS))
  tab$paired_se <- NA_real_
  for (pc in unique(tab$percentile)) {
    i <- which(tab$percentile == pc)
    b <- i[which.min(tab$pinball[i])]
    d <- sweep(as.matrix(tab[i, pf]), 2, as.numeric(tab[b, pf]))
    tab$paired_se[i] <- apply(d, 1, sd) / sqrt(K_FOLDS)
  }
  tab
}

# הכלל לטבלת ציונים אחת (מועמדים בלבד). מחזיר את הבחירה לכל אחוזון.
# paired = TRUE: הכלל בשימוש (החלטה 4א). paired = FALSE: הכלל שנקבע מראש.
apply_rule <- function(tab, paired = TRUE) {
  tab <- add_paired(tab)
  tab$best_pinball <- ave(tab$pinball, tab$percentile, FUN = min)
  tab$best_se <- ave(seq_len(nrow(tab)), tab$percentile, FUN = function(i)
    rep(tab$pinball_se[i[which.min(tab$pinball[i])]], length(i)))
  # החריגה מהטוב ביותר ביחידות של טעות תקן (0 = הטוב ביותר, 1 = על הסף)
  tab$excess_preset_se <- (tab$pinball - tab$best_pinball) / tab$best_se
  tab$excess_paired_se <- ifelse(tab$paired_se > 0, (tab$pinball - tab$best_pinball) / tab$paired_se, 0)
  tab$within_preset <- tab$excess_preset_se <= 1
  tab$within_paired <- tab$excess_paired_se <= 1
  ok <- if (paired) tab$within_paired else tab$within_preset
  ex <- if (paired) tab$excess_paired_se else tab$excess_preset_se
  pick <- function(i) { i <- i[ok[i]]; i <- i[tab$coefs[i] == min(tab$coefs[i])]; tab$candidate[i[which.min(tab$pinball[i])]] }
  pcts <- sort(unique(tab$percentile))
  separate <- sapply(pcts, function(pc) pick(which(tab$percentile == pc)))
  ok_all <- tapply(ok, tab$candidate, all)
  worst  <- tapply(ex, tab$candidate, max)
  ncoef  <- tapply(tab$coefs, tab$candidate, `[`, 1)
  common <- if (any(ok_all)) {
    el <- names(ok_all)[ok_all]
    el <- el[ncoef[el] == min(ncoef[el])]
    el[which.min(worst[el])]
  } else names(worst)[which.min(worst)]
  common_ok <- sapply(pcts, function(pc) ok[tab$candidate == common & tab$percentile == pc])
  list(table = tab, separate = setNames(separate, pcts), common = common,
       final = setNames(ifelse(common_ok, common, separate), pcts))
}
rule <- apply_rule(cand_table)                         # הבחירה (טעות תקן מזווגת)
rule_preset <- apply_rule(cand_table, paired = FALSE)  # הכלל שנקבע מראש, לדיווח
cand_table <- rule$table
cand_table$chosen <- cand_table$candidate == rule$final[as.character(cand_table$percentile)]
cand_table$preset_choice <- cand_table$candidate == rule_preset$final[as.character(cand_table$percentile)]
ref_table[setdiff(names(cand_table), names(ref_table))] <- NA
out_cols <- c("percentile", "candidate", "kind", "family", "spec", "coefs", "pinball",
              "paired_se", "excess_paired_se", "within_paired", "chosen",
              "pinball_se", "excess_preset_se", "within_preset", "preset_choice",
              "below_pct", "penalty", "max_weekly_gap_pp")
all_scores <- rbind(cand_table[, out_cols], ref_table[, out_cols])
all_scores <- all_scores[order(all_scores$percentile, all_scores$kind, all_scores$pinball), ]
save_table(all_scores, "02_candidates")

cat("\nCandidates by percentile (pinball on hidden pregnancies, lower = better):\n")
for (pc in PCT) {
  cat("\n--", paste0("P", pc), "--\n")
  print(all_scores[all_scores$percentile == pc, c("candidate", "coefs", "pinball", "excess_paired_se",
                                                   "within_paired", "chosen", "excess_preset_se",
                                                   "preset_choice", "penalty", "max_weekly_gap_pp")],
        digits = 4, row.names = FALSE)
}

# טבלת הבחירה: לכל אחוזון, הבחירה הנפרדת, המבנה המשותף והבחירה הסופית,
# ולצידן מה הכלל שנקבע מראש היה בוחר
choice <- data.frame(percentile = PCT, separate_choice = rule$separate[as.character(PCT)],
                     common_structure = rule$common, final_choice = rule$final[as.character(PCT)],
                     common_excess_paired_se = sapply(PCT, function(pc)
                       cand_table$excess_paired_se[cand_table$candidate == rule$common & cand_table$percentile == pc]),
                     preset_separate_choice = rule_preset$separate[as.character(PCT)],
                     preset_final_choice = rule_preset$final[as.character(PCT)])
# קנס האחוזונים של כל בחירה, לאחוזון ובסך הכול, על הריונות מוסתרים.
# מבט מקדים בלבד. ההשוואה המלאה בסעיף 7.
Q_final_cv  <- sapply(seq_along(PCT), function(j) Q_cv[[rule$final[[j]]]][, j])
Q_preset_cv <- sapply(seq_along(PCT), function(j) Q_cv[[rule_preset$final[[j]]]][, j])
choice$penalty_final <- penalty_by_pct(Q_final_cv)
choice$penalty_preset <- penalty_by_pct(Q_preset_cv)
choice$penalty_week5_normal <- penalty_by_pct(Q_w5_cv)
save_table(choice, "03_choice")
cat("\nChoice:\n")
print(choice, digits = 3, row.names = FALSE)

penalty_compare <- data.frame(
  method = c("chosen (paired SE)", "pre-set rule", "week 5 normal spline"),
  penalty_cv = c(penalty_total(Q_final_cv), penalty_total(Q_preset_cv), penalty_total(Q_w5_cv)),
  penalty_se = c(penalty_se(Q_final_cv), penalty_se(Q_preset_cv), penalty_se(Q_w5_cv)))
save_table(penalty_compare, "03_penalty_preview")
cat("\nTotal percentile penalty, hidden pregnancies:\n")
print(penalty_compare, digits = 3, row.names = FALSE)

# ---- 3ב. יציבות הבחירה ------------------------------------------------------------
# אותו כלל ב-5 חלוקות אחרות להריונות (seeds 2027-2031, כמו בשבוע 5). כאן עם
# method = "fn": אותן עקומות (01_timing.csv), פי 3 מהר יותר.
stability <- do.call(rbind, lapply(2027:2031, function(s) {
  set.seed(s)
  f <- sample(rep(seq_len(K_FOLDS), length.out = length(ug)))[match(train$preg_id, ug)]
  Qs <- lapply(candidates, function(sp)
    sapply(PERCENTILES, function(p) cv_predict(qr_fitter(sp, method = "fn"), p, folds = f)))
  tab <- do.call(rbind, lapply(names(Qs), function(nm) do.call(rbind, lapply(seq_along(PERCENTILES), function(j)
    data.frame(candidate = nm, percentile = PCT[j], t(score_q(Qs[[nm]][, j], j, folds = f)))))))
  tab <- merge(tab, cand_info[, c("candidate", "coefs")], by = "candidate")
  r <- apply_rule(tab)
  rp <- apply_rule(tab, paired = FALSE)
  data.frame(seed = s, percentile = PCT, separate_choice = r$separate[as.character(PCT)],
             common_structure = r$common, final_choice = r$final[as.character(PCT)],
             main_choice_within = sapply(seq_along(PCT), function(j)
               r$table$within_paired[r$table$candidate == rule$final[[j]] & r$table$percentile == PCT[j]]),
             preset_final_choice = rp$final[as.character(PCT)])
}))
save_table(stability, "03_stability")
cat("\nStability across other splits:\n")
print(stability, row.names = FALSE)

cat("\nStages 2-3 done.\n")

## ======================== 4. המודלים הסופיים =================================
# מטרה: התאמה של המודל שנבחר לכל אחוזון על כל קובץ האימון (method = "br",
# הפתרון המדויק), נוסחה לכל אחוזון, וטבלת אחוזונים לכל שבוע.
# פלטים: 04_final_models.csv, 04_formulas.csv, 04_percentiles_by_week.csv
# רווחי סמך לעקומות עצמן (bootstrap עם התאמה מחדש, README החלטה 8) לא נעשים
# כאן. רווחי הסמך לכיסוי נעשים בסעיף 7.

# ---- 4א. ההתאמה הסופית --------------------------------------------------------------
final_specs <- lapply(rule$final[as.character(PCT)], function(nm) candidates[[nm]])
final_fits  <- lapply(seq_along(PERCENTILES), function(j) fit_qr(final_specs[[j]], PERCENTILES[j], method = "br"))
names(final_fits) <- PCT_LABELS
# הפונקציה של המודל החדש, באותו ממשק כמו המודלים להשוואה (סעיף 0ד): q(w, p)
qr_q <- function(w, p) final_fits[[match(p, PERCENTILES)]]$predict(w)
cat("\nFinal models:", paste(PCT_LABELS, sapply(final_specs, spec_label), sep = " = ", collapse = " | "), "\n")

# ---- 4ב. המקדמים והנוסחאות ----------------------------------------------------------
# טבלה ארוכה: שורה לכל אחוזון ואיבר. המקדמים בשבועות (w), כמו בנוסחה.
final_models <- do.call(rbind, lapply(seq_along(final_fits), function(j)
  data.frame(percentile = PCT[j], spec = spec_label(final_specs[[j]]),
             term = final_fits[[j]]$terms$term, coef = final_fits[[j]]$terms$coef)))
save_table(final_models, "04_final_models")
# אותו דבר כטבלה רחבה (איבר x אחוזון), כשלכל האחוזונים אותו מבנה. נוח למצגת.
if (length(unique(sapply(final_specs, spec_label))) == 1) {
  coef_wide <- data.frame(term = final_fits[[1]]$terms$term,
                          sapply(final_fits, function(f) f$terms$coef), check.names = FALSE)
  cat("\nCoefficients (rows = terms, w in weeks):\n")
  print(coef_wide, digits = 5, row.names = FALSE)
}

# הנוסחה כטקסט, ו-כמה הנוסחה המעוגלת ל-5 ספרות משמעותיות (כמו במצגת) סוטה
# מהעקומה, על רשת צפופה 14-40
w_fine <- seq(CURVE_WEEKS[1], CURVE_WEEKS[2], 0.01)
formulas <- data.frame(percentile = PCT, spec = sapply(final_specs, spec_label),
                       formula = sapply(final_fits, function(f) terms_formula(f$terms)),
                       max_dev_5digits_mm = sapply(final_fits, function(f)
                         max(abs(eval_terms(transform(f$terms, coef = signif(coef, 5)), w_fine) -
                                 f$predict(w_fine)))))
save_table(formulas, "04_formulas")
cat("\nFormulas (5 significant digits):\n")
for (j in seq_len(nrow(formulas)))
  cat(" ", PCT_LABELS[j], "=", formulas$formula[j], "\n")
cat("Max deviation of the rounded formulas from the curves (mm):",
    signif(max(formulas$max_dev_5digits_mm), 2), "\n")

# ---- 4ג. טבלת אחוזונים לכל שבוע ------------------------------------------------------
# בכל שבוע שלם 14-40: המודל החדש, ולצידו הספליין הנורמלי של שבוע 5 ו-Hadlock.
# ההפרש מהמודל של שבוע 5 מראה איפה ההנחה הנורמלית שינתה את העקומות.
percentile_weeks <- CURVE_WEEKS[1]:CURVE_WEEKS[2]
pct_cols <- function(qfun, prefix) {
  m <- q_matrix(qfun, percentile_weeks)
  colnames(m) <- paste0(prefix, PCT_LABELS)
  m
}
percentiles_by_week <- data.frame(week = percentile_weeks, pct_cols(qr_q, ""),
                                  pct_cols(w5_q, "week5_"), pct_cols(had_q, "hadlock_"),
                                  check.names = FALSE)
for (lb in PCT_LABELS)
  percentiles_by_week[[paste0("diff_vs_week5_", lb)]] <- percentiles_by_week[[lb]] - percentiles_by_week[[paste0("week5_", lb)]]
save_table(percentiles_by_week, "04_percentiles_by_week")
cat("\nPercentiles of the new model by week (mm):\n")
print(percentiles_by_week[, c("week", PCT_LABELS)], digits = 4, row.names = FALSE)
cat("\nNew model minus week 5 (mm):\n")
print(percentiles_by_week[, c("week", paste0("diff_vs_week5_", PCT_LABELS))], digits = 2, row.names = FALSE)

cat("\nStage 4 done.\n")

## ======================== 5. בדיקות תקינות של העקומות ======================
# מטרה: לוודא שהעקומות הגיוניות לפני שבודקים כמה הן מכוילות.
# החלטה: 7 (מה עושים אם עקומות נחצות).
# מה צריך להיות כאן, על רשת צפופה של 14-40:
#   - חציות: בכל גיל P3 < P5 < P10 < P95 < P97.5. במודלים נפרדים לכל אחוזון
#     זה לא מובטח, בניגוד למודל הנורמלי
#   - כל עקומה עולה לאורך ההריון
#   - הקצוות: שבוע 14 ושבועות 39-40, שם יש פחות נתונים. רוחב הטווח P3-P97.5
#     לפי שבוע, מול שבוע 5
#   - אסימטריה: המרחק מ-P3 לחציון לעומת המרחק מהחציון ל-P97.5 (בעזרת
#     התוחלת של שבוע 5). זה מה שהשיטה הנורמלית לא יכלה לתפוס
# פלטים: 05_sanity_checks.csv, 05_range_width.csv

## ======================== 6. הגרף המרכזי =====================================
# מטרה: דרישת המטלה: הנתונים, ועל גבם האחוזונים של הרגרסיה.
# מה צריך להיות כאן (PLOT_PT_SLIDE, heb() לכל טקסט עברי):
#   - 06_quantile_curves.png: נקודות הנתונים באפור, חמש העקומות בכתום, Hadlock
#     בכחול מקווקו, ונקודות האחוזון האמפירי השבועי (weekly_empirical)
#   - 06_vs_week5.png: רגרסיית הקוונטילים מול הספליין הנורמלי של שבוע 5
#     (אפור-כחלחל). ההבדל העיקרי צפוי בזנב התחתון
#   - אולי: הגדלה של הקצוות (שבועות 14-17 ו-36-40)
# אחרי שמירה: לפתוח ולבדוק תוויות, חפיפות ומקרא.

## ======================== 7. טיב ההתאמה, בלי קובץ הבדיקה ===================
# מטרה: לבדוק אם העקומות מצליחות. החלטה 5 מפרטת למה כל בדיקה נחוצה.
# מה צריך להיות כאן, לרגרסיית הקוונטילים ולמודלים להשוואה (ref_models):
#   א. אחוז מתחת לכל עקומה לפי שבוע, על הנתונים שעליהם הותאם ועל הריונות
#      מוסתרים (המדד הראשי), עם רווחי סמך ב-bootstrap לפי הריון
#   ב. בכמה מתוך 26 השבועות האחוז הנקוב מחוץ לרווח הסמך (כמו בשבוע 5)
#   ג. קנס האחוזונים ו-pinball, מול שבוע 5 ושבוע 6 (00_reference_penalties)
#   ד. אחוז מתחת לעקומה לפי היום בתוך השבוע (הבדיקה של שבוע 6)
#   ה. התאמת יתר: הפער בין הנתונים שעליהם הותאם להריונות מוסתרים
#   ו. גרף כיסוי לפי שבוע, כמו 07_percentile_coverage של שבוע 5
# פלטים: 07_coverage.csv, 07_coverage_summary.csv, 07_penalty.csv,
#        07_day_in_week.csv, 07_overfit_check.csv, 07_percentile_coverage.png

## ======================== 8. סיכום ===========================================
# מטרה: תשובה לשאלת השבוע: האם התאמה ישירה לאחוזונים טובה יותר מהשיטה
# הנורמלית של שבוע 5, והאם השיפור שווה את המחיר (5 נוסחאות במקום 2, חציות).
# מה צריך להיות כאן: טבלה אחת שמסכמת את המדדים העיקריים לכל השיטות.
# פלטים: 08_summary.csv
