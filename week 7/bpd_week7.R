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
#    6. גרפים: הגרף המרכזי (הנתונים ועל גבם עקומות האחוזונים), השיטה והבחירה
#    7. טיב ההתאמה, בלי קובץ הבדיקה
#    8. סיכום: רגרסיית קוונטילים מול השיטה הנורמלית של שבוע 5
#
#  להריץ מתיקיית השורש: Rscript "week 7/bpd_week7.R". זמן ריצה: דקה וחצי עד 9 דקות,
#  תלוי במחשב. אחר כך, למצגת: python3 "week 7/build_slides.py"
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
# "מתחת לעקומה" = bpd < העקומה, כמו בשבוע 6 (החלטה 3 שם). מדידה ששווה לעקומה
# לא נספרת כמתחת (README, החלטה 9).
# עקומת רגרסיית קוונטילים עוברת בדיוק דרך חלק מהמדידות, ובגלל ערכים חוזרים
# (אותו גיל ואותו BPD) גם דרך מדידות של הריונות אחרים. המחשב שומר את העקומה
# שם כ-53.000000000001 או כ-52.999999999999, לפי רעש עיגול, ואז הרעש מחליט אם
# המדידה "מתחת". לכן "שווה" = במרחק של פחות מ-EQ_TOL מ"מ מהעקומה. ההפרש הקטן
# ביותר בין שני ערכי BPD שונים בנתונים הוא 0.02 מ"מ, פי 20,000 מהסבילות.
EQ_TOL <- 1e-6
is_below <- function(y, q) y < q - EQ_TOL

# הקנס של רגרסיית קוונטילים (check / pinball loss): שארית חיובית מקבלת משקל p,
# שארית שלילית משקל 1-p. האחוזון p הוא בדיוק הערך שממזער אותו. נמוך = טוב.
pinball <- function(y, q, p) { u <- y - q; mean(u * (p - (u < 0))) }

# מטריצת "מתחת לעקומה": שורה לכל מדידה, עמודה לכל אחוזון.
# Q = מטריצת ערכי העקומות (אותו מבנה).
below_matrix <- function(Q) sweep(Q, 1, train$bpd, function(q, y) is_below(y, q)) * 1

# קנס האחוזונים מההרצאה, כמו בשבועות 4–6: לכל אחוזון, ממוצע על השבועות של
# |אחוז מתחת - p| חלקי sqrt(p(1-p)), ואחר כך ממוצע על האחוזונים.
penalty_by_pct <- function(Q, idx = rep(TRUE, nrow(train))) {
  sapply(seq_along(PERCENTILES), function(j) {
    p <- PERCENTILES[j]
    wk <- tapply(is_below(train$bpd, Q[, j])[idx], train$week[idx], mean)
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
#     בכ-10^-12 מ"מ, ולכן כאן "על העקומה" = במרחק של פחות מ-EQ_TOL (סעיף 0ו).
#     מספר המדידות שעל העקומה נשמר לטבלה (README, החלטה 9).
ON_CURVE_TOL <- EQ_TOL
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
                         in_sample_all_pct = 100 * colMeans(is_below(train$bpd, Q_look_in)),
                         cv_all_pct = 100 * colMeans(is_below(train$bpd, Q_look_cv)),
                         penalty_in_sample = penalty_by_pct(Q_look_in),
                         penalty_cv = penalty_by_pct(Q_look_cv),
                         max_weekly_gap_cv_pp = sapply(seq_along(PERCENTILES), function(j)
                           100 * max(abs(tapply(is_below(train$bpd, Q_look_cv[, j]), train$week, mean) - PERCENTILES[j]))))
save_table(first_look, "01_first_look_coverage")
# אותו דבר לפי שבוע, על הריונות מוסתרים: איפה בדיוק העקומה טועה
first_look_by_week <- data.frame(week = WEEKS, n = as.vector(table(train$week)),
                                 100 * apply(is_below(train$bpd, Q_look_cv), 2, function(b) tapply(b, train$week, mean)))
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
  wk <- tapply(is_below(train$bpd, q), train$week, mean)
  c(pinball = pinball(train$bpd, q, p), pinball_se = sd(per_fold) / sqrt(K_FOLDS),
    below_pct = 100 * mean(is_below(train$bpd, q)),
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
#   - הקצוות: שבוע 14 ושבועות 39-40, שם יש פחות נתונים. המרחקים בין העקומות
#     לפי שבוע, מול שבוע 5
#   - אסימטריה: המרחק מ-P5 לחציון לעומת המרחק מהחציון ל-P95. החציון מותאם
#     ברגרסיית קוונטילים עם אותו ספליין. זה מה שהשיטה הנורמלית לא יכלה לתפוס
# פלטים: 05_sanity_checks.csv, 05_gaps_by_week.csv, 05_edge_data.csv,
#        05_asymmetry.csv

# ---- 5א. חציות ועלייה ---------------------------------------------------------------
# רשת של 0.001 שבוע (פחות מ-9 דקות) בין 14 ל-40: 26,001 נקודות. רשת כזו צפופה
# מספיק כדי שחצייה לא תוכל "להסתתר" בין שתי נקודות ברשת.
# חציות: בכל נקודה, המרחק בין כל שני אחוזונים שכנים חייב להיות חיובי.
# עלייה: כל עקומה חייבת לעלות בין כל שתי נקודות סמוכות ברשת.
# לכל זוג ולכל עקומה נשמר הערך הקטן ביותר והגיל שבו הוא מתקבל: שם המקום הצפוף.
w_grid <- seq(CURVE_WEEKS[1], CURVE_WEEKS[2], by = 0.001)
Q_grid <- q_matrix(qr_q, w_grid)
crossing_checks <- do.call(rbind, lapply(1:(length(PCT) - 1), function(k) {
  gap <- Q_grid[, k + 1] - Q_grid[, k]
  data.frame(check = paste("gap", PCT_LABELS[k + 1], "minus", PCT_LABELS[k]),
             min_value_mm = min(gap), at_week = w_grid[which.min(gap)],
             n_violations = sum(gap <= 0), passed = all(gap > 0))
}))
# העלייה מחושבת למרווח של יום (1/7 שבוע), כדי שהמספר יהיה מובן: מ"מ ליום
rise_checks <- do.call(rbind, lapply(seq_along(PCT), function(k) {
  slope <- diff(Q_grid[, k]) / 0.001 / 7
  data.frame(check = paste("daily rise", PCT_LABELS[k]),
             min_value_mm = min(slope), at_week = w_grid[which.min(slope) + 1],
             n_violations = sum(slope <= 0), passed = all(slope > 0))
}))
sanity_checks <- rbind(crossing_checks, rise_checks)
save_table(sanity_checks, "05_sanity_checks")
cat("\nSanity checks on a grid of 0.001 weeks, 14-40 (min gap / min rise per day, mm):\n")
print(sanity_checks, digits = 3, row.names = FALSE)

# ---- 5ב. הקצוות ---------------------------------------------------------------------
# בקצוות יש מעט מדידות, ושם עקומה גמישה "בורחת" או נצמדת לעקומה השכנה.
# (1) המרחקים בין כל שתי עקומות שכנות, בכל שבוע שלם 14-40, במודל החדש ובשבוע 5.
#     בשבוע 5 כל המרחקים נקבעים מאותה סטיית תקן, ולכן הם משתנים יחד ובאופן חלק.
#     כאן כל עקומה חופשית. היחס "חדש חלקי שבוע 5" מראה איפה העקומות נדחסו
#     (יחס קטן מ-1) או התרחקו (יחס גדול מ-1).
gap_table <- function(Q) {
  g <- Q[, -1, drop = FALSE] - Q[, -ncol(Q), drop = FALSE]
  colnames(g) <- paste0(PCT_LABELS[-1], "_minus_", PCT_LABELS[-length(PCT)])
  cbind(g, width_P97.5_minus_P3 = Q[, ncol(Q)] - Q[, 1])
}
gaps_new <- gap_table(q_matrix(qr_q, percentile_weeks))
gaps_w5  <- gap_table(q_matrix(w5_q, percentile_weeks))
gaps_by_week <- data.frame(week = percentile_weeks, gaps_new,
                           setNames(as.data.frame(gaps_w5), paste0("week5_", colnames(gaps_w5))),
                           setNames(as.data.frame(gaps_new / gaps_w5), paste0("ratio_", colnames(gaps_new))),
                           check.names = FALSE)
save_table(gaps_by_week, "05_gaps_by_week")
cat("\nGaps between neighbouring curves (mm), new model / week 5 ratio:\n")
print(gaps_by_week[, c("week", colnames(gaps_new), paste0("ratio_", colnames(gaps_new)))],
      digits = 2, row.names = FALSE)

# (2) כמה מדידות יש בקצוות, וכמה מהן בזנב של כל אחוזון (על הנתונים שעליהם
#     הותאם המודל). זה כמות המידע שקובעת את העקומה שם. חצאי שבוע, כי העקומה
#     בשבוע 14 נקבעת בעיקר מהמדידות הקרובות ל-14 ולא מכל שבוע 14.
edge_bins <- list("14.0-14.5" = c(14, 14.5), "14.5-15.0" = c(14.5, 15),
                  "39.0-39.5" = c(39, 39.5), "39.5-40.0" = c(39.5, 40.01))
B_new <- below_matrix(q_matrix(qr_q))
edge_data <- do.call(rbind, lapply(names(edge_bins), function(nm) {
  r <- edge_bins[[nm]]
  i <- train$pregweek >= r[1] & train$pregweek < r[2]
  # בזנב התחתון סופרים מתחת לעקומה, ובזנב העליון מעל או על העקומה
  tail_n <- sapply(seq_along(PCT), function(j)
    if (PERCENTILES[j] < 0.5) sum(B_new[i, j]) else sum(1 - B_new[i, j]))
  data.frame(age_range = nm, n = sum(i), t(setNames(tail_n, paste0("tail_n_", PCT_LABELS))))
}))
save_table(edge_data, "05_edge_data")
cat("\nMeasurements at the edges, and how many are in each tail:\n")
print(edge_data, row.names = FALSE)

# ---- 5ג. אסימטריה ---------------------------------------------------------------------
# השאלה: האם הזנב התחתון ארוך מהעליון? בשיטה הנורמלית של שבוע 5 זה בלתי אפשרי:
# המרחק מהתוחלת ל-P5 שווה תמיד למרחק מהתוחלת ל-P95.
# איך מודדים: P5 ו-P95 הם הזוג הסימטרי היחיד בחמשת האחוזונים (P3 ו-P97.5 לא:
# 3% מלמטה מול 2.5% מלמעלה). "האמצע" הוא החציון (P50), מותאם ברגרסיית
# קוונטילים עם אותו מבנה כמו חמש העקומות. P50 משמש רק לבדיקה הזו, ולא נכנס
# למודל הסופי.
#   lower = P50 - P5, upper = P95 - P50, ratio = lower / upper
#   ratio > 1: הזנב התחתון ארוך יותר. בשבוע 5: ratio = 1 בדיוק בכל גיל.
stopifnot(length(unique(sapply(final_specs, spec_label))) == 1)   # מבנה משותף
median_fit <- fit_qr(final_specs[[1]], 0.5, method = "br")
asym_weeks <- percentile_weeks
P50 <- median_fit$predict(asym_weeks)
asymmetry <- data.frame(week = asym_weeks, P5 = qr_q(asym_weeks, 0.05), P50 = P50,
                        P95 = qr_q(asym_weeks, 0.95))
asymmetry$lower_mm <- asymmetry$P50 - asymmetry$P5
asymmetry$upper_mm <- asymmetry$P95 - asymmetry$P50
asymmetry$ratio <- asymmetry$lower_mm / asymmetry$upper_mm
# ההפרש בין החציון החדש לתוחלת של שבוע 5: אם הזנב התחתון ארוך, התוחלת נמשכת
# למטה, והחציון יוצא מעליה
asymmetry$P50_minus_week5_mean <- P50 - eval_terms(w5_mean_terms, asym_weeks)
# אותה בדיקה על כל הנתונים יחד, בלי מודל: האם בשאריות מהחציון יש אסימטריה
res_med <- train$bpd - median_fit$predict(train$pregweek)
asym_overall <- data.frame(
  quantity = c("lower: median minus P5 of residuals (mm)", "upper: P95 minus median of residuals (mm)",
               "ratio lower / upper", "weeks with ratio > 1", "weeks"),
  value = c(-quantile(res_med, 0.05, names = FALSE), quantile(res_med, 0.95, names = FALSE),
            -quantile(res_med, 0.05, names = FALSE) / quantile(res_med, 0.95, names = FALSE),
            sum(asymmetry$ratio > 1), nrow(asymmetry)))
save_table(asymmetry, "05_asymmetry")
save_table(asym_overall, "05_asymmetry_overall")
cat("\nAsymmetry: lower = P50 - P5, upper = P95 - P50 (mm). ratio > 1 = longer lower tail:\n")
print(asymmetry[, c("week", "lower_mm", "upper_mm", "ratio", "P50_minus_week5_mean")],
      digits = 3, row.names = FALSE)
print(asym_overall, digits = 3, row.names = FALSE)

cat("\nStage 5 done.\n")

## ======================== 6. גרפים: העקומות, השיטה והבחירה ===================
# מטרה: דרישת המטלה: הנתונים, ועל גבם האחוזונים של הרגרסיה (06_quantile_curves),
# ושאר הגרפים של העקומות, השיטה והבחירה, למצגת. כל גרף נשמר בדיוק בגודל שבו
# הוא נכנס לשקף (אינצ'ים), עם pointsize = PLOT_PT_SLIDE, כך שגודל הטקסט בגרף
# זהה לגודל הטקסט בשקף. גרפי הכיסוי (שצריכים את סעיף 7) נמצאים בסעיף 7ח.
# צבעים (סעיף 0ב): כתום = רגרסיית הקוונטילים, אפור-כחלחל = הספליין הנורמלי של
# שבוע 5, אפור-כחלחל בהיר = חלופה שנשקלה, כחול = Hadlock, אפור = נתונים ויעד.
# פלטים: 06_quantile_curves.png, 06_pinball_loss.png, 06_candidates.png,
#        06_rule_choice.png, 06_asymmetry.png, 06_edges_zoom.png

COL_ALT_LT <- "#A9B5BE"      # חלופה שנשקלה, בגוון בהיר (כמו בשבוע 6)
COL_TARGET <- "grey45"       # הערך הרצוי (קו מקווקו)
AX_CEX <- 0.85               # תוויות השנתות: כ-13.5 נקודות, כמו בגרפי שבוע 6

# שמות המועמדים בעברית, כטקסט מוכן לגרף: "ספליין 21 23 26", "פולינום מדרגה 3".
# בגרף הקשרים בלי פסיקים: heb() מציבה פיסוק שצמוד למספר בצד הלא נכון (נבדק מול
# תצוגה של דפדפן). פיסוק שצמוד למילה עברית מוצג נכון.
knots_txt <- function(spec_text) gsub(",", "", sub("spline \\| knots: ", "", spec_text))
cand_heb <- function(spec_text) {
  heb(ifelse(grepl("^poly", spec_text), paste("פולינום מדרגה", sub("poly deg ", "", spec_text)),
             paste("ספליין", knots_txt(spec_text))))
}

# ---- 6א. הגרף המרכזי: הנתונים ועקומות האחוזונים -------------------------------
# משמאל: כל ההריון. מימין: הגדלה של הזנב התחתון בשבועות 21-27, שם האחוזון של
# כל שבוע משתנה הכי מהר ושם Hadlock רחוק מהנתונים. נקודות לבנות: האחוזון של כל
# שבוע בנפרד (ממוקם בגיל הממוצע של השבוע), לבדיקה בעין שהעקומה עוברת דרכן.
ZOOM_W <- c(21, 27)
save_plot("06_quantile_curves", function() {
  w <- seq(14, 40, 0.05)
  wz <- seq(ZOOM_W[1], ZOOM_W[2], 0.02)
  low <- 1:3                                       # P3, P5, P10
  in_zoom <- weekly_empirical$week >= ZOOM_W[1] & weekly_empirical$week < ZOOM_W[2]
  z_vals <- c(sapply(PERCENTILES[low], function(p) c(qr_q(wz, p), had_q(wz, p))),
              unlist(weekly_empirical[in_zoom, PCT_LABELS[low]]))
  z_y <- c(floor(min(z_vals)) - 1, ceiling(max(z_vals)) + 1)
  layout(matrix(1:2, 1), widths = c(1.45, 1))
  # --- כל ההריון
  par(mar = c(3.6, 3.9, 0.6, 4.2), mgp = c(2.3, 0.6, 0))
  plot(train$pregweek, train$bpd, pch = 16, cex = 0.18, col = alpha_col(COL_BULK, 0.10),
       xlim = c(14, 40), ylim = c(10, 110), xaxt = "n", yaxt = "n", xaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("BPD במ\"מ"), panel.first = soft_grid(seq(10, 110, 10)))
  axis(1, at = seq(14, 40, 2), cex.axis = AX_CEX)
  axis(1, at = 14:40, labels = FALSE, tcl = -0.25)
  axis(2, at = seq(10, 110, 10), las = 1, cex.axis = AX_CEX)
  for (p in PERCENTILES) lines(w, had_q(w, p), col = COL_OLD, lwd = 1.4, lty = 2)
  for (p in PERCENTILES) lines(w, qr_q(w, p), col = COL_NEW, lwd = 2)
  rect(ZOOM_W[1], z_y[1], ZOOM_W[2], z_y[2], border = "grey20", lwd = 1.2)
  text(ZOOM_W[2] + 0.3, z_y[1] + 2.5, heb("הגדלה מימין"), adj = 0, cex = 0.75, col = "grey20")
  # תוויות ישירות בקצה: שתי קבוצות, כי בשבוע 40 העקומות במרחק של כ-1 מ"מ
  par(xpd = NA)
  text(40.3, mean(sapply(PERCENTILES[4:5], qr_q, w = 40)), "P95, P97.5", adj = 0, cex = 0.75, col = COL_NEW, font = 2)
  text(40.3, mean(sapply(PERCENTILES[1:3], qr_q, w = 40)), "P3, P5, P10", adj = 0, cex = 0.75, col = COL_NEW, font = 2)
  par(xpd = FALSE)
  legend("bottomright", bty = "n", cex = 0.8, seg.len = 2.2, y.intersp = 1.1,
         lty = c(1, 2, NA, NA), lwd = c(2, 1.4, NA, NA), pch = c(NA, NA, 21, 16),
         pt.bg = "white", pt.cex = c(NA, NA, 1, 0.6),
         col = c(COL_NEW, COL_OLD, "grey15", alpha_col(COL_BULK, 0.5)),
         legend = c(heb("רגרסיית קוונטילים"), "Hadlock", heb("האחוזון של כל שבוע בנפרד"), heb("מדידות")))
  # --- הגדלה: P3, P5, P10 בשבועות 21-27
  par(mar = c(3.6, 3.2, 0.6, 3.4))
  keep <- train$pregweek >= ZOOM_W[1] & train$pregweek <= ZOOM_W[2]
  plot(train$pregweek[keep], train$bpd[keep], pch = 16, cex = 0.25, col = alpha_col(COL_BULK, 0.12),
       xlim = ZOOM_W, ylim = z_y, xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i",
       xlab = heb("שבוע הריון"), ylab = "",
       panel.first = abline(v = ZOOM_W[1]:ZOOM_W[2], h = seq(z_y[1], z_y[2], 2), col = "grey92"))
  axis(1, at = ZOOM_W[1]:ZOOM_W[2], cex.axis = AX_CEX)
  axis(2, at = seq(z_y[1], z_y[2], 2), las = 1, cex.axis = AX_CEX)
  for (j in low) lines(wz, had_q(wz, PERCENTILES[j]), col = COL_OLD, lwd = 1.6, lty = 2)
  for (j in low) lines(wz, qr_q(wz, PERCENTILES[j]), col = COL_NEW, lwd = 2.4)
  for (j in low) points(weekly_empirical$mean_age[in_zoom], weekly_empirical[[PCT_LABELS[j]]][in_zoom],
                        pch = 21, bg = "white", col = "grey15", cex = 1.05)
  box()
  par(xpd = NA)
  y_end <- sapply(PERCENTILES[low], qr_q, w = ZOOM_W[2])
  text(ZOOM_W[2] + 0.08, y_end, PCT_LABELS[low], adj = 0, cex = 0.75, col = COL_NEW, font = 2)
  par(xpd = FALSE)
}, width = 8.3, height = 4.75, pointsize = PLOT_PT_SLIDE)

# ---- 6ב. הקנס של רגרסיית הקוונטילים, באופן אינטואיטיבי ---------------------------
# לאחוזון 3: מדידה מתחת לעקומה נקנסת ב-0.97 לכל מ"מ, ומעליה ב-0.03 לכל מ"מ.
# לייחוס, החציון: 0.5 לכל מ"מ לשני הצדדים. ציור של הנוסחה, לא של נתונים.
save_plot("06_pinball_loss", function() {
  u <- seq(-3, 3, 0.01)
  loss <- function(u, p) u * (p - (u < 0))
  par(mar = c(4.6, 3.9, 0.6, 0.8), mgp = c(2.4, 0.6, 0))
  plot(NA, xlim = c(-3, 3), ylim = c(0, 3), xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i",
       xlab = heb("המדידה פחות העקומה, במ\"מ"), ylab = heb("הקנס של המדידה"),
       panel.first = abline(v = -3:3, h = 0:3, col = "grey92"))
  axis(1, at = -3:3, cex.axis = AX_CEX)
  axis(2, at = 0:3, las = 1, cex.axis = AX_CEX)
  abline(v = 0, col = "grey40")
  lines(u, loss(u, 0.5), col = COL_TARGET, lwd = 1.8, lty = 2)
  lines(u, loss(u, 0.03), col = COL_NEW, lwd = 3)
  text(-1.45, 2.05, heb("מתחת לעקומה"), col = COL_NEW, font = 2, cex = 0.85, adj = 0)
  text(-1.45, 1.8, heb("0.97 לכל מ\"מ"), col = COL_NEW, cex = 0.85, adj = 0)
  text(2.92, 0.22, heb("מעל העקומה 0.03 לכל מ\"מ"), col = COL_NEW, font = 2, cex = 0.85, adj = 1)
  text(2.9, 1.78, heb("חציון 0.5 לכל צד"), col = COL_TARGET, cex = 0.8, adj = 1)
  # מתחת לציר: איזה צד הוא מתחת לעקומה ואיזה מעליה
  mtext(heb("← מתחת לעקומה"), side = 1, line = 3.4, at = -1.5, cex = 0.75, col = "grey30")
  mtext(heb("מעל העקומה →"), side = 1, line = 3.4, at = 1.5, cex = 0.75, col = "grey30")
  legend("top", bty = "n", cex = 0.8, lty = c(1, 2), lwd = c(3, 1.8), col = c(COL_NEW, COL_TARGET),
         legend = c(heb("אחוזון 3"), heb("חציון, לייחוס")), horiz = TRUE, inset = 0.01)
}, width = 6.2, height = 4.4, pointsize = PLOT_PT_SLIDE)

# ---- 6ג. המועמדים: קנס האחוזונים של כל מועמד, על הריונות מוסתרים ----------------
# הקנס הכולל = ממוצע הקנס של חמשת האחוזונים (כמו penalty_total). זו לא אמת המידה
# שלפיה בחרנו (pinball, החלטה 4), אלא בדיקה בלתי תלויה של אותה בחירה, במדד
# המוכר משבועות 4-6. קו מקווקו: הספליין הנורמלי של שבוע 5, באותה בדיקה.
cand_scores <- all_scores[all_scores$kind == "candidate", ]
cand_summary <- aggregate(cbind(penalty, max_weekly_gap_pp, pinball) ~ candidate + spec + family + coefs,
                          cand_scores, mean)
cand_summary$max_weekly_gap_pp <- tapply(cand_scores$max_weekly_gap_pp, cand_scores$candidate, max)[cand_summary$candidate]
cand_summary$chosen <- cand_summary$candidate == rule$common
cand_summary$preset <- cand_summary$candidate == unique(rule_preset$final)[1]
cand_summary <- cand_summary[order(cand_summary$penalty), ]
w5_penalty_cv <- penalty_total(Q_w5_cv)
save_plot("06_candidates", function() {
  d <- cand_summary[nrow(cand_summary):1, ]        # הטוב ביותר למעלה
  cols <- ifelse(d$chosen, COL_NEW, ifelse(d$family == "poly", COL_ALT_LT, COL_ALT))
  xmax <- 0.11
  shown <- pmin(d$penalty, xmax)
  par(mar = c(3.4, 11.2, 1.6, 3.0), mgp = c(2.2, 0.6, 0))
  y <- barplot(shown, horiz = TRUE, col = cols, border = NA, xlim = c(0, xmax), xaxt = "n",
               space = 0.35, xaxs = "i")
  abline(v = seq(0, 0.10, 0.02), col = "grey92")
  barplot(shown, horiz = TRUE, col = cols, border = NA, add = TRUE, xaxt = "n", space = 0.35)
  axis(1, at = seq(0, 0.10, 0.02), labels = formatC(seq(0, 0.10, 0.02), format = "f", digits = 2), cex.axis = AX_CEX)
  mtext(heb("קנס האחוזונים, ממוצע חמשת האחוזונים. נמוך יותר = טוב יותר"), side = 1, line = 2.2, cex = 0.8)
  ok <- d$penalty <= xmax & !d$chosen
  text(d$penalty[ok], y[ok], formatC(d$penalty[ok], format = "f", digits = 4), pos = 4, cex = 0.72, xpd = NA,
       col = "grey20")
  # המודל שנבחר: הערך בתוך העמודה, כדי שהקו של שבוע 5 לא יחצה אותו
  text(d$penalty[d$chosen] - 0.001, y[d$chosen], formatC(d$penalty[d$chosen], format = "f", digits = 4),
       adj = 1, cex = 0.72, col = "white", font = 2)
  # עמודה שחורגת מהציר: קטועה, והערך כתוב בתוכה
  for (k in which(d$penalty > xmax)) {
    polygon(xmax - c(0.0062, 0.0042, 0.0027, 0.0047), y[k] + c(-0.55, -0.55, 0.55, 0.55), col = "white", border = NA)
    text(xmax - 0.0068, y[k], formatC(d$penalty[k], format = "f", digits = 4), pos = 2, cex = 0.72, col = "grey15")
  }
  par(xpd = NA)
  text(-0.003, y, cand_heb(d$spec), adj = 1, cex = 0.78, font = ifelse(d$chosen, 2, 1),
       col = ifelse(d$chosen, COL_NEW, "grey15"))
  text(xmax + 0.012, y, d$coefs, adj = 0.5, cex = 0.75, col = "grey30")
  text(xmax + 0.012, max(y) + 0.95, heb("מקדמים"), cex = 0.7, col = "grey30")
  par(xpd = FALSE)
  abline(v = w5_penalty_cv, col = COL_ALT, lty = 2, lwd = 1.6)
  par(xpd = NA)
  segments(w5_penalty_cv, max(y) + 0.6, w5_penalty_cv, max(y) + 0.95, col = COL_ALT, lty = 2, lwd = 1.6)
  text(w5_penalty_cv, max(y) + 0.95, heb(paste("שבוע 5 נורמלי", formatC(w5_penalty_cv, format = "f", digits = 4))),
       pos = 4, offset = 0.2, cex = 0.72, col = COL_ALT)
  par(xpd = FALSE)
}, width = 7.5, height = 4.55, pointsize = PLOT_PT_SLIDE)

# ---- 6ד. הכלל שנקבע מראש מול הכלל המתוקן (החלטה 4א) ------------------------------
# קנס האחוזונים בכל אחוזון ובסך הכול, על הריונות מוסתרים: הבחירה של הכלל המקורי
# (23, 31) מול הבחירה של הכלל עם טעות תקן מזווגת (21, 23, 26).
save_plot("06_rule_choice", function() {
  m <- rbind(c(choice$penalty_preset, penalty_compare$penalty_cv[2]),
             c(choice$penalty_final, penalty_compare$penalty_cv[1]))
  colnames(m) <- c(PCT_LABELS, heb("סך הכול"))
  par(mar = c(2.4, 3.9, 2.4, 0.6), mgp = c(2.5, 0.6, 0))
  ymax <- 0.06
  y <- barplot(m, beside = TRUE, col = c(COL_ALT_LT, COL_NEW), border = NA, ylim = c(0, ymax), yaxt = "n",
               names.arg = rep("", ncol(m)), space = c(0, 0.6), yaxs = "i")
  abline(h = seq(0, ymax, 0.01), col = "grey92")
  barplot(m, beside = TRUE, col = c(COL_ALT_LT, COL_NEW), border = NA, add = TRUE, yaxt = "n",
          names.arg = rep("", ncol(m)), space = c(0, 0.6))
  axis(2, at = seq(0, ymax, 0.01), labels = formatC(seq(0, ymax, 0.01), format = "f", digits = 2),
       las = 1, cex.axis = AX_CEX)
  mtext(heb("קנס האחוזונים"), side = 2, line = 2.9, cex = 0.85)
  mtext(colnames(m), side = 1, at = colMeans(y), line = 0.6, cex = AX_CEX,
        font = c(rep(1, 5), 2))
  text(y, m, formatC(m, format = "f", digits = 4), pos = 3, cex = 0.62, offset = 0.25,
       col = rep(c("grey25", COL_NEW), ncol(m)))
  legend("top", horiz = TRUE, bty = "n", fill = c(COL_ALT_LT, COL_NEW), border = NA, cex = 0.8,
         inset = c(0, -0.13), xpd = NA,
         legend = c(heb(paste("הכלל המקורי: ספליין", knots_txt(spec_label(candidates[[rule_preset$common]])))),
                    heb(paste("הכלל המתוקן: ספליין", knots_txt(spec_label(candidates[[rule$common]]))))))
}, width = 6.9, height = 3.0, pointsize = PLOT_PT_SLIDE)

# ---- 6ה. אסימטריה: הזנב התחתון ארוך יותר ------------------------------------------
# משמאל: המרחק מהחציון למטה עד P5, ולמעלה עד P95, בכל שבוע 14-40 (05_asymmetry).
# בשבוע 5 שני המרחקים שווים בהכרח (1.645 סטיות תקן), ולכן יש לו קו אחד.
# מימין: כמה P3 ו-P5 החדשים נמוכים או גבוהים מאלה של שבוע 5 (04_percentiles_by_week).
save_plot("06_asymmetry", function() {
  wk <- asymmetry$week
  w5_half <- w5_q(wk, 0.95) - eval_terms(w5_mean_terms, wk)
  layout(matrix(1:2, 1), widths = c(1, 1))
  par(mar = c(3.6, 3.9, 2.0, 0.8), mgp = c(2.4, 0.6, 0))
  yl <- c(2, 8)
  plot(NA, xlim = c(14, 40), ylim = yl, xaxt = "n", yaxt = "n", xaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("מרחק במ\"מ"),
       panel.first = abline(v = seq(14, 40, 2), h = yl[1]:yl[2], col = "grey92"))
  title(main = heb("המרחק מהחציון: למטה מול למעלה"), font.main = 2, cex.main = 0.9, line = 0.7)
  axis(1, at = seq(14, 40, 2), cex.axis = AX_CEX)
  axis(1, at = 14:40, labels = FALSE, tcl = -0.25)
  axis(2, at = yl[1]:yl[2], las = 1, cex.axis = AX_CEX)
  lines(wk, w5_half, col = COL_ALT, lwd = 1.8, lty = 2)
  lines(wk, asymmetry$upper_mm, col = COL_NEW, lwd = 1.6)
  lines(wk, asymmetry$lower_mm, col = COL_NEW, lwd = 3)
  legend("topleft", bty = "n", cex = 0.75, seg.len = 2, lty = c(1, 1, 2), lwd = c(3, 1.6, 1.8),
         col = c(COL_NEW, COL_NEW, COL_ALT),
         legend = c(heb("למטה: מהחציון עד P5"), heb("למעלה: מהחציון עד P95"), heb("שבוע 5 שווה לשני הצדדים")))
  # --- P3 ו-P5 החדשים פחות אלה של שבוע 5
  par(mar = c(3.6, 3.9, 2.0, 0.8))
  pb <- percentiles_by_week
  yl2 <- c(-1.2, 0.6)
  plot(NA, xlim = c(14, 40), ylim = yl2, xaxt = "n", yaxt = "n", xaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("הפרש במ\"מ"),
       panel.first = abline(v = seq(14, 40, 2), h = seq(yl2[1], yl2[2], 0.2), col = "grey92"))
  title(main = heb("העקומה החדשה פחות שבוע 5"), font.main = 2, cex.main = 0.9, line = 0.7)
  axis(1, at = seq(14, 40, 2), cex.axis = AX_CEX)
  axis(1, at = 14:40, labels = FALSE, tcl = -0.25)
  axis(2, at = seq(yl2[1], yl2[2], 0.2), labels = formatC(seq(yl2[1], yl2[2], 0.2), format = "f", digits = 1),
       las = 1, cex.axis = AX_CEX)
  abline(h = 0, col = COL_ALT, lwd = 1.8, lty = 2)
  lines(pb$week, pb$diff_vs_week5_P5, col = COL_NEW, lwd = 1.6, type = "o", pch = 16, cex = 0.45)
  lines(pb$week, pb$diff_vs_week5_P3, col = COL_NEW, lwd = 3, type = "o", pch = 16, cex = 0.6)
  j <- which.min(pb$diff_vs_week5_P3)
  text(pb$week[j], pb$diff_vs_week5_P3[j], formatC(pb$diff_vs_week5_P3[j], format = "f", digits = 2),
       pos = 1, cex = 0.72, col = COL_NEW, font = 2)
  legend("topleft", bty = "n", cex = 0.75, seg.len = 2, lty = c(1, 1, 2), lwd = c(3, 1.6, 1.8),
         col = c(COL_NEW, COL_NEW, COL_ALT), pch = c(16, 16, NA), pt.cex = c(0.6, 0.45, NA),
         legend = c("P3", "P5", heb("שבוע 5")), horiz = TRUE, x.intersp = 0.6, text.width = c(2.4, 2.4, 3.2))
}, width = 8.0, height = 4.4, pointsize = PLOT_PT_SLIDE)

# ---- 6ו. הקצוות: תחילת הטווח, שבועות 14-17 -----------------------------------------
# העקומה החדשה (מלא) מול שבוע 5 (מקווקו). בשבוע 14 P95 ו-P97.5 החדשים כמעט
# נוגעים, כי מעליהם רק קומץ מדידות (05_edge_data.csv).
EDGE_W <- c(14, 17)
save_plot("06_edges_zoom", function() {
  w <- seq(EDGE_W[1], EDGE_W[2], 0.01)
  keep <- train$pregweek <= EDGE_W[2]
  yl <- c(20, 46)
  par(mar = c(3.6, 3.9, 0.6, 3.2), mgp = c(2.4, 0.6, 0))
  plot(train$pregweek[keep], train$bpd[keep], pch = 16, cex = 0.3, col = alpha_col(COL_BULK, 0.15),
       xlim = EDGE_W, ylim = yl, xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("BPD במ\"מ"),
       panel.first = abline(v = seq(EDGE_W[1], EDGE_W[2], 0.5), h = seq(yl[1], yl[2], 2), col = "grey92"))
  axis(1, at = EDGE_W[1]:EDGE_W[2], cex.axis = AX_CEX)
  axis(1, at = seq(EDGE_W[1], EDGE_W[2], 0.5), labels = FALSE, tcl = -0.25)
  axis(2, at = seq(yl[1], yl[2], 2), las = 1, cex.axis = AX_CEX)
  for (p in PERCENTILES) lines(w, w5_q(w, p), col = COL_ALT, lwd = 1.6, lty = 2)
  for (p in PERCENTILES) lines(w, qr_q(w, p), col = COL_NEW, lwd = 2.2)
  box()
  # המרחק בין P95 ל-P97.5 בשבוע 14, בשני המודלים
  g_new <- qr_q(14, 0.975) - qr_q(14, 0.95)
  g_w5 <- w5_q(14, 0.975) - w5_q(14, 0.95)
  par(xpd = NA)
  text(EDGE_W[2] + 0.04, sapply(PERCENTILES, qr_q, w = EDGE_W[2]), PCT_LABELS, adj = 0, cex = 0.7, col = COL_NEW, font = 2)
  par(xpd = FALSE)
  arrows(14.3, 41.6, 14.03, qr_q(14, 0.975) + 0.4, length = 0.07, col = COL_NEW, lwd = 1.4)
  text(14.33, 43.6, heb(paste("בשבוע 14 המרחק בין P95 ל-P97.5 הוא", formatC(g_new, format = "f", digits = 2), "מ\"מ")),
       adj = 0, cex = 0.75, col = COL_NEW, font = 2)
  text(14.33, 42.2, heb(paste("בשבוע 5 הוא", formatC(g_w5, format = "f", digits = 2), "מ\"מ")),
       adj = 0, cex = 0.75, col = COL_ALT)
  legend("bottomright", bty = "n", cex = 0.75, seg.len = 2, lty = c(1, 2), lwd = c(2.2, 1.6),
         col = c(COL_NEW, COL_ALT), legend = c(heb("רגרסיית קוונטילים"), heb("שבוע 5 נורמלי")))
}, width = 6.9, height = 4.3, pointsize = PLOT_PT_SLIDE)

cat("\nStage 6 done.\n")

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
# ההחלטות (README): 5 (אילו בדיקות), 6 (מול מה: שבוע 5, Hadlock ו-Kurmanavicius,
# ושבוע 6 בקנסות בלבד), 8 (רווחי סמך ב-bootstrap לפי הריון, לא של quantreg),
# 9 ("מתחת" = bpd < עקומה בלבד, עם is_below מסעיף 0ו, כמו בשלבים 2-3).
# פלטים: 07_coverage.csv, 07_coverage_summary.csv, 07_penalty.csv,
#        07_day_in_week.csv, 07_day_in_week_summary.csv, 07_edge_check.csv,
#        07_overfit_check.csv, 07_checks.csv, 07_percentile_coverage.png, ולמצגת (7ח):
#        07_week5_lower_tail.png, 07_overall_trap.png, 07_lower_tail_coverage.png,
#        07_weeks_outside.png, 07_penalty_methods.png

# ---- 7א. ערכי העקומות לכל מדידה, בשתי הערכות -------------------------------------
# fitted = המודל הותאם על כל קובץ האימון, ונבדק על אותן מדידות.
# hidden = כל מדידה נבדקת מול מודל שהותאם בלי ההריון שלה (5 הקבוצות, fold).
#   רגרסיית הקוונטילים מותאמת מחדש בכל סיבוב, עם המבנה שנבחר ובשיטה המדויקת.
#   הספליין הנורמלי של שבוע 5 מותאם מחדש בכל סיבוב (Q_w5_cv, סעיף 2ג).
#   Hadlock ו-Kurmanavicius הם נוסחאות קבועות מהספרות, ולכן זהים בשתי ההערכות.
MODEL_NAMES <- c("quantile regression", "week 5 normal spline", "hadlock", "kurmanavicius")
Q_qr_cv <- sapply(seq_along(PERCENTILES), function(j)
  cv_predict(qr_fitter(final_specs[[j]], method = "br"), PERCENTILES[j]))
Q_eval <- list(
  fitted = setNames(list(q_matrix(qr_q), q_matrix(w5_q), q_matrix(had_q), q_matrix(kur_q)), MODEL_NAMES),
  hidden = setNames(list(Q_qr_cv, Q_w5_cv, q_matrix(had_q), q_matrix(kur_q)), MODEL_NAMES))
flags_eval <- lapply(Q_eval, function(L) lapply(L, below_matrix))

# ---- 7ב. כיסוי לפי שבוע, עם רווחי סמך -------------------------------------------------
# לכל מודל, הערכה, שבוע ואחוזון: אחוז המדידות מתחת לעקומה, ורווח סמך 95% ב-bootstrap
# לפי הריון (boot_cov, סעיף 0ו). כל קריאה ל-boot_cov מתחילה מאותו seed, ולכן כל
# המודלים נבדקים על אותן הגרלות בדיוק, כמו בשבוע 5.
cov_frame <- function(flags, model, evaluation) {
  obs <- cov_rates(flags)
  bt  <- boot_cov(flags)
  lo  <- apply(bt, c(2, 3), quantile, 0.025, names = FALSE)
  hi  <- apply(bt, c(2, 3), quantile, 0.975, names = FALSE)
  data.frame(model = model, evaluation = evaluation,
             week = rep(c("All", WEEKS), length(PERCENTILES)),
             n_scans = rep(c(nrow(train), as.vector(table(train$week))), length(PERCENTILES)),
             percentile = rep(PCT, each = length(WEEKS) + 1),
             observed_pct = 100 * as.vector(obs),
             ci_low_pct = 100 * as.vector(lo), ci_high_pct = 100 * as.vector(hi))
}
t_boot <- system.time(
  coverage <- do.call(rbind, lapply(names(flags_eval), function(ev)
    do.call(rbind, lapply(MODEL_NAMES, function(m) cov_frame(flags_eval[[ev]][[m]], m, ev))))))[["elapsed"]]
coverage$difference_pp <- coverage$observed_pct - coverage$percentile
coverage$nominal_in_ci <- coverage$ci_low_pct <= coverage$percentile & coverage$percentile <= coverage$ci_high_pct
save_table(coverage, "07_coverage")
cat("\nBootstrap for coverage:", round(t_boot), "seconds\n")

# סיכום: לכל מודל, הערכה ואחוזון: האחוז בכלל הנתונים, בכמה מתוך 26 השבועות
# האחוז הנקוב מחוץ לרווח הסמך, והשבוע עם הסטייה הגדולה ביותר. ושורת סך הכול
# (מתוך 130 צירופים של שבוע ואחוזון), המספר שהושווה בשבוע 5.
cov_by_week <- coverage[coverage$week != "All", ]
coverage_summary <- do.call(rbind, lapply(split(cov_by_week, list(cov_by_week$model, cov_by_week$evaluation,
                                                                  cov_by_week$percentile), drop = TRUE), function(d) {
  all_row <- coverage[coverage$model == d$model[1] & coverage$evaluation == d$evaluation[1] &
                        coverage$week == "All" & coverage$percentile == d$percentile[1], ]
  j <- which.max(abs(d$difference_pp))
  data.frame(model = d$model[1], evaluation = d$evaluation[1], percentile = as.character(d$percentile[1]),
             all_observed_pct = all_row$observed_pct, all_ci_low = all_row$ci_low_pct,
             all_ci_high = all_row$ci_high_pct, weeks_outside_ci = sum(!d$nominal_in_ci),
             max_weekly_diff_pp = d$difference_pp[j], max_diff_week = d$week[j])
}))
totals <- aggregate(weeks_outside_ci ~ model + evaluation, coverage_summary, sum)
totals <- data.frame(model = totals$model, evaluation = totals$evaluation, percentile = "total of 130",
                     all_observed_pct = NA, all_ci_low = NA, all_ci_high = NA,
                     weeks_outside_ci = totals$weeks_outside_ci, max_weekly_diff_pp = NA, max_diff_week = NA)
coverage_summary <- rbind(coverage_summary, totals)
coverage_summary <- coverage_summary[order(match(coverage_summary$evaluation, names(Q_eval)),
                                           match(coverage_summary$model, MODEL_NAMES),
                                           suppressWarnings(as.numeric(coverage_summary$percentile))), ]
save_table(coverage_summary, "07_coverage_summary")
cat("\nCoverage summary (weeks where the nominal % is outside the 95% CI, out of 26 per percentile):\n")
print(coverage_summary, digits = 3, row.names = FALSE)

# ---- 7ג. קנס האחוזונים ו-pinball, מול שבועות 5-6 ---------------------------------------
# קנס האחוזונים מההרצאה (לפי שבוע) עם טעות התקן שלו בין 5 הקבוצות, ו-pinball לכל
# אחוזון. השיטות של שבוע 6 (טבלאות לפי שבוע או חלון יומי) נכנסות מהפלטים שלהן,
# בקנס בלבד (החלטה 6).
penalty_tab <- do.call(rbind, lapply(names(Q_eval), function(ev) do.call(rbind, lapply(MODEL_NAMES, function(m) {
  Q <- Q_eval[[ev]][[m]]
  data.frame(model = m, evaluation = ev, penalty = penalty_total(Q), penalty_se = penalty_se(Q),
             t(setNames(penalty_by_pct(Q), paste0("penalty_", PCT_LABELS))),
             t(setNames(sapply(seq_along(PERCENTILES), function(j) pinball(train$bpd, Q[, j], PERCENTILES[j])),
                        paste0("pinball_", PCT_LABELS))))
}))))
w6_rows <- w6_pen[!grepl("week5", w6_pen$method), ]
w6_rows <- data.frame(model = paste0("week 6: ", w6_rows$method),
                      evaluation = ifelse(w6_rows$evaluation == "cv", "hidden", "fitted"),
                      penalty = w6_rows$penalty, penalty_se = w6_rows$penalty_se)
w6_rows[setdiff(names(penalty_tab), names(w6_rows))] <- NA
penalty_tab <- rbind(penalty_tab, w6_rows[, names(penalty_tab)])
penalty_tab <- penalty_tab[order(match(penalty_tab$evaluation, names(Q_eval)), penalty_tab$penalty), ]
save_table(penalty_tab, "07_penalty")
cat("\nPercentile penalty (lower = better):\n")
print(penalty_tab[, c("model", "evaluation", "penalty", "penalty_se", paste0("penalty_", PCT_LABELS))],
      digits = 3, row.names = FALSE)

# ---- 7ד. היום בתוך השבוע, והקצוות ----------------------------------------------------
# שבוע 6 הראה שעקומה שקבועה לכל שבוע מוטה בתוך השבוע: ביום הראשון יותר מדי
# מדידות מתחתיה, וביום האחרון מעט מדי. עקומה לפי גיל מדויק לא אמורה לסבול מזה.
# בודקים על הריונות מוסתרים: אחוז מתחת לעקומה לכל יום בשבוע (0 = היום הראשון.
# יום 280 = יום 7 של שבוע 39, מצורף ליום 6), עם רווחי סמך ב-bootstrap לפי הריון.
# אותו כלי משמש גם לקצוות: חצאי שבוע 14 ושבוע 39 (שלב 5ב העלה חשד בשבוע 14).
# g = קבוצה לכל מדידה (NA = לא נכנסת). מחזיר שיעורים וחזרות bootstrap.
boot_group <- function(flags, g, reps = BOOT_REPS, seed = 2026) {
  keep <- !is.na(g)
  lv <- sort(unique(g[keep])); gi <- match(g[keep], lv)
  rates <- function(wt) rowsum(flags[keep, , drop = FALSE] * wt, gi) / as.vector(rowsum(wt, gi))
  set.seed(seed)
  bt <- array(NA_real_, c(reps, length(lv), ncol(flags)))
  for (b in seq_len(reps)) {
    wt <- tabulate(sample.int(n_preg, n_preg, replace = TRUE), nbins = n_preg)[preg_idx][keep]
    bt[b, , ] <- rates(wt)
  }
  list(levels = lv, n = as.vector(table(gi)), obs = rates(rep(1, sum(keep))), boot = bt)
}
group_frame <- function(res, model) data.frame(
  model = model, group = rep(res$levels, length(PCT)), n_scans = rep(res$n, length(PCT)),
  percentile = rep(PCT, each = length(res$levels)), observed_pct = 100 * as.vector(res$obs),
  ci_low_pct = 100 * as.vector(apply(res$boot, c(2, 3), quantile, 0.025, names = FALSE)),
  ci_high_pct = 100 * as.vector(apply(res$boot, c(2, 3), quantile, 0.975, names = FALSE)))

day_group <- pmin(train$day_in_week, 6)
day_models <- c("quantile regression", "week 5 normal spline", "hadlock")
day_res <- lapply(setNames(day_models, day_models), function(m) boot_group(flags_eval$hidden[[m]], day_group))
day_in_week <- do.call(rbind, lapply(day_models, function(m) group_frame(day_res[[m]], m)))
names(day_in_week)[names(day_in_week) == "group"] <- "day_in_week"
day_in_week$difference_pp <- day_in_week$observed_pct - day_in_week$percentile
save_table(day_in_week, "07_day_in_week")
# סיכום: היום הראשון פחות היום האחרון, ברווח סמך. אם רווח הסמך מכיל 0, אין הטיה ניכרת.
day_summary <- do.call(rbind, lapply(day_models, function(m) {
  r <- day_res[[m]]; first <- 1; last <- length(r$levels)
  d_boot <- 100 * (r$boot[, first, ] - r$boot[, last, ])
  data.frame(model = m, percentile = PCT,
             first_day_pct = 100 * r$obs[first, ], last_day_pct = 100 * r$obs[last, ],
             first_minus_last_pp = 100 * (r$obs[first, ] - r$obs[last, ]),
             ci_low_pp = apply(d_boot, 2, quantile, 0.025, names = FALSE),
             ci_high_pp = apply(d_boot, 2, quantile, 0.975, names = FALSE))
}))
day_summary$zero_in_ci <- day_summary$ci_low_pp <= 0 & 0 <= day_summary$ci_high_pp
save_table(day_summary, "07_day_in_week_summary")
cat("\nDay in week (hidden pregnancies): first day minus last day, pp:\n")
print(day_summary, digits = 3, row.names = FALSE)

# הקצוות: חצי שבוע ראשון ושני של שבוע 14 ושל שבוע 39, על הריונות מוסתרים
edge_group <- ifelse(train$week == 14, ifelse(train$pregweek < 14.5, "14.0-14.5", "14.5-15.0"),
                     ifelse(train$week == 39, ifelse(train$pregweek < 39.5, "39.0-39.5", "39.5-40.0"), NA))
edge_check <- do.call(rbind, lapply(day_models, function(m)
  group_frame(boot_group(flags_eval$hidden[[m]], edge_group), m)))
names(edge_check)[names(edge_check) == "group"] <- "age_range"
edge_check$difference_pp <- edge_check$observed_pct - edge_check$percentile
edge_check$nominal_in_ci <- edge_check$ci_low_pct <= edge_check$percentile & edge_check$percentile <= edge_check$ci_high_pct
save_table(edge_check, "07_edge_check")
cat("\nEdges (hidden pregnancies), % below each curve:\n")
print(edge_check[edge_check$model == "quantile regression", ], digits = 3, row.names = FALSE)

# ---- 7ה. התאמת יתר -----------------------------------------------------------------------
# אם המודל לומד רעש, הוא נראה טוב יותר על הנתונים שעליהם הותאם מאשר על הריונות
# מוסתרים. משווים את הקנס ואת מספר השבועות מחוץ לרווח הסמך בשתי ההערכות.
overfit_check <- do.call(rbind, lapply(MODEL_NAMES[1:2], function(m) {
  pen <- function(ev) penalty_tab$penalty[penalty_tab$model == m & penalty_tab$evaluation == ev]
  out <- function(ev) totals$weeks_outside_ci[totals$model == m & totals$evaluation == ev]
  data.frame(model = m, penalty_fitted = pen("fitted"), penalty_hidden = pen("hidden"),
             penalty_increase_pct = 100 * (pen("hidden") / pen("fitted") - 1),
             weeks_outside_fitted = out("fitted"), weeks_outside_hidden = out("hidden"))
}))
save_table(overfit_check, "07_overfit_check")
cat("\nOverfitting check:\n")
print(overfit_check, digits = 3, row.names = FALSE)

# ---- 7ו. בדיקות שהקוד נכון -----------------------------------------------------------------
# (1) הכיסוי של שבוע 5 ושל Hadlock על הנתונים שעליהם הותאמו משחזר בדיוק את מה ששבוע
#     5 שמר (07_coverage_summary.csv שם): אותם שיעורים ואותו מספר שבועות מחוץ לרווח.
#     בודק את below_matrix, cov_rates ו-boot_cov יחד.
# (2) הספליין הנורמלי של שבוע 5 על הריונות מוסתרים: אותו קנס כמו בשבוע 6.
# (3) רגרסיית הקוונטילים על הריונות מוסתרים: אותו קנס כמו בשלבים 2-3 (שם ב-"fn").
w5_cov_saved <- read.csv(file.path(WEEK5_DIR, "07_coverage_summary.csv"))
cmp_w5 <- function(our_model, their_model) {
  ours <- coverage_summary[coverage_summary$model == our_model & coverage_summary$evaluation == "fitted" &
                             coverage_summary$percentile != "total of 130", ]
  theirs <- w5_cov_saved[w5_cov_saved$model == their_model, ]
  c(rate = max(abs(ours$all_observed_pct - theirs$all_observed_pct)),
    weeks = sum(ours$weeks_outside_ci != theirs$weeks_outside_ci))
}
chk_w5 <- cmp_w5("week 5 normal spline", "spline")
chk_had <- cmp_w5("hadlock", "hadlock")
qr_cv_stage3 <- penalty_compare$penalty_cv[penalty_compare$method == "chosen (paired SE)"]
checks7 <- data.frame(check = c(
    "week 5 spline, fitted: overall % below = week 5 output (max diff, pp)",
    "week 5 spline, fitted: weeks outside CI = week 5 output (percentiles that differ)",
    "Hadlock: overall % below = week 5 output (max diff, pp)",
    "Hadlock: weeks outside CI = week 5 output (percentiles that differ)",
    "week 5 spline, hidden: penalty = week 6 output",
    "quantile regression, hidden: penalty (br) = stage 3 (fn)"),
  value = c(chk_w5[["rate"]], chk_w5[["weeks"]], chk_had[["rate"]], chk_had[["weeks"]],
            abs(penalty_tab$penalty[penalty_tab$model == "week 5 normal spline" & penalty_tab$evaluation == "hidden"] - w5_cv_saved),
            abs(penalty_tab$penalty[penalty_tab$model == "quantile regression" & penalty_tab$evaluation == "hidden"] - qr_cv_stage3)),
  tolerance = c(1e-9, 0, 1e-9, 0, 1e-9, 1e-9))
checks7$passed <- checks7$value <= checks7$tolerance
save_table(checks7, "07_checks")
cat("\nStage 7 checks:\n")
print(checks7, digits = 3, row.names = FALSE)

# ---- 7ז. גרף: אחוז מתחת לכל עקומה, לפי שבוע, על הריונות מוסתרים ---------------------------
# כמו 07_percentile_coverage של שבוע 5, אבל על הריונות מוסתרים (המדד הראשי).
# המודל החדש עם רווחי סמך, שבוע 5 ו-Hadlock בלי, כדי שהגרף יהיה קריא.
# Kurmanavicius בטבלאות בלבד (החלטה 6): הערכים שלו רחוקים כל כך שהציר היה נמתח.
save_plot("07_percentile_coverage", function() {
  op <- par(mfrow = c(2, 3), mar = c(4.2, 4.4, 2.6, 0.8), mgp = c(2.6, 0.7, 0))
  on.exit(par(op))
  plot_models <- c("hadlock", "week 5 normal spline", "quantile regression")
  cols <- c("quantile regression" = COL_NEW, "week 5 normal spline" = COL_ALT, hadlock = COL_OLD)
  ltys <- c("quantile regression" = 1, "week 5 normal spline" = 2, hadlock = 1)
  lwds <- c("quantile regression" = 2.5, "week 5 normal spline" = 1.8, hadlock = 1.8)
  for (p in PCT) {
    d <- cov_by_week[cov_by_week$evaluation == "hidden" & cov_by_week$percentile == p &
                       cov_by_week$model %in% plot_models, ]
    d$wk <- as.numeric(d$week)
    s <- d[d$model == "quantile regression", ]
    span <- range(c(d$observed_pct, s$ci_low_pct, s$ci_high_pct, p))
    plot(NA, xlim = c(14, 39), ylim = span + c(-0.3, 0.3), xaxt = "n", las = 1,
         xlab = heb("שבוע הריון"), ylab = heb("אחוז מתחת לעקומה"), main = heb(paste("אחוזון", p)))
    week_axis()
    abline(h = p, col = "grey40", lty = 2)
    arrows(s$wk, s$ci_low_pct, s$wk, s$ci_high_pct, angle = 90, code = 3, length = 0.02,
           col = alpha_col(COL_NEW, 0.6))
    for (m in plot_models) {
      z <- d[d$model == m, ]
      lines(z$wk, z$observed_pct, col = cols[m], lty = ltys[m], lwd = lwds[m], type = "o", pch = 16, cex = 0.5)
    }
  }
  plot.new()
  legend("center", bty = "n", lty = c(1, 2, 1, 2), lwd = c(2.5, 1.8, 1.8, 1),
         col = c(COL_NEW, COL_ALT, COL_OLD, "grey40"), pch = c(16, 16, 16, NA),
         legend = c(heb("רגרסיית קוונטילים"), heb("שבוע 5 נורמלי"), "Hadlock", heb("האחוז הנקוב")))
  text(0.5, 0.08, heb("קווים אנכיים: רווח סמך 95%"), cex = 0.85, col = "grey30")
}, width = 13, height = 8, pointsize = PLOT_PT_SLIDE)

# ---- 7ח. גרפים למצגת: כיסוי, מספר השבועות החריגים, והקנס -----------------------------
# כמו בסעיף 6: כל גרף בגודל שבו הוא נכנס לשקף, עם PLOT_PT_SLIDE. הכול על הריונות
# מוסתרים (המדד הראשי). P3 מוצג באותו ציר בשקף הבעיה ובשקף הפתרון, כדי שאפשר
# יהיה להשוות בעין.
hid <- cov_by_week[cov_by_week$evaluation == "hidden", ]
hid$wk <- as.numeric(hid$week)
cov_of <- function(m, p) hid[hid$model == m & hid$percentile == p, ]
# ציר y משותף ל-P3 בשני השקפים: כל הערכים ורווחי הסמך של שני המודלים, וגם 3
p3_span <- range(c(cov_of("week 5 normal spline", 3)[, c("observed_pct", "ci_low_pct", "ci_high_pct")],
                   cov_of("quantile regression", 3)[, c("observed_pct", "ci_low_pct", "ci_high_pct")], 3))
P3_YLIM <- c(floor(p3_span[1]) - 1, ceiling(p3_span[2]))     # מקום למקרא בתחתית

# פאנל כיסוי אחד: אחוז מתחת לעקומה לפי שבוע. main = המודל עם רווחי סמך.
# second = מודל להשוואה, קו מקווקו בלי רווחי סמך (או NULL).
# שבוע שבו האחוז הנקוב מחוץ לרווח הסמך של main מסומן בנקודה מלאה, ושאר השבועות
# בנקודה ריקה, כך שרואים בעין את "השבועות החריגים".
coverage_panel <- function(main, p, col_main, second = NULL, ylim = NULL, title = NULL) {
  d <- cov_of(main, p)
  span <- if (is.null(ylim)) {
    r <- range(c(d$ci_low_pct, d$ci_high_pct, p, if (!is.null(second)) cov_of(second, p)$observed_pct))
    c(floor(r[1]) - 1, ceiling(r[2]))                       # מקום למקרא בתחתית
  } else ylim
  plot(NA, xlim = c(13.5, 39.5), ylim = span, xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("אחוז מתחת לעקומה"),
       panel.first = abline(v = seq(14, 38, 2), h = span[1]:span[2], col = "grey92"))
  if (!is.null(title)) title(main = title, font.main = 2, cex.main = 0.9, line = 0.6)
  axis(1, at = seq(14, 38, 2), cex.axis = AX_CEX)
  axis(1, at = 14:39, labels = FALSE, tcl = -0.25)
  axis(2, at = span[1]:span[2], las = 1, cex.axis = AX_CEX)
  abline(h = p, col = COL_TARGET, lty = 2, lwd = 1.6)
  if (!is.null(second)) {
    z <- cov_of(second, p)
    lines(z$wk, z$observed_pct, col = COL_ALT, lwd = 1.6, lty = 2, type = "o", pch = 16, cex = 0.45)
  }
  arrows(d$wk, d$ci_low_pct, d$wk, d$ci_high_pct, angle = 90, code = 3, length = 0.025,
         col = alpha_col(col_main, 0.55), lwd = 1.1)
  lines(d$wk, d$observed_pct, col = col_main, lwd = 2.2)
  points(d$wk, d$observed_pct, pch = 21, cex = 0.85, lwd = 1.4, col = col_main,
         bg = ifelse(d$nominal_in_ci, "white", col_main))
  invisible(sum(!d$nominal_in_ci))
}

# שקף 2: הבעיה של שבוע 5, P3
save_plot("07_week5_lower_tail", function() {
  par(mar = c(3.6, 3.9, 0.6, 0.8), mgp = c(2.4, 0.6, 0))
  n_out <- coverage_panel("week 5 normal spline", 3, COL_ALT, ylim = P3_YLIM)
  legend("bottomleft", bty = "n", cex = 0.75, pch = c(21, 21, NA), pt.bg = c(COL_ALT, "white", NA),
         col = c(COL_ALT, COL_ALT, COL_TARGET), lty = c(NA, NA, 2), lwd = c(1.4, 1.4, 1.6), pt.cex = 0.85,
         y.intersp = 0.95, inset = c(0.01, 0),
         legend = c(heb(paste(n_out, "שבועות שבהם 3% מחוץ לרווח הסמך")), heb("3% בתוך רווח הסמך"),
                    heb("היעד 3%")))
}, width = 6.95, height = 3.55, pointsize = PLOT_PT_SLIDE)

# שקף 4: מלכודת הבדיקה הכוללת. P10, פולינום מדרגה 3 (מבט ראשון, שלב 1) מול
# הספליין שנבחר. שניהם רגרסיית קוונטילים על הריונות מוסתרים, ב-"br".
p10_by_week <- data.frame(
  week = WEEKS,
  poly3 = 100 * as.vector(tapply(is_below(train$bpd, Q_look_cv[, 3]), train$week, mean)),
  chosen = 100 * as.vector(tapply(is_below(train$bpd, Q_qr_cv[, 3]), train$week, mean)))
p10_overall <- c(poly3 = 100 * mean(is_below(train$bpd, Q_look_cv[, 3])),
                 chosen = 100 * mean(is_below(train$bpd, Q_qr_cv[, 3])))
save_plot("07_overall_trap", function() {
  par(mar = c(3.6, 3.9, 0.6, 0.8), mgp = c(2.4, 0.6, 0))
  yl <- c(4, 20)
  plot(NA, xlim = c(13.5, 39.5), ylim = yl, xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i",
       xlab = heb("שבוע הריון"), ylab = heb("אחוז מתחת ל-P10"),
       panel.first = abline(v = seq(14, 38, 2), h = seq(yl[1], yl[2], 2), col = "grey92"))
  axis(1, at = seq(14, 38, 2), cex.axis = AX_CEX)
  axis(1, at = 14:39, labels = FALSE, tcl = -0.25)
  axis(2, at = seq(yl[1], yl[2], 2), las = 1, cex.axis = AX_CEX)
  abline(h = 10, col = COL_TARGET, lty = 2, lwd = 1.6)
  lines(p10_by_week$week, p10_by_week$poly3, col = COL_ALT, lwd = 2, type = "o", pch = 16, cex = 0.6)
  lines(p10_by_week$week, p10_by_week$chosen, col = COL_NEW, lwd = 2.4, type = "o", pch = 16, cex = 0.6)
  # הערכים הקיצוניים של הפולינום
  for (j in c(which.max(p10_by_week$poly3), which.min(p10_by_week$poly3))) {
    up <- p10_by_week$poly3[j] > 10
    text(p10_by_week$week[j], p10_by_week$poly3[j],
         heb(paste0(formatC(p10_by_week$poly3[j], format = "f", digits = 2), "% בשבוע ", p10_by_week$week[j])),
         pos = if (up) 3 else 1, cex = 0.75, col = COL_ALT, font = 2)
  }
  legend("topright", bty = "n", cex = 0.75, lty = c(1, 1, 2), lwd = c(2.4, 2, 1.6), pch = c(16, 16, NA),
         pt.cex = 0.6, col = c(COL_NEW, COL_ALT, COL_TARGET),
         legend = c(heb(paste("ספליין", knots_txt(spec_label(final_specs[[1]])))), heb("פולינום מדרגה 3"), heb("היעד 10%")))
}, width = 7.4, height = 4.15, pointsize = PLOT_PT_SLIDE)

# שקף 9: הפתרון. P3 ו-P5, רגרסיית הקוונטילים עם רווחי סמך, מול שבוע 5
save_plot("07_lower_tail_coverage", function() {
  par(mfrow = c(1, 2), mar = c(3.6, 3.9, 2.0, 0.6), mgp = c(2.4, 0.6, 0))
  n3 <- coverage_panel("quantile regression", 3, COL_NEW, "week 5 normal spline", ylim = P3_YLIM, title = heb("אחוזון 3"))
  n5 <- coverage_panel("quantile regression", 5, COL_NEW, "week 5 normal spline", title = heb("אחוזון 5"))
  legend("bottomright", bty = "n", cex = 0.72, lty = c(1, 2, 2), lwd = c(2.2, 1.6, 1.6), pch = c(21, 16, NA),
         y.intersp = 0.95,
         pt.bg = "white", pt.cex = c(0.85, 0.45, NA), col = c(COL_NEW, COL_ALT, COL_TARGET),
         legend = c(heb("רגרסיית קוונטילים"), heb("שבוע 5 נורמלי"), heb("היעד")))
}, width = 8.2, height = 4.3, pointsize = PLOT_PT_SLIDE)

# שקף 10, משמאל: בכמה מתוך 26 השבועות האחוז הנקוב מחוץ לרווח הסמך, לכל אחוזון
out_models <- c("quantile regression", "week 5 normal spline", "hadlock")
out_mat <- t(sapply(out_models, function(m) sapply(PCT, function(p)
  coverage_summary$weeks_outside_ci[coverage_summary$model == m & coverage_summary$evaluation == "hidden" &
                                      coverage_summary$percentile == as.character(p)])))
out_tot <- rowSums(out_mat)
save_plot("07_weeks_outside", function() {
  par(mar = c(2.4, 3.9, 0.6, 0.6), mgp = c(2.4, 0.6, 0))
  cols <- c(COL_NEW, COL_ALT, COL_OLD)
  y <- barplot(out_mat, beside = TRUE, col = cols, border = NA, ylim = c(0, 37), yaxt = "n",
               names.arg = rep("", length(PCT)), space = c(0, 0.7), yaxs = "i")
  abline(h = seq(0, 26, 2), col = "grey92")
  barplot(out_mat, beside = TRUE, col = cols, border = NA, add = TRUE, yaxt = "n",
          names.arg = rep("", length(PCT)), space = c(0, 0.7))
  axis(2, at = seq(0, 26, 2), labels = FALSE, tcl = -0.25)
  axis(2, at = seq(0, 24, 4), las = 1, cex.axis = AX_CEX)
  mtext(heb("שבועות מתוך 26"), side = 2, line = 2.5, cex = 0.85)
  mtext(PCT_LABELS, side = 1, at = colMeans(y), line = 0.6, cex = AX_CEX)
  text(y, out_mat, out_mat, pos = 3, cex = 0.72, offset = 0.2, col = rep(c(COL_NEW, COL_ALT, COL_OLD), length(PCT)))
  # במודל מושלם: 5% מהשבועות במקרה, כלומר כ-1.3 מתוך 26
  abline(h = 0.05 * 26, col = COL_TARGET, lty = 2, lwd = 1.4)
  legend("topright", bty = "n", cex = 0.72, fill = c(cols, NA), border = NA, lty = c(NA, NA, NA, 2),
         col = c(NA, NA, NA, COL_TARGET), lwd = c(NA, NA, NA, 1.4), y.intersp = 0.95,
         legend = c(heb(paste("רגרסיית קוונטילים: סך הכול", out_tot[1], "מתוך 130")),
                    heb(paste("שבוע 5 נורמלי:", out_tot[2])), paste0("Hadlock: ", out_tot[3]),
                    heb("צפוי במקרה במודל מושלם: 1.3")))
}, width = 6.0, height = 3.9, pointsize = PLOT_PT_SLIDE)

# שקף 10, מימין: קנס האחוזונים של כל השיטות בקורס, על הריונות מוסתרים, עם טעות
# תקן. Hadlock רחוק כל כך שהעמודה שלו קטועה (הערך כתוב לידה). Kurmanavicius
# (0.89) לא נכנס לגרף, רק לכיתוב בשקף.
pen_hid <- penalty_tab[penalty_tab$evaluation == "hidden" & penalty_tab$model != "kurmanavicius", ]
pen_names <- c("quantile regression" = "רגרסיית קוונטילים", "week 5 normal spline" = "ספליין נורמלי, שבוע 5",
               "hadlock" = "Hadlock", "week 6: day_normal" = "חלון יומי נורמלי, שבוע 6",
               "week 6: week_normal" = "שבועי נורמלי, שבוע 6", "week 6: day_empirical" = "חלון יומי אמפירי, שבוע 6",
               "week 6: week_empirical" = "שבועי אמפירי, שבוע 6")
stopifnot(all(pen_hid$model %in% names(pen_names)))
save_plot("07_penalty_methods", function() {
  d <- pen_hid[order(-pen_hid$penalty), ]          # הטוב ביותר למעלה
  cols <- ifelse(d$model == "quantile regression", COL_NEW,
                 ifelse(d$model == "hadlock", COL_OLD, ifelse(d$model == "week 5 normal spline", COL_ALT, COL_ALT_LT)))
  xmax <- 0.07
  shown <- pmin(d$penalty, xmax)
  par(mar = c(3.4, 10.2, 0.6, 3.4), mgp = c(2.2, 0.6, 0))
  y <- barplot(shown, horiz = TRUE, col = cols, border = NA, xlim = c(0, xmax), xaxt = "n", space = 0.45, xaxs = "i")
  abline(v = seq(0, xmax, 0.01), col = "grey92")
  barplot(shown, horiz = TRUE, col = cols, border = NA, add = TRUE, xaxt = "n", space = 0.45)
  axis(1, at = seq(0, xmax, 0.01), labels = formatC(seq(0, xmax, 0.01), format = "f", digits = 2), cex.axis = AX_CEX)
  mtext(heb("קנס האחוזונים. נמוך יותר = טוב יותר"), side = 1, line = 2.2, cex = 0.8)
  ok <- d$penalty <= xmax
  segments(d$penalty[ok] - d$penalty_se[ok], y[ok], d$penalty[ok] + d$penalty_se[ok], y[ok], col = "grey15", lwd = 1.2)
  text(d$penalty[ok] + d$penalty_se[ok], y[ok], formatC(d$penalty[ok], format = "f", digits = 4), pos = 4, cex = 0.72, xpd = NA,
       col = ifelse(d$model[ok] == "quantile regression", COL_NEW, "grey20"),
       font = ifelse(d$model[ok] == "quantile regression", 2, 1))
  # עמודה קטועה: סימן שבירה וערך
  if (any(!ok)) {
    yb <- y[!ok]
    for (k in seq_along(yb)) {
      polygon(xmax - c(0.0042, 0.0028, 0.0018, 0.0032), yb[k] + c(-0.6, -0.6, 0.6, 0.6), col = "white", border = NA)
      text(xmax - 0.0045, yb[k], formatC(d$penalty[!ok][k], format = "f", digits = 4), pos = 2, cex = 0.72,
           col = "white", font = 2)
    }
  }
  par(xpd = NA)
  text(-0.0015, y, sapply(d$model, function(m) heb(pen_names[[m]])), adj = 1, cex = 0.75,
       font = ifelse(d$model == "quantile regression", 2, 1),
       col = ifelse(d$model == "quantile regression", COL_NEW, "grey15"))
  par(xpd = FALSE)
}, width = 6.0, height = 3.9, pointsize = PLOT_PT_SLIDE)

cat("\nStage 7 done.\n")

## ======================== 8. סיכום ===========================================
# מטרה: תשובה לשאלת השבוע: האם התאמה ישירה לאחוזונים טובה יותר מהשיטה
# הנורמלית של שבוע 5, והאם השיפור שווה את המחיר (5 נוסחאות במקום 2, חציות).
# טבלה אחת: שורה לכל מודל, כל המדדים על הריונות מוסתרים (חוץ ממבנה המודל).
# כל ערך נלקח מטבלה שכבר נשמרה בסעיף 7, כך שאין כאן חישוב חדש.
# פלט: 08_summary.csv
summary_models <- c("quantile regression", "week 5 normal spline", "hadlock", "kurmanavicius")
cs_h <- coverage_summary[coverage_summary$evaluation == "hidden", ]
get_cs <- function(m, p, col) cs_h[[col]][cs_h$model == m & cs_h$percentile == as.character(p)]
summary_tab <- data.frame(
  model = summary_models,
  # כמה נוסחאות וכמה מקדמים צריך כדי לחשב את 5 העקומות. במודלים הנורמליים: נוסחה
  # לתוחלת ונוסחה לסטיית התקן (ב-Hadlock סטיית התקן קבועה, 3 מ"מ = מקדם אחד)
  formulas = c(length(PERCENTILES), 2, 2, 2),
  coefs = c(sum(sapply(final_fits, function(f) nrow(f$terms))), nrow(w5_mean_terms) + nrow(w5_sd_terms), 4, 5),
  below_P3_pct = sapply(summary_models, get_cs, 3, "all_observed_pct"),
  below_P5_pct = sapply(summary_models, get_cs, 5, "all_observed_pct"),
  below_P95_pct = sapply(summary_models, get_cs, 95, "all_observed_pct"),
  weeks_outside_P3 = sapply(summary_models, get_cs, 3, "weeks_outside_ci"),
  weeks_outside_of_130 = sapply(summary_models, get_cs, "total of 130", "weeks_outside_ci"),
  max_weekly_error_pp = sapply(summary_models, function(m)
    max(abs(cov_by_week$difference_pp[cov_by_week$model == m & cov_by_week$evaluation == "hidden"]))),
  penalty_hidden = sapply(summary_models, function(m)
    penalty_tab$penalty[penalty_tab$model == m & penalty_tab$evaluation == "hidden"]),
  penalty_se = sapply(summary_models, function(m)
    penalty_tab$penalty_se[penalty_tab$model == m & penalty_tab$evaluation == "hidden"]),
  # הטיה בתוך השבוע: ההפרש הגדול ביותר בין היום הראשון לאחרון (Kurmanavicius לא נבדק)
  max_day_bias_pp = sapply(summary_models, function(m)
    if (m %in% day_summary$model) max(abs(day_summary$first_minus_last_pp[day_summary$model == m])) else NA),
  # חציות: בשבוע 5, ב-Hadlock וב-Kurmanavicius הסדר מובטח (תוחלת + z כפול סטיית תקן חיובית)
  crossings_14_40 = c(sum(sanity_checks$n_violations[grepl("^gap", sanity_checks$check)]), 0, 0, 0),
  row.names = NULL)
save_table(summary_tab, "08_summary")
cat("\nSummary (hidden pregnancies):\n")
print(summary_tab, digits = 3, row.names = FALSE)

cat("\nStage 8 done.\n")
