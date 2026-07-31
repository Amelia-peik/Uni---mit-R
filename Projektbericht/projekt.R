# ============================================================
# Projektbericht "Datenauswertung mit R"
# Datensatz: kundenbefragung.2019.2020.xlsx (Empfehlungsbund)
# Variablen: mprob, bdaue, kb, useebc
# ============================================================

library(readxl)
library(mosaic)
library(car)
set.seed(2026)

# ---- 1  Daten einlesen -------------------------------------
roh <- as.data.frame(read_excel("kundenbefragung.2019.2020.xlsx",
                                sheet = "daten"))
dim(roh)

# ---- 2  Selektion der vier Variablen -----------------------
dat <- roh[, c("mprob", "bdaue", "kb", "useebc")]
str(dat)
colSums(is.na(dat))

# ---- 3  Unplausible (nicht ganzzahlige) Likert-Werte -------
ersatz <- which(dat$bdaue != round(dat$bdaue))
length(ersatz)
unique(dat$bdaue[ersatz])
table(kb = dat$kb[ersatz])

# ---- 4  Bereinigung und Kodierung --------------------------
dat$bdaue[ersatz] <- NA
dat <- na.omit(dat)
dat$kb     <- factor(dat$kb, levels = c(0, 1),
                     labels = c("weder/noch", "ja"))
dat$useebc <- factor(dat$useebc, levels = c("false", "true"),
                     labels = c("nein", "ja"))
nrow(dat)

# ---- 5  Deskriptive Statistik ------------------------------
favstats(~ mprob, data = dat)
favstats(~ bdaue, data = dat)
table(mprob = dat$mprob)
table(bdaue = dat$bdaue)
table(kb = dat$kb)
table(useebc = dat$useebc)
cor(dat$mprob, dat$bdaue, method = "spearman")

# ---- 6  Voraussetzungspruefung -----------------------------
shapiro.test(dat$mprob)
shapiro.test(dat$bdaue)

# ---- 7  H1: mprob und bdaue (Zusammenhang) -----------------
cor.test(~ mprob + bdaue, data = dat, method = "pearson",
         alternative = "greater")
cor.test(~ mprob + bdaue, data = dat, method = "spearman",
         alternative = "greater", exact = FALSE)
rho.beob <- cor(mprob ~ bdaue, data = dat, method = "spearman")
vert1 <- do(10000) * cor(mprob ~ shuffle(bdaue), data = dat,
                         method = "spearman")
prop(~ (cor >= rho.beob), data = vert1)

# ---- 8  H2: mprob nach kb ----------------------------------
favstats(mprob ~ kb, data = dat)
leveneTest(mprob ~ kb, data = dat)
t.test(mprob ~ kb, data = dat, alternative = "less")
wilcox.test(mprob ~ kb, data = dat, alternative = "less", exact = FALSE)
d2 <- diffmean(mprob ~ kb, data = dat)
vert2 <- do(10000) * diffmean(mprob ~ shuffle(kb), data = dat)
prop(~ (diffmean >= d2), data = vert2)

# ---- 9  H3: bdaue nach kb ----------------------------------
favstats(bdaue ~ kb, data = dat)
leveneTest(bdaue ~ kb, data = dat)
t.test(bdaue ~ kb, data = dat, alternative = "less")
wilcox.test(bdaue ~ kb, data = dat, alternative = "less", exact = FALSE)
d3 <- diffmean(bdaue ~ kb, data = dat)
vert3 <- do(10000) * diffmean(bdaue ~ shuffle(kb), data = dat)
prop(~ (diffmean >= d3), data = vert3)

# ---- 10 H4: mprob nach useebc ------------------------------
favstats(mprob ~ useebc, data = dat)
t.test(mprob ~ useebc, data = dat, alternative = "less")
wilcox.test(mprob ~ useebc, data = dat, alternative = "less", exact = FALSE)
d4 <- diffmean(mprob ~ useebc, data = dat)
vert4 <- do(10000) * diffmean(mprob ~ shuffle(useebc), data = dat)
prop(~ (diffmean >= d4), data = vert4)

# ---- 11 H5: bdaue nach useebc ------------------------------
favstats(bdaue ~ useebc, data = dat)
t.test(bdaue ~ useebc, data = dat)
wilcox.test(bdaue ~ useebc, data = dat, exact = FALSE)
d5 <- diffmean(bdaue ~ useebc, data = dat)
vert5 <- do(10000) * diffmean(bdaue ~ shuffle(useebc), data = dat)
prop(~ (abs(diffmean) >= abs(d5)), data = vert5)

# ---- 12 H6: kb und useebc ----------------------------------
tab <- table(dat$kb, dat$useebc)
tab
chisq.test(tab)$expected
fisher.test(tab, alternative = "greater")

# ---- 13 Modellbildung: logistische Regression --------------
m1 <- glm(kb ~ mprob + bdaue + useebc, data = dat, family = binomial)
summary(m1)
vif(m1)
m2 <- step(m1, direction = "backward")
summary(m2)
exp(cbind(OR = coef(m2), confint(m2)))

# ---- 14 Modellguete ----------------------------------------
m0 <- glm(kb ~ 1, data = dat, family = binomial)
1 - as.numeric(logLik(m1)) / as.numeric(logLik(m0))   # McFadden Vollmodell
1 - as.numeric(logLik(m2)) / as.numeric(logLik(m0))   # McFadden reduziert
AIC(m0, m1, m2)
anova(m0, m2, test = "Chisq")
pred <- factor(ifelse(fitted(m2) > 0.5, "ja", "weder/noch"),
               levels = c("weder/noch", "ja"))
table(Vorhersage = pred, Beobachtet = dat$kb)
