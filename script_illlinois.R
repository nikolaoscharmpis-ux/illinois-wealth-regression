# ==============================================================================
# ΟΛΟΚΛΗΡΩΜΕΝΟΣ ΚΩΔΙΚΑΣ ΣΤΑΤΙΣΤΙΚΗΣ ΑΝΑΛΥΣΗΣ 
# ==============================================================================

# 1.ΦΟΡΤΩΣΗ ΒΙΒΛΙΟΘΗΚΩΝ & ΔΕΔΟΜΕΝΩΝ
library(haven)    # Για φόρτωση αρχείων .sav
library(nortest)  # Για lillie.test
library(car)      # Για leveneTest και vif
library(sjPlot)   # Για tab_model (όμορφοι πίνακες)
 library(e1071) # Για Skewness/Kurtosis

#Φόρτωση δεδομένων (Έλεγχος για ένα ή δύο 'l' στο όνομα του αρχείου)
data <- read_sav("05_ilinois_state_lfs.sav")

#Μετατροπή κατηγορικών μεταβλητών σε factors
data$marital <- as_factor(data$marital)
data$sex     <- as_factor(data$sex)
data$health  <- as_factor(data$health)
data$zodiac  <- as_factor(data$zodiac)

# Αφαίρεση γραμμών με NA και εκκαθάριση κενών επιπέδων (levels)
data_clean <- droplevels(na.omit(data))


# ------------------------------------------------------------------------------
# 2. ΠΕΡΙΓΡΑΦΙΚΗ ΑΝΑΛΥΣΗ (ΚΕΦΑΛΑΙΟ 2)
# ------------------------------------------------------------------------------
# 2.1 Περιγραφικά μέτρα ποσοτικών μεταβλητών
summary(data_clean[, c("age", "educ", "wealth")])
sapply(data_clean[, c("age", "educ", "wealth")], sd)

#Υπολογισμός Ασυμμετρίας (Skewness) και Κύρτωσης (Kurtosis) για το Wealth
wealth_skew <- skewness(data_clean$wealth, type = 2)
wealth_kurt <- kurtosis(data_clean$wealth, type = 2)
cat("Wealth Skewness:", wealth_skew, "\nWealth Kurtosis:", wealth_kurt, "\n")

#Ιστόγραμμα Κατανομής Δείκτη Πλούτου (Σχήμα 1)
hist(data_clean$wealth,
     main = "Κατανομή Δείκτη Πλούτου",
     xlab = "Wealth",
     ylab = "Συχνότητα",
     col = "steelblue",
     breaks = 15)

#2.2 Συχνότητες κατηγορικών μεταβλητών (n και %)
cat("--- ΣΥΧΝΟΤΗΤΕΣ ΦΥΛΟΥ ---\n")
print(table(data_clean$sex))
print(prop.table(table(data_clean$sex)) * 100)

cat("--- ΣΥΧΝΟΤΗΤΕΣ ΟΙΚΟΓΕΝΕΙΑΚΗΣ ΚΑΤΑΣΤΑΣΗΣ ---\n")
print(table(data_clean$marital))
print(prop.table(table(data_clean$marital)) * 100)

cat("--- ΣΥΧΝΟΤΗΤΕΣ ΥΓΕΙΑΣ ---\n")
print(table(data_clean$health))
print(prop.table(table(data_clean$health)) * 100)

cat("--- ΣΥΧΝΟΤΗΤΕΣ ΖΩΔΙΩΝ ---\n")
print(table(data_clean$zodiac))
print(prop.table(table(data_clean$zodiac)) * 100)


# ------------------------------------------------------------------------------
# 3. ΕΠΑΓΩΓΙΚΗ ΣΤΑΤΙΣΤΙΚΗ - ΔΙΜΕΤΑΒΛΗΤΕΣ ΣΧΕΣΕΙΣ (ΚΕΦΑΛΑΙΟ 3)
# ------------------------------------------------------------------------------
#3.1 Έλεγχοι Κανονικότητας Ποσοτικών Μεταβλητών
vars <- c("wealth", "age", "educ")
norm_table <- data.frame(Variable=character(), Shapiro_W=numeric(), Shapiro_p=numeric(), Lillie_D=numeric(), Lillie_p=numeric(), stringsAsFactors=FALSE)

for (v in vars) {
  shap <- shapiro.test(data_clean[[v]])
  lill <- lillie.test(data_clean[[v]])
  norm_table <- rbind(norm_table, data.frame(
    Variable = v,
    Shapiro_W = round(shap$statistic, 4),
    Shapiro_p = round(shap$p.value, 4),
    Lillie_D = round(lill$statistic, 4),
    Lillie_p = round(lill$p.value, 4)
  ))
}
print("--- ΠΙΝΑΚΑΣ ΕΛΕΓΧΩΝ ΚΑΝΟΝΙΚΟΤΗΤΑΣ ---")
print(norm_table)

#3.2 Σχέση Πλούτου και Ηλικίας (Ποσοτική ~ Ποσοτική)
cor.test(data_clean$wealth, data_clean$age, method = "spearman")

#3.3 Σχέση Πλούτου και Φύλου (Ποσοτική ~ Δίτιμη Κατηγορική)
wilcox.test(wealth ~ sex, data = data_clean)

#3.4 Σχέση Πλούτου και Κατάστασης Υγείας (Ποσοτική ~ Πολύτιμη Κατηγορική)
leveneTest(wealth ~ health, data = data_clean) # Έλεγχος ομοσκεδαστικότητας
anova_wealth_health <- aov(wealth ~ health, data = data_clean)
summary(anova_wealth_health)
TukeyHSD(anova_wealth_health) # Post-hoc έλεγχος

#3.5 Σχέση Επιπέδου Εκπαίδευσης και Φύλου (Ποσοτική ~ Δίτιμη Κατηγορική)
wilcox.test(educ ~ sex, data = data_clean)

#3.6 Σχέση Επιπέδου Εκπαίδευσης και Ζωδίου (Ποσοτική ~ Πολύτιμη Κατηγορική)
leveneTest(educ ~ zodiac, data = data_clean) # Έλεγχος ομοσκεδαστικότητας
anova_educ_zodiac <- aov(educ ~ zodiac, data = data_clean)
summary(anova_educ_zodiac)


# ------------------------------------------------------------------------------
# 4. ΠΟΛΛΑΠΛΗ ΓΡΑΜΜΙΚΗ ΠΑΛΙΝΔΡΟΜΗΣΗ - OLS (ΚΕΦΑΛΑΙΟ 4)
# ------------------------------------------------------------------------------
#Προσαρμογή πλήρους αρχικού μοντέλου
model_full <- lm(wealth ~ age + educ + sex + health + marital + zodiac, data = data_clean)

# Διαδικασία Stepwise AIC για επιλογή μεταβλητών
model_step <- step(model_full, direction = "both")
summary(model_step)

#Έλεγχος Πολυσυγγραμμικότητας (VIF) στο τελικό γραμμικό μοντέλο
vif(model_step)


# ------------------------------------------------------------------------------
# 5. ΛΟΓΑΡΙΘΜΙΚΟΣ ΜΕΤΑΣΧΗΜΑΤΙΣΜΟΣ - LOG-LINEAR MODEL (ΚΕΦΑΛΑΙΟ 4.4 & 5)
# ------------------------------------------------------------------------------
# Προσαρμογή του βέλτιστου stepwise μοντέλου με log(wealth)
model_log <- lm(log(wealth) ~ age + educ + marital, data = data_clean)
summary(model_log)

#Έλεγχος καταλοίπων (Σύγκριση ερμηνευτικότητας και διαγνωστικών)
summary(model_step)$adj.r.squared
summary(model_log)$adj.r.squared

#Q-Q Plot Λογαριθμικού Μοντέλου
png("log_qq.png", width=800, height=600)
plot(model_log, which = 2, main = "Log-Linear Model: Normal Q-Q")
dev.off()

# ------------------------------------------------------------------------------
# 6. ΑΠΟΘΗΚΕΥΣΗ ΔΙΑΓΡΑΜΜΑΤΩΝ 
# ------------------------------------------------------------------------------
#Αποθήκευση Boxplot Εκπαίδευσης ανά Ζώδιο (Σχήμα Π.5)
png("image_69a153.png", width=800, height=600)
boxplot(educ ~ zodiac, data = data_clean, 
        col = "steelblue", las = 2, 
        main="Θηκόγραμμα Ετών Εκπαίδευσης ανά Ζώδιο",
        xlab="Ζώδιο", ylab="Έτη Εκπαίδευσης")
dev.off()

#Αποθήκευση Residuals vs Fitted Λογαριθμικού Μοντέλου (Σχήμα Π.8)
png("log_residuals_fitted.png", width=800, height=600)
plot(model_log, which = 1, main = "Log-Linear Model: Residuals vs Fitted")
dev.off()

#Αποθήκευση Scale-Location Λογαριθμικού Μοντέλου (Σχήμα Π.9)
png("log_scale_location.png", width=800, height=600)
plot(model_log, which = 3, main = "Log-Linear Model: Scale-Location")
dev.off()

#Εξαγωγή συγκριτικού πίνακα στο Viewer της R
tab_model(model_step, model_log, show.aic = TRUE, dv.labels = c("Linear Model", "Log-Linear Model"))

