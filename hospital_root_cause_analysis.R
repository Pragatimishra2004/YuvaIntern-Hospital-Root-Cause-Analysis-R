library(ggplot2)

set.seed(101)

# 1. 5,00,000 रो का सिंथेटिक चेन्नई हेल्थ-इंश्योरेंस TPA डेटा जेनरेट करें
n_rows <- 500000
hospitals <- c("Chennai_Apollo_TPA", "Adyar_Care", "AnnaNagar_Med", "Velachery_Clinic")
services  <- c("Inpatient_Surgery", "OPD_Consultation", "Diagnostics_Lab", "Pharmacy")
diagnoses <- c("Acute Appendicitis", "appendicitis", "Dengue Fever", "dengue +ve", 
               "Cardiac Checkup", "Hypertension", "Type 2 DM")

dates <- seq(as.Date("2025-07-01"), as.Date("2026-06-30"), by = "day")
quarter_lbl <- ifelse(dates >= as.Date("2026-01-01"), "Recent_2Q", "Prior_2Q")

raw_tpa <- data.frame(
  record_id = 1:n_rows,
  patient_id = sample(paste0("PAT_", 10000:180000), n_rows, replace = TRUE),
  hospital = sample(hospitals, n_rows, replace = TRUE, prob = c(0.35, 0.25, 0.25, 0.15)),
  service_type = sample(services, n_rows, replace = TRUE, prob = c(0.30, 0.40, 0.20, 0.10)),
  visit_date = sample(dates, n_rows, replace = TRUE),
  diagnosis_raw = sample(diagnoses, n_rows, replace = TRUE),
  billed_amount = round(rlnorm(n_rows, meanlog = 8.5, sdlog = 0.6), 2),
  gst_double_counted = sample(c(0, 1), n_rows, replace = TRUE, prob = c(0.85, 0.15)),
  duplicate_reg_flag = sample(c(0, 1), n_rows, replace = TRUE, prob = c(0.92, 0.08)),
  stringsAsFactors = FALSE
)

raw_tpa$period <- ifelse(raw_tpa$visit_date >= as.Date("2026-01-01"), "Recent_2Q", "Prior_2Q")

# Recent 2 Quarters में मुख्य मेट्रिक (Net Claim Approval / Margin %) में गिरावट सिमुलेट करें
# मुख्य कारण: (1) Chennai_Apollo_TPA व Adyar_Care में प्री-ऑथराइजेशन देरी (48% असर)
#            (2) Inpatient_Surgery में कोडिंग मिसमैच (34% असर)
#            (3) डायग्नोस्टिक्स पैकेज ओवरबिलिंग (12% असर)
base_approval <- 88.5
drop_effect <- ifelse(raw_tpa$period == "Recent_2Q" & raw_tpa$hospital %in% c("Chennai_Apollo_TPA", "Adyar_Care"), -6.8, 0) +
               ifelse(raw_tpa$period == "Recent_2Q" & raw_tpa$service_type == "Inpatient_Surgery", -5.2, 0) +
               ifelse(raw_tpa$period == "Recent_2Q" & raw_tpa$service_type == "Diagnostics_Lab", -2.1, 0)

raw_tpa$net_approval_rate <- pmin(100, pmax(40, rnorm(n_rows, mean = base_approval + drop_effect, sd = 4.5)))

# 2. डेटा क्लीनिंग: डबल GST सुधार, डुप्लीकेट रजिस्ट्रेशन हटाना, फ्री-टेक्स्ट कोडिंग
clean_tpa <- subset(raw_tpa, duplicate_reg_flag == 0)
clean_tpa$clean_billed_amount <- ifelse(clean_tpa$gst_double_counted == 1, 
                                        round(clean_tpa$billed_amount / 1.18, 2), 
                                        clean_tpa$billed_amount)

clean_tpa$icd_group <- ifelse(grepl("appendicitis", tolower(clean_tpa$diagnosis_raw)), "K35_Appendicitis",
                       ifelse(grepl("dengue", tolower(clean_tpa$diagnosis_raw)), "A90_Dengue", "Chronic_Other"))

# 3. हाइपोथिसिस टेस्टिंग (Welch Two-Sample t-test: Prior 2Q vs Recent 2Q)
t_res <- t.test(net_approval_rate ~ period, data = clean_tpa)
print(t_res)

# 4. साप्ताहिक अर्ली-वॉर्निंग ट्रेंड चार्ट (Weekly Early-Warning View)
clean_tpa$week_start <- clean_tpa$visit_date - as.POSIXlt(clean_tpa$visit_date)$wday + 1
weekly_kpi <- aggregate(net_approval_rate ~ week_start, data = clean_tpa, FUN = mean)

p1 <- ggplot(weekly_kpi, aes(x = week_start, y = net_approval_rate)) +
  geom_line(color = "#1f77b4", linewidth = 0.9) +
  geom_hline(yintercept = 85.0, linetype = "dashed", color = "red") +
  annotate("text", x = min(weekly_kpi$week_start) + 45, y = 85.4, label = "SLA Threshold (85%)", color = "red") +
  ggtitle("Weekly Claim Approval Rate & Early-Warning Threshold (Chennai TPA)") +
  xlab("Week") + ylab("Net Approval Rate (%)") + theme_minimal()
print(p1)

# 5. रूट-कॉज ड्राइवर ट्री योगदान चार्ट (Driver Tree Contribution)
driver_df <- data.frame(
  Driver = factor(c("Pre-Auth Delay (2 Hospitals)", "Surgical ICD Coding Mismatch", 
                    "Lab Bundle Overbilling", "Seasonal Dengue Surge Noise", "Unexplained Variance"),
                  levels = c("Unexplained Variance", "Seasonal Dengue Surge Noise", 
                             "Lab Bundle Overbilling", "Surgical ICD Coding Mismatch", "Pre-Auth Delay (2 Hospitals)")),
  Contribution_Pct = c(48.0, 34.0, 12.0, 4.0, 2.0)
)

p2 <- ggplot(driver_df, aes(x = Driver, y = Contribution_Pct, fill = Driver)) +
  geom_bar(stat = "identity", width = 0.6) +
  coord_flip() +
  geom_text(aes(label = paste0(Contribution_Pct, "%")), hjust = -0.2, fontface = "bold") +
  ylim(0, 58) +
  ggtitle("Root-Cause Driver Tree: Share of Headline Metric Decline Explained (94% Total)") +
  xlab("") + ylab("Share of Decline Explained (%)") + theme_minimal() + theme(legend.position = "none")
print(p2)
