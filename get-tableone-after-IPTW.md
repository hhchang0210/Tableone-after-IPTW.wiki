Welcome to the Tableone-after-IPTW wiki!

W.out <- WeightIt::weightit(statin ~ aki_stage+age+gender+
                              HTN+CKD+CHF+LC+CVA+COPD+hyperlipidemia+IHD+
                              sofa+heart_rate_mean+mbp_mean+resp_rate_mean+ 
                              spo2_mean+glucose_mean+
                              hemoglobin_mean+platelets_mean+wbc_mean+aniongap_mean+ 
                              bicarbonate_mean+bun_mean+chloride_mean+
                              creatinine_mean+sodium_mean+potassium_mean+
                              GCS+charlson_comorbidity_index+ward+ethnicity+insurance_new+vasopressor, data = t1,
                            method = "glm",
                            estimand = "ATT")

t1$mw <- W.out$weights
library(survey)
tutoringSvy <- svydesign(ids = ~ 1, data = t1, weights = ~ mw)

## Weighted table with tableone
covariates <- c('age','gender',  'aki_stage',
                'DM', 'HTN', 'CKD', 'CHF', 'LC', 'CVA',  'COPD','IHD',
                'hyperlipidemia', 'AKI_death_365days', 'AKI_death_365days_duration', 
                'discharge_death_365days',
                'discharge_death_365days_duration',
                'sofa', 'heart_rate_mean', 
                'mbp_mean', 'resp_rate_mean', 
                'spo2_mean', 'glucose_mean',
                'hemoglobin_mean', 'platelets_mean', 'wbc_mean', 'aniongap_mean', 
                'bicarbonate_mean', 'bun_mean',  'chloride_mean',
                'creatinine_mean', 'sodium_mean', 'potassium_mean',
                'GCS', 'charlson_comorbidity_index',
                'ward','ethnicity','insurance_new','potency_max_1','potency_max','DDD','DDD_1','vasopressor'
)


tab1Mw <- svyCreateTableOne(vars = covariates, strata = "statin", data = tutoringSvy)
#print(tab1Mw,contDigits = 1, nonnormal = TRUE, test = FALSE, smd = TRUE)
fs.table1save <- print(tab1Mw,contDigits = 1, nonnormal = TRUE, smd = TRUE, exact = c("location", "mrankin"), quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
write.csv(fs.table1save, file = 'D:\\mimic3-benchmarks-master\\project\\mimic_1day\\mimiciv\\AKI\\statin\\AKI_statin_IPTW1.csv')

#tutoringSvy$variables


tab1Unadj <- CreateTableOne(vars = covariates, strata = "statin", data = t1)
#print(tab1Unadj, test = FALSE, smd = TRUE)

fs.table1save <- print(tab1Unadj,contDigits = 1, nonnormal = TRUE, smd = TRUE, exact = c("location", "mrankin"), quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
write.csv(fs.table1save, file = 'D:\\mimic3-benchmarks-master\\project\\mimic_1day\\mimiciv\\AKI\\statin\\AKI_statin_IPTW2.csv')


match.data<-as.data.frame.matrix(tutoringSvy$variables)
#model1
res.cox = coxph(Surv(match.data$discharge_death_365days_duration, match.data$discharge_death_365days==1)~statin, data=match.data)
summary(res.cox)
