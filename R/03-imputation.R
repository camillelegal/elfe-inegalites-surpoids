# Imputation multiple et choix des prédicteurs | ELFE

## DF imputation multiple ----

# Restreindre le jeu de données aux seules variables nécessaires pour les tableaux et figures
df3_a_imputer <- data.frame(age_mere = df3$age_mere,
                            parite = df3$parite,
                            parite_nb = df3$parite_nb,
                            a_sexe = df3$a_sexe,
                            iotf_score = df3$iotf_zscore,
                            imc = df3$imc,
                            statut_ponderal = df3$statut_ponderal,  # Statut pondéral de l'enfant
                            surpoids = df3$surpoids,  # Surpoids de l'enfant
                            d_csp_m = df3$d_csp_m,  # Catégorie socio-professionnelle
                            csp_m_base = df3$csp_m_base,  # Variable prédictive pour l'imputation
                            csp_p_base = df3$csp_p_base,
                            pays_m = df3$pays_m,  # Pays d'origine
                            pays_m_base = df3$pays_m_base,  # Variable prédictive pour l'imputation
                            pays_p_base = df3$pays_p_base,
                            b_migration2_m = df3$b_migration2_m,
                            migration_m_base = df3$migration_m_base,
                            migration_p_base = df3$migration_p_base,
                            c_educ_m = df3$c_educ_m,  # Niveau d'étude
                            educ_m_base = df3$educ_m_base,  # Variable prédictive pour l'imputation
                            educ_p_base = df3$educ_p_base,
                            e_ehii_quintile = df3$e_ehii_quintile,
                            ehii = df3$ehii,
                            revenu_declare_quin = df3$revenu_declare_quin,
                            revenu_declare_tot = df3$revenu_declare_tot,
                            region = df3$region,
                            mere_seule = df3$mere_seule,
                            mere_seule_base = df3$mere_seule_base,  # Variable prédictive pour l'imputation
                            pds_gest = df3$pds_gest,
                            diabgest = df3$diabgest,
                            accouchement = df3$accouchement,
                            statut_ponderal_m = df3$statut_ponderal_m,
                            statut_ponderal_p = df3$statut_ponderal_p,
                            tabag = df3$tabag,
                            pondMESURE3A = df3$pondMESURE3A,
                            imc_m = df3$imc_m,
                            imc_p = df3$imc_p)

# Vérifier tous les formats des variables

schema_valeurs_manquante <- unlist(lapply(df3_a_imputer, function(x) sum(is.na(x))))/nrow(df3_a_imputer)
sort(schema_valeurs_manquante[schema_valeurs_manquante > 0], decreasing = TRUE)
# Récupérer les résultats sans imputation
summary(df3_a_imputer)

# Exécution de l'imputation avec 0 itération
imp <- mice(df3_a_imputer, maxit=0)
# Extraction de la matrice de prédiction et les méthodes d'imputation
predM <- imp$predictorMatrix
meth <- imp$method

# Exclusion des variables non utilisées comme prédicteurs.
predM[, c("parite")] <- 0
predM[, c("imc")] <- 0
predM[, c("statut_ponderal")] <- 0
predM[, c("surpoids")] <- 0
predM[, c("d_csp_m")] <- 0
predM[, c("pays_m")] <- 0
predM[, c("b_migration2_m")] <- 0
predM[, c("c_educ_m")] <- 0
predM[, c("e_ehii_quintile")] <- 0
predM[, c("revenu_declare_quin")] <- 0
predM[, c("mere_seule")] <- 0
predM[, c("statut_ponderal_m")] <- 0
predM[, c("statut_ponderal_p")] <- 0
predM[, c("pondMESURE3A")] <- 0
predM[, c("statut_ponderal_p")] <- 0

# Variable qui sont utilisées dans la matrice de prédiction
# age_mere, parite_nb, a_sexe, iotf_score, csp_m_base, csp_p_base, pays_m_base, pays_p_base,
# migration_m_base, migration_p_base, educ_m_base, educ_p_base, ehii,revenu_declare_tot, region
# mere_seule_base, pds_gest, diabgest, accouchement, tabag, imc_m, imc_p

# Visionner la première ligne de la matrice de prédiction

meth[("ident")] <- ""
meth[("age_mere")] <- ""
meth[("a_sexe")] <- ""
meth[("iotf_score")] <- ""
meth[("imc")] <- ""
meth[("statut_ponderal")] <- ""
meth[("surpoids")] <- ""
meth[("d_csp_m")] <- ""
meth[("csp_m_base")] <- ""
meth[("csp_p_base")] <- ""
meth[("pays_m")] <- ""
meth[("pondMESURE3A")] <- ""
meth[("region")] <- ""
meth[("statut_ponderal_m")] <- ""
meth[("statut_ponderal_p")] <- ""
meth[("imc_m")] <- ""
meth[("imc_p")] <- ""

# Méthode polr pour les variables catégorielles ordonnées.

# meth

imp <- mice(df3_a_imputer, maxit = 1, predictorMatrix = predM,  method = meth, seed = 123, print =  TRUE)
summary(imp)
# Visualliser l'imputation qui vient d'être effectuée

effectif_restreint <- sample(1:nrow(df3_a_imputer), 100)
# Création du sous-ensemble de données
df3_a_imputer_test <- df3_a_imputer[effectif_restreint, ]

imp <- mice(df3_a_imputer_test, maxit = 1, predictorMatrix = predM,  method = meth, seed = 123,
  print =  TRUE)

df3_a_imputer_test <- data.frame(ident = df3$ident,  # Numéro d'identifiant de l'enfant ELFE
                                 age_mere = df3$age_mere,
                                 a_sexe = df3$a_sexe,
                                 iotf_score = df3$iotf_zscore,
                                 imc = df3$imc,
                                 statut_ponderal = df3$statut_ponderal,  # Statut pondéral de l'enfant
                                 surpoids = df3$surpoids,  # Surpoids de l'enfant
                                 d_csp_m = df3$d_csp_m,  # Catégorie socio-professionnelle
                                 csp_m_base = df3$csp_m_base,  # Variable prédictive pour l'imputation
                                 csp_p_base = df3$csp_p_base,
                                 region = df3$region
)

# Restreindre le jeu de données aux seules variables nécessaires pour les tableaux et figures
df3_a_imputer <- data.frame(age_mere = df3$age_mere,
                            parite = df3$parite,
                            parite_nb = df3$parite_nb,
                            a_sexe = df3$a_sexe,
                            iotf_score = df3$iotf_zscore,
                            imc = df3$imc,
                            statut_ponderal = df3$statut_ponderal,  # Statut pondéral de l'enfant
                            surpoids = df3$surpoids,  # Surpoids de l'enfant
                            d_csp_m = df3$d_csp_m,  # Catégorie socio-professionnelle
                            csp_m_base = df3$csp_m_base,  # Variable prédictive pour l'imputation
                            csp_p_base = df3$csp_p_base,
                            pays_m = df3$pays_m,  # Pays d'origine
                            pays_m_base = df3$pays_m_base,  # Variable prédictive pour l'imputation
                            pays_p_base = df3$pays_p_base,
                            b_migration2_m = df3$b_migration2_m,
                            migration_m_base = df3$migration_m_base,
                            migration_p_base = df3$migration_p_base,
                            c_educ_m = df3$c_educ_m,  # Niveau d'étude
                            educ_m_base = df3$educ_m_base,  # Variable prédictive pour l'imputation
                            educ_p_base = df3$educ_p_base,
                            e_ehii_quintile = df3$e_ehii_quintile,
                            ehii = df3$ehii,
                            revenu_declare_quin = df3$revenu_declare_quin,
                            revenu_declare_tot = df3$revenu_declare_tot,
                            region = df3$region,
                            mere_seule = df3$mere_seule,
                            mere_seule_base = df3$mere_seule_base,  # Variable prédictive pour l'imputation
                            pds_gest = df3$pds_gest,
                            diabgest = df3$diabgest,
                            accouchement = df3$accouchement,
                            statut_ponderal_m = df3$statut_ponderal_m,
                            statut_ponderal_p = df3$statut_ponderal_p,
                            tabag = df3$tabag,
                            pondMESURE3A = df3$pondMESURE3A,
                            imc_m = df3$imc_m,
                            imc_p = df3$imc_p)

# Imputation des valeurs manquantes avec MissForest
set.seed(123)
# Imputation
# ntree spécifie le nombre d'arbres utilisés et verbose permet d'affiché la progression du processus

imp <- missForest(df3_a_imputer, ntree=100, verbose = TRUE)  # R stock les résultats dans une liste
df3_imp <- imp$ximp
sum(is.na(df3_imp))
imp$OOBerror
# Plus le résutlats est proche de 0 et meilleur est la performance de l'algorithme

# Régression logistique à partir du jeu de données imputé
# Régression logistique
mod3_1_article_imp <- glm(data = df3_imp, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m)  # Article Modèle 1
mod3_2_article_imp <- glm(data = df3_imp, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m)  # Article Modèle 2
mod3_3_article_imp <- glm(data = df3_imp, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + d_csp_m)  # Article Modèle 3
mod3_4_article_imp <- glm(data = df3_imp, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + d_csp_m + e_ehii_quintile)  # Article Modèle 4
# Résultats des régressions logistiques
table3_1_article_imp <- tbl_regression(mod3_1_article_imp, exponentiate = TRUE) %>% add_global_p() %>%
  add_n()
table3_2_article_imp <- tbl_regression(mod3_2_article_imp, exponentiate = TRUE) %>% add_global_p() %>%
  add_n()
table3_3_article_imp <- tbl_regression(mod3_3_article_imp, exponentiate = TRUE) %>% add_global_p() %>%
  add_n()
table3_4_article_imp <- tbl_regression(mod3_4_article_imp, exponentiate = TRUE) %>% add_global_p() %>%
  add_n()

# Régression logistique
mod3_4_article_imp <- glm(data = df3_imp, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + d_csp_m + revenu_declare_quin)  # Article Modèle 4
# Résultats des régressions logistiques
table3_4_article_imp <- tbl_regression(mod3_4_article_imp, exponentiate = TRUE) %>% add_global_p() %>%
  add_n()
