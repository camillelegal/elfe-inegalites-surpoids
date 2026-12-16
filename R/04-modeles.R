# Régressions logistiques, interactions et analyses complémentaires | ELFE

# Les modèles introduisent successivement le statut migratoire, le niveau
# d'études, la catégorie socioprofessionnelle et le revenu du foyer.

# Régression logistique ----

## Tableaux descriptifs ----

# Dataframe avec les donnée descriptives
donnes_descriptives3_mod1 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, b_migration2_m)
donnes_descriptives3_mod2 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_m, c_educ_m)
donnes_descriptives3_mod3 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_m, c_educ_m, d_csp_m)
donnes_descriptives3_mod4 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_m, c_educ_m, d_csp_m, e_ehii_quintile)
donnes_descriptives3_mod1_reg <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, region,
  b_migration2_m)
donnes_descriptives3_mod2_reg <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, region,
  b_migration2_m, c_educ_m)
donnes_descriptives3_mod3_reg <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, region,
  b_migration2_m, c_educ_m, d_csp_m)
donnes_descriptives3_mod4_reg <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, region,
  b_migration2_m, c_educ_m, d_csp_m, e_ehii_quintile)
donnes_descriptives3p_mod1 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe, b_migration2_p)
donnes_descriptives3p_mod2 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_p, c_educ_p)
donnes_descriptives3p_mod3 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_p, c_educ_p, d_csp_p)
donnes_descriptives3p_mod4 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  b_migration2_p, c_educ_p, d_csp_p, e_ehii_quintile)
donnes_descriptives3_modEHII <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, a_sexe,
  e_ehii_quintile)
# Tableaux avec les donnée descriptives
table_descriptive3_mod1 <- tbl_summary(donnes_descriptives3_mod1, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod2 <- tbl_summary(donnes_descriptives3_mod2, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod3 <- tbl_summary(donnes_descriptives3_mod3, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod4 <- tbl_summary(donnes_descriptives3_mod4, by = statut_ponderal, missing = "no",
  percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod1_reg <- tbl_summary(donnes_descriptives3_mod1_reg, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod2_reg <- tbl_summary(donnes_descriptives3_mod2_reg, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod3_reg <- tbl_summary(donnes_descriptives3_mod3_reg, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod4_reg <- tbl_summary(donnes_descriptives3_mod4_reg, by = statut_ponderal,
  missing = "no", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3_mod1_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_m)) %>% add_n() %>% bold_labels()
table_descriptive3_mod2_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_m, educ_m)) %>% add_n() %>% bold_labels()
table_descriptive3_mod3_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_m, educ_m, csp_m)) %>% add_n() %>% bold_labels()
table_descriptive3_mod4_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_m, educ_m, csp_m, ehii_quintile)) %>% add_n() %>%
  bold_labels()
table_descriptive3p_mod1 <- tbl_summary(donnes_descriptives3p_mod1, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3p_mod2 <- tbl_summary(donnes_descriptives3p_mod2, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3p_mod3 <- tbl_summary(donnes_descriptives3p_mod3, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3p_mod4 <- tbl_summary(donnes_descriptives3p_mod4, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()
table_descriptive3p_mod1_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_p)) %>% add_n() %>% bold_labels()
table_descriptive3p_mod2_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_p, educ_p)) %>% add_n() %>% bold_labels()
table_descriptive3p_mod3_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_p, educ_p, csp_p)) %>% add_n() %>% bold_labels()
table_descriptive3p_mod4_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always",
  percent = "row", include = c(sexe, migration2_p, educ_p, csp_p, ehii_quintile)) %>% add_n() %>%
  bold_labels()
table_descriptive3_modEHII <- tbl_summary(donnes_descriptives3_modEHII, by = statut_ponderal,
  missing = "always", percent = "row") %>% add_n() %>% bold_labels()

## Création de jeux de données en cas complets ----
# A faire tourner pour lancer les modèles qui sont reporté dans l'article

df3_complet <- filter(df3, !is.na(a_sexe) & !is.na(age_mere) & !is.na(parite) & !is.na(b_migration2_m) &
  !is.na(c_educ_m) & !is.na(d_csp_m) & !is.na(revenu_declare_quin))

## DF imputation multiple ----

# Restreindre le jeu de données aux seules variables nécessaires pour les tableaux et figures
df3_a_imputer <- data.frame(ident = df3$ident,  # Numéro d'identifiant de l'enfant ELFE
                            age_mere = df3$age_mere,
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

class(df3_a_imputer$ident)

# Export de la bases pour faire l'analyse de médiation sur SAS

# Test. Car l'imputation ne tourne pas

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

# Méthode polr pour les variables catégorielles ordonnées.

# meth

# Test

imp <- mice(df3_a_imputer, maxit = 1, predictorMatrix = predM,  method = meth, seed = 123, print =  TRUE)
imp <- mice(df3_a_imputer, maxit = 1, seed = 123, print =  TRUE)
summary(imp)
# Visualliser l'imputation qui vient d'être effectuée

df3_imp <- mice::complete(imp, 5)
# Afficher les résultats de l'imputation
summary(df3_imp)

schema_valeurs_manquante_apres_imp <- unlist(lapply(df3_imp, function(x) sum(is.na(x))))/nrow(df3_imp)
sort(schema_valeurs_manquante_apres_imp[schema_valeurs_manquante > 0], decreasing = TRUE)
table(df3_imp$e_ehii_quintile, useNA = "always")

# Regroupement des jeux de données issus des imputations.

# Régression logistique à partir des jeux de données imputés
# Régression logistique
mod3_1_article_imp <- with(df3_imp, (glm(surpoids ~ a_sexe + age_mere + parite + b_migration2_m,
  family = binomial)))
mod3_2_article_imp <- with(df3_imp, (glm(surpoids ~ a_sexe + age_mere + parite + b_migration2_m +
  c_educ_m, family = binomial)))
mod3_3_article_imp <- with(df3_imp, (glm(surpoids ~ a_sexe + age_mere + parite + b_migration2_m +
  c_educ_m + d_csp_m, family = binomial)))
mod3_4_article_imp <- with(df3_imp, (glm(surpoids ~ a_sexe + age_mere + parite + b_migration2_m +
  c_educ_m + d_csp_m + e_ehii_quintile, family = binomial)))
# Résultats des régressions logistiques
table3_1_article_imp <- tbl_regression(mod3_1_article_imp, exponentiate = TRUE) %>%
  add_global_p()  # %>% add_n()
table3_2_article_imp <- tbl_regression(mod3_2_article_imp, exponentiate = TRUE) %>%
  add_global_p()  # %>% add_n()
table3_3_article_imp <- tbl_regression(mod3_3_article_imp, exponentiate = TRUE) %>%
  add_global_p()  # %>% add_n()
table3_4_article_imp <- tbl_regression(mod3_4_article_imp, exponentiate = TRUE) %>%
  add_global_p()  # %>% add_n()

# Caractérisiques de l'échantillon après imputation
table_donnees_imp <- df3_imp %>% ungroup() %>% dplyr::select(age_mere, parite, a_sexe, b_migration2_m,
  pays_m, d_csp_m, c_educ_m, e_ehii_quintile, revenu_declare_quin, mere_seule, surpoids,
                                                             pds_gest, diabgest, accouchement, imc_m,
                            imc_p, statut_ponderal_m, statut_ponderal_p, tabag)
table_article_imp <- tbl_summary(table_donnees_imp, by = "surpoids", missing = "always",
  percent = "column", digits = list(all_categorical() ~ 1), statistic = list(all_categorical() ~
  c("{p}% ({n})"))) %>%
  add_overall() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Carctéristiques de l'échantillon Elfe** (N = {N})")

## Définition des modèles ----

### Modèles article - cas complets ----
mod3_1_article <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m)  # Article Modèle 1
mod3_2_article <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m)  # Article Modèle 2
mod3_3_article <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + d_csp_m)  # Article Modèle 3
mod3_4_article <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + d_csp_m + revenu_declare_quin)  # Article Modèle 4

### Autres modèles ----
mod3_1_article_sans_ajustement <- glm(data = df3, family = binomial, surpoids ~ b_migration2_m)
mod3_2_article_sans_ajustement <- glm(data = df3, family = binomial, surpoids ~ b_migration2_m + c_educ_m)
mod3_3_article_sans_ajustement <- glm(data = df3, family = binomial, surpoids ~ b_migration2_m +
  c_educ_m + d_csp_m)
mod3_4_article_sans_ajustement <- glm(data = df3, family = binomial, surpoids ~ b_migration2_m +
  c_educ_m + d_csp_m + e_ehii_quintile)
mod3_1 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_m)
mod3_2 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_m + c_educ_m)
mod3_3 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_m + c_educ_m + d_csp_m)
mod3_4 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_m + c_educ_m + d_csp_m +
  e_ehii_quintile)
mod3_4_age <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_m + c_educ_m +
  d_csp_m + age_mere + e_ehii_quintile)
mod3_1_reg <- glm(data = df3, family = binomial, surpoids ~ a_sexe + region + b_migration2_m)
mod3_2_reg <- glm(data = df3, family = binomial, surpoids ~ a_sexe + region + b_migration2_m + c_educ_m)
mod3_3_reg <- glm(data = df3, family = binomial, surpoids ~ a_sexe + region + b_migration2_m +
  c_educ_m + d_csp_m)
mod3_4_reg <- glm(data = df3, family = binomial, surpoids ~ a_sexe + region + b_migration2_m +
  c_educ_m + d_csp_m + e_ehii_quintile)
mod3_1_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_m)
mod3_2_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_m + c_educ_m)
mod3_3_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_m + c_educ_m + d_csp_m)
mod3_4_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_m + c_educ_m + d_csp_m + e_ehii_quintile)
mod3_4_pond_declare <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_m + c_educ_m + d_csp_m + revenu_declare_quin)
mod3p_1 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_p)
mod3p_2 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_p + c_educ_p)
mod3p_3 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_p + c_educ_p + d_csp_p)
mod3p_4 <- glm(data = df3, family = binomial, surpoids ~ a_sexe + b_migration2_p + c_educ_p + d_csp_p +
  e_ehii_quintile)
mod3p_1_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_p)
mod3p_2_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_p + c_educ_p)
mod3p_3_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_p + c_educ_p + d_csp_p)
mod3p_4_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  b_migration2_p + c_educ_p + d_csp_p + e_ehii_quintile)
mod3_EHII_pond <- svyglm(design = df3_pond, family = quasibinomial(), formula = surpoids ~ a_sexe +
  e_ehii_quintile)

## Résultats des régressions ----

### Tables résultats régressions articles - cas complets ----
table3_mod1_article <- tbl_regression(mod3_1_article, exponentiate = TRUE) %>% add_global_p() %>% add_n()
table3_mod2_article <- tbl_regression(mod3_2_article, exponentiate = TRUE) %>% add_global_p() %>% add_n()
table3_mod3_article <- tbl_regression(mod3_3_article, exponentiate = TRUE) %>% add_global_p() %>% add_n()
table3_mod4_article <- tbl_regression(mod3_4_article, exponentiate = TRUE) %>% add_global_p() %>% add_n()

### Tables résultats autres régressions ----
table3_mod1_article_sans_ajustement <- tbl_regression(mod3_1_article_sans_ajustement,
  exponentiate = TRUE) %>% add_global_p()
table3_mod2_article_sans_ajustement <- tbl_regression(mod3_2_article_sans_ajustement,
  exponentiate = TRUE) %>% add_global_p()
table3_mod3_article_sans_ajustement <- tbl_regression(mod3_3_article_sans_ajustement,
  exponentiate = TRUE) %>% add_global_p()
table3_mod4_article_sans_ajustement <- tbl_regression(mod3_4_article_sans_ajustement,
  exponentiate = TRUE) %>% add_global_p()
table3_mod1 <- tbl_regression(mod3_1, exponentiate = TRUE) %>% add_global_p()
table3_mod2 <- tbl_regression(mod3_2, exponentiate = TRUE) %>% add_global_p()
table3_mod3 <- tbl_regression(mod3_3, exponentiate = TRUE) %>% add_global_p()
table3_mod4 <- tbl_regression(mod3_4, exponentiate = TRUE) %>% add_global_p()
table3_mod4_age <- tbl_regression(mod3_4_age, exponentiate = TRUE) %>% add_global_p()
table3_mod1_reg <- tbl_regression(mod3_1_reg, exponentiate = TRUE) %>%
  add_global_p()  # Régression avec la région
table3_mod2_reg <- tbl_regression(mod3_2_reg, exponentiate = TRUE) %>% add_global_p()
table3_mod3_reg <- tbl_regression(mod3_3_reg, exponentiate = TRUE) %>% add_global_p()
table3_mod4_reg <- tbl_regression(mod3_4_reg, exponentiate = TRUE) %>% add_global_p()
table3_mod1_pond <- tbl_regression(mod3_1_pond, exponentiate = TRUE) %>%
  add_global_p()  # Régression avec la pondération
table3_mod2_pond <- tbl_regression(mod3_2_pond, exponentiate = TRUE) %>% add_global_p()
table3_mod3_pond <- tbl_regression(mod3_3_pond, exponentiate = TRUE) %>% add_global_p()
table3_mod4_pond <- tbl_regression(mod3_4_pond, exponentiate = TRUE) %>% add_global_p()
table3_mod4_pond_declare <- tbl_regression(mod3_4_pond_declare, exponentiate = TRUE) %>%
  add_global_p()  # Régression avec le revennu déclaré
table3p_mod1 <- tbl_regression(mod3p_1, exponentiate = TRUE) %>%
  add_global_p()  # Régression avec les données du père
table3p_mod2 <- tbl_regression(mod3p_2, exponentiate = TRUE) %>% add_global_p()
table3p_mod3 <- tbl_regression(mod3p_3, exponentiate = TRUE) %>% add_global_p()
table3p_mod4 <- tbl_regression(mod3p_4, exponentiate = TRUE) %>% add_global_p()
table3p_mod1_pond <- tbl_regression(mod3p_1_pond, exponentiate = TRUE) %>% add_global_p()
table3p_mod2_pond <- tbl_regression(mod3p_2_pond, exponentiate = TRUE) %>% add_global_p()
table3p_mod3_pond <- tbl_regression(mod3p_3_pond, exponentiate = TRUE) %>% add_global_p()
table3p_mod4_pond <- tbl_regression(mod3p_4_pond, exponentiate = TRUE) %>% add_global_p()
table3_modEHII_pond <- tbl_regression(mod3_EHII_pond, exponentiate = TRUE) %>% add_global_p()

# Détails des résultats de chaque modèles
summary(mod3_1)
summary(mod3_2)
summary(mod3_3)
summary(mod3_4)
summary(mod3_1_reg)
summary(mod3_2_reg)
summary(mod3_3_reg)
summary(mod3_4_reg)
summary(mod9_1)
summary(mod9_2)
summary(mod9_3)
summary(mod9_4)

## Combinaison des résultats ----

### Merge tables descriptives et tables régressions ----
tbl_merge(tbls = list(table_descriptive3_mod1, table3_mod1), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod2, table3_mod2), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod3, table3_mod3), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod4, table3_mod4), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod1_reg, table3_mod1_reg),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod2_reg, table3_mod2_reg),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod3_reg, table3_mod3_reg),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod4_reg, table3_mod4_reg),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive9_mod1, table9_mod1), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive9_mod2, table9_mod2), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive9_mod3, table9_mod3), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive9_mod4, table9_mod4), tab_spanner = c("**Données descriptives**",
  "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod1_pond, table3_mod1_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod2_pond, table3_mod2_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod3_pond, table3_mod3_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_mod4_pond, table3_mod4_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod1, table3p_mod1),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod2, table3p_mod2),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod3, table3p_mod3),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod4, table3p_mod4),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod1_pond, table3p_mod1_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod2_pond, table3p_mod2_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod3_pond, table3p_mod3_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3p_mod4_pond, table3p_mod4_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))
tbl_merge(tbls = list(table_descriptive3_modEHII, table3_modEHII_pond),
  tab_spanner = c("**Données descriptives**", "**Régression logistique**"))

### Merge tables 4 modèles ----
tbl_merge(tbls = list(table3_mod1_article, table3_mod2_article, table3_mod3_article,
  table3_mod4_article), tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**",
  "**Modèle 4**"))  # Modèle de l'article
tbl_merge(tbls = list(table3_mod1_article_sans_ajustement, table3_mod2_article_sans_ajustement,
  table3_mod3_article_sans_ajustement, table3_mod4_article_sans_ajustement),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))
tbl_merge(tbls = list(table3_mod1, table3_mod2, table3_mod3, table3_mod4),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))
tbl_merge(tbls = list(table3_mod1, table3_mod2, table3_mod3, table3_mod4_age),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**",
  "**Modèle 4**"))  # Avec ajustement sur l'âge de la mère
tbl_merge(tbls = list(table3_mod1_reg, table3_mod2_reg, table3_mod3_reg, table3_mod4_reg),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))
tbl_merge(tbls = list(table3_mod1_pond, table3_mod2_pond, table3_mod3_pond, table3_mod4_pond),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))
tbl_merge(tbls = list(table3p_mod1, table3p_mod2, table3p_mod3, table3p_mod4),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))
tbl_merge(tbls = list(table3p_mod1_pond, table3p_mod2_pond, table3p_mod3_pond, table3p_mod4_pond),
  tab_spanner = c("**Modèle 1**", "**Modèle 2**", "**Modèle 3**", "**Modèle 4**"))

## Graphiques des régressions ----

### Graphiques poster ----

# Faire le graph du poster avec les 4 modèles combinés (modèle ponndéré)
g1 <- ggcoef_model(mod3_1_pond, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + theme(plot.background = element_rect(fill = "#cfe9eb")) +
  scale_x_continuous(limits = c(0.5, 4))
g2 <- ggcoef_model(mod3_2_pond, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + theme(plot.background = element_rect(fill = "#cfe9eb")) +
  scale_x_continuous(limits = c(0.5, 4))
g3 <- ggcoef_model(mod3_3_pond, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + theme(plot.background = element_rect(fill = "#cfe9eb")) +
  scale_x_continuous(limits = c(0.5, 4))
g4 <- ggcoef_model(mod3_4_pond, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + theme(plot.background = element_rect(fill = "#cfe9eb")) +
  scale_x_continuous(limits = c(0.5, 4))
# Même chose mais sans pondération et sans couleurs
g1 <- ggcoef_model(mod3_1, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + scale_x_continuous(limits = c(0.5, 4))
g2 <- ggcoef_model(mod3_2, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + scale_x_continuous(limits = c(0.5, 4))
g3 <- ggcoef_model(mod3_3, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + scale_x_continuous(limits = c(0.5, 4))
g4 <- ggcoef_model(mod3_4, exponentiate = TRUE, shape_values = c(21, 16), show_p_values = FALSE,
  signif_stars = FALSE) + scale_x_continuous(limits = c(0.5, 4))

### Autres graphiques ----
ggcoef_model(mod3_1, exponentiate = TRUE)
ggcoef_model(mod3_2, exponentiate = TRUE)
ggcoef_model(mod3_3, exponentiate = TRUE)
ggcoef_model(mod3_4, exponentiate = TRUE)
ggcoef_model(mod3_1_reg, exponentiate = TRUE)
ggcoef_model(mod3_2_reg, exponentiate = TRUE)
ggcoef_model(mod3_3_reg, exponentiate = TRUE)
ggcoef_model(mod3_4_reg, exponentiate = TRUE)
ggcoef_model(mod9_1, exponentiate = TRUE)
ggcoef_model(mod9_2, exponentiate = TRUE)
ggcoef_model(mod9_3, exponentiate = TRUE)
ggcoef_model(mod9_4, exponentiate = TRUE)
ggcoef_model(mod3_EHII_pond, exponentiate = TRUE, significance = NULL)

# Création de listes avec les 4 modèles en même temps
mod3ans <- list(mod3_1, mod3_2, mod3_3, mod3_4)
mod3ans_reg <- list(mod3_1_reg, mod3_2_reg, mod3_3_reg, mod3_4_reg)
mod3ans_pond <- list(mod3_1_pond, mod3_2_pond, mod3_3_pond, mod3_4_pond)
mod3ansp <- list(mod3p_1, mod3p_2, mod3p_3, mod3p_4)
mod3ansp_pond <- list(mod3p_1_pond, mod3p_2_pond, mod3p_3_pond, mod3p_4_pond)
# Afficher les listes des 4 modèles en même temps sous forme de graphique
ggcoef_compare(mod3ans, exponentiate = TRUE, type = "faceted", significance = NULL,
  variable_labels = c(a_sexe = "Sexe", b_migration2_m = "Statut migratoire",
  c_educ_m = "Niveau d'étude", d_csp_m = "CSP", e_ehii_quintile = "Niveau de revenu")) +
  scale_x_continuous(limits = c(0.5, 4))
ggcoef_compare(mod3ans_reg, type = "faceted", significance = NULL, variable_labels = c(a_sexe = "Sexe",
  region = "Region", b_migration2_m = "Statut migratoire", c_educ_m = "Niveau d'étude",
  d_csp_m = "CSP", e_ehii_quintile = "Niveau de revenu"))
ggcoef_compare(mod9ans, type = "faceted", significance = NULL, variable_labels = c(a_sexe = "Sexe",
  b_migration2_m = "Statut migratoire", c_educ_m = "Niveau d'étude", d_csp_m = "CSP",
  e_ehii_quintile = "Niveau de revenu"))
ggcoef_compare(mod3ans_pond, type = "faceted", significance = NULL,
  variable_labels = c(a_sexe = "Sexe",b_migration2_m = "Statut migratoire",c_educ_m = "Niveau d'étude",d_csp_m = "CSP", e_ehii_quintile = "Niveau de revenu"))
ggcoef_compare(mod3ansp, type = "faceted", significance = NULL, variable_labels = c(a_sexe = "Sexe",
  b_migration2_p = "Statut migratoire", c_educ_p = "Niveau d'étude", d_csp_p = "CSP",
  e_ehii_quintile = "Niveau de revenu"))
ggcoef_compare(mod3ansp_pond, type = "faceted", significance = NULL,
  variable_labels = c(a_sexe = "Sexe",b_migration2_p = "Statut migratoire",c_educ_p = "Niveau d'étude",d_csp_p = "CSP", e_ehii_quintile = "Niveau de revenu"))
ggcoef_compare(mod3ans_reg, type = "faceted", significance = NULL,
  variable_labels = c(b_migration2_m = "Statut migratoire", c_educ_m = "Niveau d'étude",
  d_csp_m = "CSP", e_ehii_quintile = "Niveau de revenu"))

# Test de colinéarité ----

# Pour tester la colinéarité des variables entre elles
VIF(mod3_4)
VIF(mod9_4)

# Tests d'interactions ----

# Interaction entre statut migratoire et niveau d'étude
# Modèle 4, auquel on ajoute l'interaction entre le statut migratoire et le niveau d'éducation
mod3_4_interaction_edu <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + c_educ_m + d_csp_m + e_ehii_quintile + b_migration2_m*c_educ_m)
summary(mod3_4_interaction_edu)
table3_mod4_interaction_edu <- tbl_regression(mod3_4_interaction_edu, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_edu  # P-value globale = 0,3
mod3_4_interaction_edu_u <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + c_educ_m + b_migration2_m*c_educ_m)
table3_mod4_interaction_edu_u <- tbl_regression(mod3_4_interaction_edu_u, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_edu_u  # P-value globale = 0,3
# Test en ajoutant un argement contrast : test non probant
mod3_4_interaction <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere + parite +
  b_migration2_m + c_educ_m + b_migration2_m*c_educ_m, contrasts = list(b_migration2_m = contr.sum))

# Interaction entre statut migratoire et catégorie socio-professionnelle
# Modèle 4, auquel on ajoute l'interaction entre le statut migratoire et la CSP
mod3_4_interaction_csp <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + c_educ_m + d_csp_m + e_ehii_quintile + b_migration2_m*d_csp_m)
summary(mod3_4_interaction_csp)
table3_mod4_interaction_csp <- tbl_regression(mod3_4_interaction_csp, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_csp  # P-value globale = 0,8
# Modèle de régression pour étudier l'interaction entre le statut migratoire et la CSP
mod3_4_interaction_csp_u <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + d_csp_m + b_migration2_m*d_csp_m)
table3_mod4_interaction_csp_u <- tbl_regression(mod3_4_interaction_csp_u, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_csp_u  # P-value globale = 0,7

# Interaction entre statut migratoire et EHII
# Modèle 4, auquel on ajoute l'interaction entre le statut migratoire et EHII
mod3_4_interaction_ehii <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + c_educ_m + d_csp_m + e_ehii_quintile + b_migration2_m*e_ehii_quintile)
summary(mod3_4_interaction_ehii)
table3_mod4_interaction_ehii <- tbl_regression(mod3_4_interaction_ehii, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_ehii  # P-value globale = 0,2
# Modèle de régression pour étudier l'interaction entre le statut migratoire et EHII
mod3_4_interaction_ehii_u <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe + age_mere +
  parite + b_migration2_m + e_ehii_quintile + b_migration2_m*e_ehii_quintile)
table3_mod4_interaction_ehii_u <- tbl_regression(mod3_4_interaction_ehii_u, exponentiate = FALSE) %>%
  add_global_p()
table3_mod4_interaction_ehii_u  # P-value globale = 0,2

# Interaction entre statut migratoire et le niveau de revenu
# Modèle 4, auquel on ajoute l'interaction entre le statut migratoire et niveau de revenu
mod3_4_interaction_revenu_declare_quin <- glm(data = df3_complet, family = binomial, surpoids ~ a_sexe +
  age_mere + parite + b_migration2_m + c_educ_m + d_csp_m + revenu_declare_quin +
  b_migration2_m*revenu_declare_quin)
summary(mod3_4_interaction_revenu_declare_quin)
table3_mod4_interaction_revenu_declare_quin <- tbl_regression(mod3_4_interaction_revenu_declare_quin,
  exponentiate = FALSE) %>% add_global_p()
table3_mod4_interaction_revenu_declare_quin  # P-value globale = 0,6
# Modèle de régression pour étudier l'interaction entre le statut migratoire et EHII
mod3_4_interaction_revenu_declare_quin_u <- glm(data = df3_complet, family = binomial, surpoids ~
  a_sexe + age_mere + parite + b_migration2_m + revenu_declare_quin + b_migration2_m*revenu_declare_quin)
table3_mod4_interaction_revenu_declare_quin_u <-
  tbl_regression(mod3_4_interaction_revenu_declare_quin_u, exponentiate = FALSE) %>% add_global_p()
table3_mod4_interaction_revenu_declare_quin_u  # P-value globale = 0,7

# Analyse de médiation ----

# Médiation avec l'EHII ----
# EHII de manière binaire : Quintile 1 et 2 VS Quintile 3,4 et 5
# Niveau d'étude de manière nianire : Bac ou moins VS Enseignement supérieur

# Etape 1 : Y ~ X
model.0 <- glm(data = df3, family = binomial, surpoids ~ educ_m_binaire)
summary(model.0)

# Etape 2 : M ~ X
model.M <- glm(data = df3, family = binomial, factor(ehii_binaire) ~ educ_m_binaire)
summary(model.M)

# Etape 3 : Y ~ X + M
model.Y <- glm(data = df3, family = binomial, surpoids ~ educ_m_binaire + ehii_binaire)
summary(model.Y)

# Etape 4 : Médiation
results_mediation <- mediate(model.M, model.Y, treat = "educ_m_binaire", mediator = "ehii_binaire",
  control.value = "Enseignement supérieur", treat.value = "Bac ou moins")
summary(results_mediation)
plot(results_mediation)

# Médiation avec le niveau de revenu ----
# Niveau de revenu de manière binaire : Quintile 1 et 2 VS Quintile 3,4 et 5
# Niveau d'étude de manière nianire : Bac ou moins VS Enseignement supérieur

# Etape 1 : Y ~ X
model.0 <- glm(data = df3, family = binomial, surpoids ~ educ_m_binaire)
summary(model.0)

# Etape 2 : M ~ X
model.M <- glm(data = df3, family = binomial, factor(revenu_declare_quin_binaire) ~ educ_m_binaire)
summary(model.M)

# Etape 3 : Y ~ X + M
model.Y <- glm(data = df3, family = binomial, surpoids ~ educ_m_binaire + revenu_declare_quin_binaire)
summary(model.Y)

# Etape 4 : Médiation
results_mediation <- mediate(model.M, model.Y, treat = "educ_m_binaire",
  mediator = "revenu_declare_quin_binaire", control.value = "Enseignement supérieur",
  treat.value = "Bac ou moins")
summary(results_mediation)
plot(results_mediation)
