# Distributions, graphiques et cartes de prévalence | ELFE

# Comparer les indicateurs de position socio-économique par âge, avec et sans pondération.

# Fonctions automatiques ----

# Fonction pour récupérer le N
fonction_n <- function(statut_ponderal, indicateur){
  df_frequency <- as.data.frame(table({{statut_ponderal}},
    {{indicateur}}))  # Création d'un data frame qui contient les effectifs
  n <- sum(df_frequency$Freq)  # Pour récupérer le n global
  return(print(n)) }

# Distribution de chaque indicateur selon le statut pondéral.
fonction_distribution_graph <- function(statut_ponderal, indicateur, titre){
  df_percent <- as.data.frame(prop.table(table({{indicateur}},{{statut_ponderal}}), margin = 1)*100)
  # Création du barplot
  ggplot(df_percent, aes(x=Var1, y=Freq, fill=str_wrap(Var2,20))) +
    geom_bar(stat = "identity", position = "fill") +
    scale_fill_hue(c=45, l=80) +
    scale_y_continuous(labels = percent) +
    geom_text(aes(label=round(Freq, 1)), position = position_fill(vjust= 0.5), color = "white") +
    ggtitle(titre) }

# Distribution de chaque indicateur selon le statut pondéral.
fonction_distribution_graph_pond <- function(statut_ponderal, indicateur, titre, poids){
  df_percent <- as.data.frame(prop.table(wtd.table({{indicateur}}, {{statut_ponderal}},
    weights = {{poids}}), margin = 1)*100)
  ggplot(df_percent, aes(x=Var1, y=Freq, fill=str_wrap(Var2,20))) +
    geom_bar(stat = "identity", position = "fill") +
    scale_fill_hue(c=45, l=80) +
    scale_y_continuous(labels = percent) +
    geom_text(aes(label=round(Freq, 2)), position = position_fill(vjust= 0.5), color = "white") +
    ggtitle(titre) }

# Fonction pour afficher les tables avec les proportion et les effectifs
fonction_table_effectif <- function(indicateur, statut_ponderal){
  df_percent <- as.data.frame(prop.table(table({{statut_ponderal}}, {{indicateur}}), margin = 1)*100)
  df_frequency <- as.data.frame(table({{statut_ponderal}},
    {{indicateur}}))  # Création d'un data frame qui contient les effectifs
  df_percent$n <- df_frequency$Freq
  return(df_percent) }

# Fonction pour afficher les tableaux des effectifs spécifiques à chaque variable et pour chaque âge
fonction_tableaux_effectifs <- function(indicateur){
  donnees3 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal,
    {{indicateur}})  # Création des data frame pour chaque âge
  donnees5 <- df5 %>% ungroup() %>% dplyr::select(statut_ponderal, {{indicateur}})
  donnees7 <- df7 %>% ungroup() %>% dplyr::select(statut_ponderal, {{indicateur}})
  donnees9 <- df9 %>% ungroup() %>% dplyr::select(statut_ponderal, {{indicateur}})
  table3 <- tbl_summary(donnees3, by = statut_ponderal, missing = "always", percent = "row") %>%
    add_n() %>% add_p()  # Création de tableaux à partir des data frame
  table5 <- tbl_summary(donnees5, by = statut_ponderal, missing = "always", percent = "row") %>%
    add_n() %>% add_p()
  table7 <- tbl_summary(donnees7, by = statut_ponderal, missing = "always", percent = "row") %>%
    add_n() %>% add_p()
  table9 <- tbl_summary(donnees9, by = statut_ponderal, missing = "always", percent = "row") %>%
    add_n() %>% add_p()
  tbl_merge(tbls = list(table3, table5, table7, table9), tab_spanner = c("**3 ans**", "**5 ans**",
    "**7 ans**", "**9 ans**"))}  # Merge des 4 tableaux

# Exploration des données ----

## Distribution sur toute la base ----

# Sexe de l'enfant
table(base$SEXE_ENF, useNA = "always")
table(data_complet$sexe, useNA = "always")
# Âge de la mère
summary(base$M00M2_AGEM, useNA = "always")
summary(data_complet$age_mere, useNA = "always")
# Parité
table(base$parity_m, useNA = "always")
table(data_complet$parite, useNA = "always")
# Niveau d'éducation de la mère
table(base$meduc_2m, useNA = "always")
table(data_complet$educ_m, useNA = "always")
# Niveau de revenus
table(base$eusilc_income_quintiles, useNA = "always")
table(data_complet$ehii_quintile, useNA = "always")
# CSP
table(base$M00M2_CSP1M, useNA = "always")
table(data_complet$csp_m, useNA = "always")
# Statut migratoire
table(base$mimm, useNA = "always")
table(data_complet$migration2_m, useNA = "always")
table(base$fimm, useNA = "always")
table(data_complet$migration2_p, useNA = "always")
# Pays de naissance
table(base$mctry, useNA = "always")
table(data_complet$pays_m, useNA = "always")
table(base$fctry, useNA = "always")
table(data_complet$pays_p, useNA = "always")
table(data_complet$mere_seule, useNA = "always")

table(data_complet$educ_m, useNA = "always")
table(df3$educ_m, useNA = "always")

# Distribution globale des déterminants #mère
par(mfrow=c(2,3))
tab1(data_complet$educ_m)
tab1(data_complet$ehii_quintile)
tab1(data_complet$pays_m)
tab1(data_complet$csp_m)
tab1(data_complet$migration2_m)
tab1(data_complet$revenu_declare_quin)
par(mfrow=c(1,1))
# Distribution globale des déterminants #père
par(mfrow=c(2,3))
tab1(data_complet$educ_p)
tab1(data_complet$ehii_quintile)
tab1(data_complet$pays_p)
tab1(data_complet$csp_p)
tab1(data_complet$migration2_p)
par(mfrow=c(1,1))

## Distribution sur les bases par âge ----

# Afficher les effectifs des statuts pondéraux par intervalle d'âge
par(mfrow=c(2,3))
tab1(df2$statut_ponderal)
tab1(df3$statut_ponderal)
tab1(df5$statut_ponderal)
tab1(df7$statut_ponderal)
tab1(df9$statut_ponderal)
tab1(dfNA$statut_ponderal)
par(mfrow=c(1,1))

# Afficher la moyenne d'âge pour chaque intervalle
summary(df2$age)  # En jours
summary(df3$age)
summary(df5$age)
summary(df7$age)
summary(df9$age)
summary(df2$age)/365.25  # En années
summary(df3$age)/365.25
summary(df5$age)/365.25
summary(df7$age)/365.25
summary(df9$age)/365.25
# Sous forme de boxplot
par(mfrow=c(2,3))
boxplot(df2$age)
boxplot(df3$age)
boxplot(df5$age)
boxplot(df7$age)
boxplot(df9$age)
par(mfrow=c(1,1))

# Afficher la répartition de la variable sexe par intervalle d'âge
# Pour chaque intervalles d'âge
table(df3$sexe, useNA = "always")
table(df5$sexe, useNA = "always")
table(df7$sexe, useNA = "always")
table(df9$sexe, useNA = "always")
# Dans la base global
verif_sexe <- base %>% group_by(id_etude)
length(unique(verif_sexe$id_etude[which(verif_sexe$M00X_SEXEC1=="1")]))
length(unique(verif_sexe$id_etude[which(verif_sexe$M00X_SEXEC1=="2")]))
length(unique(verif_sexe$id_etude[which(verif_sexe$M00X_SEXEC1=="9")]))
length(unique(verif_sexe$id_etude[which(is.na(verif_sexe$M00X_SEXEC1))]))
# Vérifier en supprimant les enfants dont le dossier médical est manquant
verif_sexe_dm <- base %>% group_by(id_etude) %>% filter(M00X_DM =="1")
length(unique(verif_sexe_dm$id_etude[which(verif_sexe_dm$M00X_SEXEC1=="1")]))
length(unique(verif_sexe_dm$id_etude[which(verif_sexe_dm$M00X_SEXEC1=="2")]))
length(unique(verif_sexe_dm$id_etude[which(verif_sexe_dm$M00X_SEXEC1=="9")]))
length(unique(verif_sexe_dm$id_etude[which(is.na(verif_sexe_dm$M00X_SEXEC1))]))

# Distribution globale des déterminants #mère
par(mfrow=c(2,3))
tab1(df$migration_m)
tab1(df$pays_m)
tab1(df$educ_m)
tab1(df$csp_m)
tab1(df$ehii_quintile)
par(mfrow=c(1,1))

# IMC brut moyen par âge, non pondéré
summary(df3$imc)  # Chiffres bruts non pondérés
summary(df5$imc)
summary(df7$imc)
summary(df9$imc)
par(mfrow=c(2,2))
boxplot(df3$imc,
  main="3,5 ans, non pondéré")  # Boxplot des chiffres bruts non pondérés
boxplot(df5$imc, main="5 ans, non pondéré" )
boxplot(df7$imc, main="7,5 ans, non pondéré")
boxplot(df9$imc, main="7,5 ans, non pondéré")
par(mfrow=c(1,1))
# IMC brut moyen par âge, pondéré
svymean(~imc, df3_pond)  # Calcul des moyennes et des standards errors
svymean(~imc, df5_pond)
svymean(~imc, df7_pond)
svymean(~imc, df9_pond)
par(mfrow=c(2,2))  # Mise en fore de ces résultats aapr le biais de boxplot
svyboxplot(df3$imc~1, df3_pond, all.outliers=TRUE,
  main = "3,5 ans, pondéré")  # Boxplot des échantillons pondérés
svyboxplot(df5$imc~1, df5_pond, all.outliers=TRUE,
  main="5 ans, pondéré" )
svyboxplot(df7$imc~1, df7_pond, all.outliers=TRUE,
  main="7,5 ans, pondéré")
svyboxplot(df9$imc~1, df9_pond, all.outliers=TRUE,
  main="9 ans, pondéré")
par(mfrow=c(1,1))

# Proportion de mince, normal et surpoids por chaque age, non pondéré
prop.table(table(df3$statut_ponderal))*100
prop.table(table(df5$statut_ponderal))*100
prop.table(table(df7$statut_ponderal))*100
prop.table(table(df9$statut_ponderal))*100
# Proportion de mince, normal et surpoids pour chaque âge, pondération initiales
prop.table(wtd.table(df3$statut_ponderal, weights = df3$pond3))*100
prop.table(wtd.table(df5$statut_ponderal, weights = df5$pond5))*100
prop.table(wtd.table(df7$statut_ponderal, weights = df7$pond7))*100
# Proportion de mince, normal et surpoids pour chaque âge, nouvelles pondérations
prop.table(wtd.table(df3$statut_ponderal, weights = df3$pondMESURE3A))*100
prop.table(wtd.table(df5$statut_ponderal, weights = df5$pondMESURE5A))*100
prop.table(wtd.table(df7$statut_ponderal, weights = df7$pondMESURE7A))*100

# Distribution EHII
summary(base$eusilc_income)
summary(base$eusilc_income_quintiles)

# Croisement niveau d'étude et age moyen de la mère
summary(df3$age_mere)
age_educ <- df3 %>% ungroup() %>% dplyr::select(age_mere, educ_m)
tbl_summary(age_educ, by = educ_m,  missing = "always")

# Gradient social en fonction du statut migratoire

table_migration3 <- tbl_summary(table_donnees_3ans, by = migration2_m, missing = "always",
  percent = "column", include = c(csp_m, educ_m, ehii_quintile)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Distribution des différents indicateurs de la PSE en fonction du statut migratoire de la mère, à l'enquête des 3 ans. Données non pondérées**(N = {N})") %>%
  add_overall()
table_migration5 <- tbl_summary(table_donnees_5ans, by = migration2_m, missing = "always",
  percent = "column", include = c(csp_m, educ_m, ehii_quintile)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Distribution des différents indicateurs de la PSE en fonction du statut migratoire de la mère, à l'enquête des 5 ans. Données non pondérées**(N = {N})") %>%
  add_overall()
table_migration7 <- tbl_summary(table_donnees_7ans, by = migration2_m, missing = "always",
  percent = "column", include = c(csp_m, educ_m, ehii_quintile)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Distribution des différents indicateurs de la PSE en fonction du statut migratoire de la mère, à l'enquête des 7 ans. Données non pondérées**(N = {N})") %>%
  add_overall()

# Tableau: croisement entre statut migratoire et niveau d'étude
table_migration_educ <- tbl_summary(df3, by = migration2_m, missing = "always", percent = "column",
  include = c(educ_m)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Distribution du niveau d'étude de la mère en fonction de son statut migratoire. Données non pondérées**(N = {N})")
table_migration_educp <- tbl_summary(df3, by = migration2_p, missing = "always", percent = "column",
  include = c(educ_p)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Distribution du niveau d'étude du père en fonction de son statut migratoire. Données non pondérées**(N = {N})")
# Tableau: croisement entre statut migraoire et niveau d'étude Pondéré
table_migration_educ_pond <- tbl_svysummary(df3_pond, by = migration2_m, include = c(educ_m),
  digits = list(all_categorical() ~ c(1)), statistic = list(all_categorical() ~ "{p}%")) %>%
  modify_caption("**Distribution du niveau d'étude de la mère en fonction de son statut migratoire. Données pondérées**") %>%
  add_p()
table_migration_educp_pond <- tbl_svysummary(df3_pond, by = migration2_p, include = c(educ_p),
  digits = list(all_categorical() ~ c(1)), statistic = list(all_categorical() ~ "{p}%")) %>%
  modify_caption("**Distribution du niveau d'étude du père en fonction de son statut migratoire. Données pondérées**") %>%
  add_p()

# Graphiques données pondérés
fonction_distribution_graph_pond(df3$csp_m, df3$migration2_m,
  "Distribution de la catégorie socio-professionnelle maternelle en fonction de son statut migratoire, à l'enquête des 3 ans, données pondérées", df3$pond3)
fonction_distribution_graph_pond(df3$educ_m, df3$migration2_m,
  "Distribution du niveau d'étude de la mère en fonction de son statut migratoire, à l'enquête des 3 ans, données pondérées", df3$pond3)
fonction_distribution_graph_pond(df3$ehii_quintile, df3$migration2_m,
  "Distribution du niveau de revenu du ménage en fonction du statut migratoire de la mère, à l'enquête des 3 ans, données pondérées", df3$pond3)
fonction_distribution_graph_pond(df3$educ_m, df3$migration2_m, " ", df3$pond3)
fonction_distribution_graph_pond(df3$educ_p, df3$migration2_p, " ", df3$pond3)
fonction_distribution_graph_pond(df3$ehii_quintile, df3$migration2_p, " ", df3$pond3)

# Distribution de la variable revenu à 3 ans
summary(df3$revenu_declare)
tab1(df3$revenu_declare_quin)

# Tableaux ----

## Tableaux article ----

table_donnees_article <- df3 %>% ungroup() %>% dplyr::select(age_mere, parite, sexe, migration2_m,
  pays_m, csp_m, educ_m, revenu_declare, ehii, mere_seule, surpoids,
                                                             pds_gest, diabgest, accouchement, imc_m,
                            imc_p, statut_ponderal_m, statut_ponderal_p, tabag, tabag_3)
table_article <- tbl_summary(table_donnees_article, by = "surpoids", missing = "always",
  percent = "column", digits = list(all_categorical() ~ 1), statistic = list(all_categorical() ~
  c("{p}% ({n})"))) %>%
  add_overall() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Carctéristiques de l'échantillon Elfe** (N = {N})")

table_donnees_article_surpoids <- df3 %>% ungroup() %>% dplyr::select(surpoids)
table_article <- tbl_summary(table_donnees_article_surpoids, missing = "always", percent = "column") %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Carctéristiques de l'échantillon Elfe** (N = {N})")

table_article_surpoids_pondere <- tbl_svysummary(df3_pondMESURE, missing = "always", percent = "column",
  include = c(surpoids)) %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Carctéristiques de l'échantillon Elfe** (N = {N})")

# Contruction du tableau de l'article qui compare les individus inclus aux individu non inclus
# Identification du groupe de chaque individu.
df3$groupe_inclus_exclus <- "inclus"
exclus$groupe_inclus_exclus <- "exclus"
# Fusionner les dataframe inclus et exclus pour pouvoir faire le tableau
merge_inclus_exclus <- rbind(df3, exclus)
# Sélection uniquement des variables nécessaires au tabeau
table_merge_inclus_exclus <- merge_inclus_exclus %>% ungroup() %>% dplyr::select(age_mere, parite, sexe,
  migration2_m, pays_m, csp_m, educ_m, revenu_declare, ehii, mere_seule,
                                                                                 pds_gest, diabgest,
                            accouchement, imc_m, imc_p, statut_ponderal_m, statut_ponderal_p, tabag,
                            tabag_3, groupe_inclus_exclus)
# Création du tableau
table_article_inclus_exclus <- tbl_summary(table_merge_inclus_exclus, by = "groupe_inclus_exclus",
  missing = "no", percent = "column", digits = list(all_categorical() ~ 1),
  statistic = list(all_categorical() ~ c("{p}% ({n})"))) %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  add_p() %>%
  modify_caption("**Carctéristiques de l'échantillon Elfe** (N = {N})")
table_article_inclus_exclus

## Autres tableaux ----

# Préparation des tableaux sur données non pondérées.
table <- df3 %>% ungroup() %>% dplyr::select(migration2_m, pays_m, csp_m, educ_m, revenu_declare)
table_donnees_3ans <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, migration2_m, pays_m, csp_m,
  educ_m, ehii_quintile)
table_donnees_5ans <- df5 %>% ungroup() %>% dplyr::select(statut_ponderal, migration2_m, pays_m, csp_m,
  educ_m, educ_m_test, ehii_quintile, revenu_declare_quin)
table_donnees_7ans <- df7 %>% ungroup() %>% dplyr::select(statut_ponderal, migration2_m, pays_m, csp_m,
  educ_m, educ_m_test, ehii_quintile, revenu_declare_quin)
table_donnees_9ans <- df9 %>% ungroup() %>% dplyr::select(statut_ponderal, migration2_m, pays_m, csp_m,
  educ_m, educ_m_test, ehii_quintile, revenu_declare_quin)
table_donnees_3ans_p <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, migration2_p, pays_p,
  csp_p, educ_p, ehii_quintile)
table_donnees_monoparentalite <- df3 %>% ungroup() %>% dplyr::select(monoparentalite2m,
  monoparentalite1a, monoparentalite2a)

# Autres tableaux # Réaliser avec les données mise au dessus

table3 <- tbl_summary(table_donnees_3ans, by = statut_ponderal, missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 3 ans au regard de divers indicateurs de la PSE, sans pondération** (N = {N})")

table5 <- tbl_summary(table_donnees_5ans, by = statut_ponderal, missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 5 ans au regard de divers indicateurs de la PSE, sans pondération** (N = {N})")

table7 <- tbl_summary(table_donnees_7ans, by = statut_ponderal, missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 7 ans au regard de divers indicateurs de la PSE, sans pondération** (N = {N})")

table9 <- tbl_summary(table_donnees_9ans, by = statut_ponderal, missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 9 ans au regard de divers indicateurs de la PSE, sans pondération** (N = {N})")

table3_p <- tbl_summary(table_donnees_3ans_p, by = statut_ponderal, missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 3 ans au regard de divers indicateurs de la PSE chez le père, sans pondération** (N = {N})")

table_monoparentalite <- tbl_summary(table_donnees_monoparentalite, by = statut_ponderal,
  missing = "always", percent = "row") %>%
  add_n() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 3 ans au regard de divers indicateurs de la PSE, sans pondération** (N = {N})")

table_donnees_mere_seule <- df3 %>% ungroup() %>% dplyr::select(mere_seule, migration2_m, pays_m, csp_m,
  educ_m, ehii_quintile)
table_mere_seule <- tbl_summary(table_donnees_mere_seule, by = mere_seule, missing = "always",
  percent = "column") %>%
  add_n() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("(N = {N})")

table_donnees_mere_seule_surpoids <- df3 %>% ungroup() %>% dplyr::select(mere_seule, statut_ponderal)
table_mere_seule <- tbl_summary(table_donnees_mere_seule_surpoids, by = statut_ponderal,
  missing = "always", percent = "row") %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("(N = {N})")

table(base$M02M_REGM, useNA = "always")
table(df3$region_label, useNA = "always")
table(df3$region_label, df3$statut_ponderal, useNA = "always")

table_donnees_region <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal, region_label)
table_region <- tbl_summary(table_donnees_region, by = statut_ponderal, missing = "always",
  percent = "row") %>%
  add_n() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption(" (N = {N})")

table_donnees_nationalite <- df3 %>% ungroup() %>% dplyr::select(pays_m, migration_m)
table_nationalite <- tbl_summary(table_donnees_nationalite, by = migration_m, missing = "always",
  percent = "column") %>%
  add_n() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption(" ")

# Tableaux avec pondération
table3_pond <- tbl_svysummary(df3_pond, by = statut_ponderal, missing = "always", percent = "row",
  include = c(statut_ponderal, migration2_m, pays_m, csp_m, educ_m, ehii_quintile)) %>%
  add_n() %>%
  add_p() %>%
  modify_header(label = "**Variables**") %>%
  bold_labels() %>%
  modify_caption("**Prevalence du surpoids à 3 ans au regard de divers indicateurs de la PSE** (N = {N})")

# Tableaux synthétiques des prévalences  globales non pondéré
donnees3 <- df3 %>% ungroup() %>% dplyr::select(statut_ponderal)  # Création des data frame pour chaque âge
donnees5 <- df5 %>% ungroup() %>% dplyr::select(statut_ponderal)
donnees7 <- df7 %>% ungroup() %>% dplyr::select(statut_ponderal)
table3 <- tbl_summary(donnees3, digits = list(all_categorical() ~ c(0,
  1)))  # Création de tableaux à partir des data frame
table5 <- tbl_summary(donnees5, digits = list(all_categorical() ~ c(0, 1)))
table7 <- tbl_summary(donnees7, digits = list(all_categorical() ~ c(0, 1)))
tbl_merge(tbls = list(table3, table5, table7), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**"))  # Merge des 4 tableaux
# Tableaux synthétiques des prévalences  globales très détaillée non pondéré
donnees3 <- df3 %>% ungroup() %>%
  dplyr::select(statut_ponderal_detail_plus)  # Création des data frame pour chaque âge
donnees5 <- df5 %>% ungroup() %>% dplyr::select(statut_ponderal_detail_plus)
donnees7 <- df7 %>% ungroup() %>% dplyr::select(statut_ponderal_detail_plus)
table3 <- tbl_summary(donnees3, digits = list(all_categorical() ~ c(0,
  1)))  # Création de tableaux à partir des data frame
table5 <- tbl_summary(donnees5, digits = list(all_categorical() ~ c(0, 1)))
table7 <- tbl_summary(donnees7, digits = list(all_categorical() ~ c(0, 1)))
tbl_merge(tbls = list(table3, table5, table7), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**"))  # Merge des 4 tableaux

# Tableaux synthétiques des prévalences globales pondérées
table3 <- tbl_svysummary(df3_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(0,
  1)))  # Création de tableaux à partir des data frame
table5 <- tbl_svysummary(df5_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(0, 1)))
table7 <- tbl_svysummary(df7_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(0, 1)))
table9 <- tbl_svysummary(df9_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(0, 1)))
tbl_merge(tbls = list(table3, table5, table7, table9), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**", "**9 ans**"))  # Merge des 4 tableaux
# Tableaux synthétiques des prévalences globales pondérées sans les effectifs
table3 <- tbl_svysummary(df3_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(1)),
  statistic = list(all_categorical() ~ "{p}%"))  # Création de tableaux à partir des data frame
table5 <- tbl_svysummary(df5_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(1)),
  statistic = list(all_categorical() ~ "{p}%"))
table7 <- tbl_svysummary(df7_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(1)),
  statistic = list(all_categorical() ~ "{p}%"))
table9 <- tbl_svysummary(df9_pond, include = statut_ponderal, digits = list(all_categorical() ~ c(1)),
  statistic = list(all_categorical() ~ "{p}%"))
tbl_merge(tbls = list(table3, table5, table7, table9), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**", "**9 ans**"))  # Merge des 4 tableaux
# Tableaux synthétiques des prévalences globales pondérées (avec la 2eme pondération) sans les effectifs
table3 <- tbl_svysummary(df3_pondMESURE, include = statut_ponderal, digits = list(all_categorical() ~
  c(1)), statistic = list(all_categorical() ~ "{p}%"))  # Création de tableaux à partir des data frame
table5 <- tbl_svysummary(df5_pondMESURE, include = statut_ponderal, digits = list(all_categorical() ~
  c(1)), statistic = list(all_categorical() ~ "{p}%"))
table7 <- tbl_svysummary(df7_pondMESURE, include = statut_ponderal, digits = list(all_categorical() ~
  c(1)), statistic = list(all_categorical() ~ "{p}%"))
tbl_merge(tbls = list(table3, table5, table7), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**"))  # Merge des 4 tableaux
table3 <- tbl_svysummary(df3_pondMESURE, include = statut_ponderal_detail_plus,
  digits = list(all_categorical() ~ c(1)), statistic = list(all_categorical() ~
  "{p}%"))  # Création de tableaux à partir des data frame
table5 <- tbl_svysummary(df5_pondMESURE, include = statut_ponderal_detail_plus,
  digits = list(all_categorical() ~ c(1)), statistic = list(all_categorical() ~ "{p}%"))
table7 <- tbl_svysummary(df7_pondMESURE, include = statut_ponderal_detail_plus,
  digits = list(all_categorical() ~ c(1)), statistic = list(all_categorical() ~ "{p}%"))
tbl_merge(tbls = list(table3, table5, table7), tab_spanner = c("**3,5 ans**", "**5 ans**",
  "**7,5 ans**"))  # Merge des 4 tableaux

# Tableaux des effectifs spécifiques à chaque variable et pour chaque âge
# Fait grâce à la fonction créée plus haut # Pour modifier le tableau, modifier la fonction
fonction_tableaux_effectifs(pays_m)
fonction_tableaux_effectifs(educ_m)
fonction_tableaux_effectifs(educ_m_test)
fonction_tableaux_effectifs(csp_m)
fonction_tableaux_effectifs(revenu_declare_quin)
fonction_tableaux_effectifs(migration2_p)
fonction_tableaux_effectifs(pays_p)
fonction_tableaux_effectifs(csp_p)
fonction_tableaux_effectifs(educ_p)

# Graphiques ----

## Graphiques article ----

# Graphique analyses bi-variés avec données pondérées mais sans imputation multiple

# Préparation du jeu de donnée pour le graph #Indicateur statut migratoire
# Table de fréquences pondérées.
svy_migration_maj <- subset(df3_pondMESURE,
  migration2_m == "Population majoritaire")  # Récupérer seulement une catégorie de la variable
svy_migration_maj <- svyciprop(~ surpoids, design = svy_migration_maj, level = 0.90)
svy_migration_maj_ic <- confint(svy_migration_maj)  # Création d'un object contenant les IC
svy_migration_maj <- data.frame(estimation = svy_migration_maj[1], ic_inf = svy_migration_maj_ic[1],
  ic_sup = svy_migration_maj_ic[2])
svy_migration_descendant <- subset(df3_pondMESURE,
  migration2_m == "Descendants d'immigrés")  # On refait la même chose pour les autres catégories
svy_migration_descendant <- svyciprop(~ surpoids, design = svy_migration_descendant, level = 0.90)
svy_migration_descendant_ic <- confint(svy_migration_descendant)
svy_migration_descendant <- data.frame(estimation = svy_migration_descendant[1],
  ic_inf = svy_migration_descendant_ic[1], ic_sup = svy_migration_descendant_ic[2])
svy_migration_immigrant <- subset(df3_pondMESURE,
  migration2_m == "Immigrés")  # On refait la même chose pour les autres catégories
svy_migration_immigrant <- svyciprop(~ surpoids, design = svy_migration_immigrant, level = 0.90)
svy_migration_immigrant_ic <- confint(svy_migration_immigrant)
svy_migration_immigrant <- data.frame(estimation = svy_migration_immigrant[1],
  ic_inf = svy_migration_immigrant_ic[1], ic_sup = svy_migration_immigrant_ic[2])
svy_table_migration <- as.data.frame(rbind(svy_migration_maj, svy_migration_descendant,
  svy_migration_immigrant))
svy_table_migration$Var3 <- c("Population majoritaire", "Descendants d'immigrés",
  "Immigrés")  # Ajout d'une colonne avec les labels pour chaque groupe
svy_table_migration$Var3 <- fct_relevel(svy_table_migration$Var3, "Population majoritaire",
  "Descendants d'immigrés", "Immigrés")
# Graph
svy_graph_migration <- ggplot(svy_table_migration, aes(x = Var3, y = estimation, fill = estimation)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Migration history") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur Niveau d'étude de la mère
# Table de fréquences pondérées.
svy_educ_m_bac2 <- subset(df3_pondMESURE, educ_m == "Enseignement 2ème et 3ème cycle (Licence et plus)")
svy_educ_m_bac2 <- svyciprop(~ surpoids, design = svy_educ_m_bac2, level = 0.90)
svy_educ_m_bac2_ic <- confint(svy_educ_m_bac2)  # Création d'un objet contenant les IC
svy_educ_m_bac2 <- data.frame(estimation = svy_educ_m_bac2[1], ic_inf = svy_educ_m_bac2_ic[1],
  ic_sup = svy_educ_m_bac2_ic[2])
svy_educ_m_bac <- subset(df3_pondMESURE,
  educ_m == "Enseignement 1er cycle jusqu'à Bac +2 inclus")  # On refait la même chose pour les autres catégories
svy_educ_m_bac <- svyciprop(~ surpoids, design = svy_educ_m_bac, level = 0.90)
svy_educ_m_bac_ic <- confint(svy_educ_m_bac)
svy_educ_m_bac <- data.frame(estimation = svy_educ_m_bac[1], ic_inf = svy_educ_m_bac_ic[1],
  ic_sup = svy_educ_m_bac_ic[2])
svy_educ_m_MoinBac <- subset(df3_pondMESURE,
  educ_m == "Bac ou moins")  # On refait la même chose pour les autres catégories
svy_educ_m_MoinBac <- svyciprop(~ surpoids, design = svy_educ_m_MoinBac, level = 0.90)
svy_educ_m_MoinBac_ic <- confint(svy_educ_m_MoinBac)
svy_educ_m_MoinBac <- data.frame(estimation = svy_educ_m_MoinBac[1], ic_inf = svy_educ_m_MoinBac_ic[1],
  ic_sup = svy_educ_m_MoinBac_ic[2])
svy_table_educ_m <- as.data.frame(rbind(svy_educ_m_bac2, svy_educ_m_bac, svy_educ_m_MoinBac))
svy_table_educ_m$Var3 <- c("Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus",
  "Bac ou moins")  # Ajout d'une colonne avec les labels pour chaque groupe
svy_table_educ_m$Var3 <- fct_relevel(svy_table_educ_m$Var3,
  "Enseignement 2ème et 3ème cycle (Licence et plus)", "Enseignement 1er cycle jusqu'à Bac +2 inclus",
  "Bac ou moins")
# Graph
svy_graph_education_m <- ggplot(svy_table_educ_m, aes(x = Var3, y = estimation, fill = estimation)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Education") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur Niveau d'étude de la mère
# Table de fréquences pondérées.
svy_csp_m_cadre <- subset(df3_pondMESURE, csp_m == "Cadres ou profession intellectuelle supérieure")
svy_csp_m_cadre <- svyciprop(~ surpoids, design = svy_csp_m_cadre, level = 0.90)
svy_csp_m_cadre_ic <- confint(svy_csp_m_cadre)  # Création d'un objet contenant les IC
svy_csp_m_cadre <- data.frame(estimation = svy_csp_m_cadre[1], ic_inf = svy_csp_m_cadre_ic[1],
  ic_sup = svy_csp_m_cadre_ic[2])
svy_csp_m_intermediaire <- subset(df3_pondMESURE,
  csp_m == "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)")  # On refait la même chose pour les autres catégories
svy_csp_m_intermediaire <- svyciprop(~ surpoids, design = svy_csp_m_intermediaire, level = 0.90)
svy_csp_m_intermediaire_ic <- confint(svy_csp_m_intermediaire)
svy_csp_m_intermediaire <- data.frame(estimation = svy_csp_m_intermediaire[1],
  ic_inf = svy_csp_m_intermediaire_ic[1], ic_sup = svy_csp_m_intermediaire_ic[2])
svy_csp_m_agri <- subset(df3_pondMESURE,
  csp_m == "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise")
svy_csp_m_agri <- svyciprop(~ surpoids, design = svy_csp_m_agri, level = 0.90)
svy_csp_m_agri_ic <- confint(svy_csp_m_agri)
svy_csp_m_agri <- data.frame(estimation = svy_csp_m_agri[1], ic_inf = svy_csp_m_agri_ic[1],
  ic_sup = svy_csp_m_agri_ic[2])
svy_csp_m_employe <- subset(df3_pondMESURE, csp_m == "Employés")
svy_csp_m_employe <- svyciprop(~ surpoids, design = svy_csp_m_employe, level = 0.90)
svy_csp_m_employe_ic <- confint(svy_csp_m_employe)
svy_csp_m_employe <- data.frame(estimation = svy_csp_m_employe[1], ic_inf = svy_csp_m_employe_ic[1],
  ic_sup = svy_csp_m_employe_ic[2])
svy_csp_m_ouvrier <- subset(df3_pondMESURE,
  csp_m == "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
svy_csp_m_ouvrier <- svyciprop(~ surpoids, design = svy_csp_m_ouvrier, level = 0.90)
svy_csp_m_ouvrier_ic <- confint(svy_csp_m_ouvrier)
svy_csp_m_ouvrier <- data.frame(estimation = svy_csp_m_ouvrier[1], ic_inf = svy_csp_m_ouvrier_ic[1],
  ic_sup = svy_csp_m_ouvrier_ic[2])
svy_table_csp_m <- as.data.frame(rbind(svy_csp_m_cadre, svy_csp_m_intermediaire, svy_csp_m_agri,
  svy_csp_m_employe, svy_csp_m_ouvrier))
svy_table_csp_m$Var3 <- c("Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")  # Ajout d'une colonne avec les labels pour chaque groupe
svy_table_csp_m$Var3 <- fct_relevel(svy_table_csp_m$Var3,
  "Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
# Graph
svy_graph_csp_m <- ggplot(svy_table_csp_m, aes(x = Var3, y = estimation, fill = estimation)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("CSP") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur Niveau de revenu EHII du foyer
# Table de fréquences pondérées.
svy_ehii5 <- subset(df3_pondMESURE, ehii_quintile == "quintile 5")
svy_ehii5 <- svyciprop(~ surpoids, design = svy_ehii5, level = 0.90)
svy_ehii5_ic <- confint(svy_ehii5)  # Création d'un objet contenant les IC
svy_ehii5 <- data.frame(estimation = svy_ehii5[1], ic_inf = svy_ehii5_ic[1], ic_sup = svy_ehii5_ic[2])
svy_ehii4 <- subset(df3_pondMESURE,
  ehii_quintile == "quintile 4")  # On refait la même chose pour les autres catégories
svy_ehii4 <- svyciprop(~ surpoids, design = svy_ehii4, level = 0.90)
svy_ehii4_ic <- confint(svy_ehii4)
svy_ehii4 <- data.frame(estimation = svy_ehii4[1], ic_inf = svy_ehii4_ic[1], ic_sup = svy_ehii4_ic[2])
svy_ehii3 <- subset(df3_pondMESURE, ehii_quintile == "quintile 3")
svy_ehii3 <- svyciprop(~ surpoids, design = svy_ehii3, level = 0.90)
svy_ehii3_ic <- confint(svy_ehii3)
svy_ehii3 <- data.frame(estimation = svy_ehii3[1], ic_inf = svy_ehii3_ic[1], ic_sup = svy_ehii3_ic[2])
svy_ehii2 <- subset(df3_pondMESURE, ehii_quintile == "quintile 2")
svy_ehii2 <- svyciprop(~ surpoids, design = svy_ehii2, level = 0.90)
svy_ehii2_ic <- confint(svy_ehii2)
svy_ehii2 <- data.frame(estimation = svy_ehii2[1], ic_inf = svy_ehii2_ic[1], ic_sup = svy_ehii2_ic[2])
svy_ehii1 <- subset(df3_pondMESURE, ehii_quintile == "quintile 1")
svy_ehii1 <- svyciprop(~ surpoids, design = svy_ehii1, level = 0.90)
svy_ehii1_ic <- confint(svy_ehii1)
svy_ehii1 <- data.frame(estimation = svy_ehii1[1], ic_inf = svy_ehii1_ic[1], ic_sup = svy_ehii1_ic[2])
svy_table_ehii <- as.data.frame(rbind(svy_ehii5, svy_ehii4, svy_ehii3, svy_ehii2, svy_ehii1))
svy_table_ehii$Var3 <- c("quintile 5", "quintile 4", "quintile 3", "quintile 2",
  "quintile 1")  # Ajout d'une colonne avec les labels pour chaque groupe
svy_table_ehii$Var3 <- fct_relevel(svy_table_ehii$Var3, "quintile 5", "quintile 4", "quintile 3",
  "quintile 2", "quintile 1")
# Graph
svy_graph_ehii <- ggplot(svy_table_ehii, aes(x = Var3, y = estimation, fill = estimation)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("EHII") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur Niveau de revenu "revenu total" du foyer
# Table de fréquences pondérées.
svy_revenu5 <- subset(df3_pondMESURE, revenu_declare_quin == "quintile 5")
svy_revenu5 <- svyciprop(~ surpoids, design = svy_revenu5, level = 0.90)
svy_revenu5_ic <- confint(svy_revenu5)  # Création d'un objet contenant les IC
svy_revenu5 <- data.frame(estimation = svy_revenu5[1], ic_inf = svy_revenu5_ic[1],
  ic_sup = svy_revenu5_ic[2])
svy_revenu4 <- subset(df3_pondMESURE,
  revenu_declare_quin == "quintile 4")  # On refait la même chose pour les autres catégories
svy_revenu4 <- svyciprop(~ surpoids, design = svy_revenu4, level = 0.90)
svy_revenu4_ic <- confint(svy_revenu4)
svy_revenu4 <- data.frame(estimation = svy_revenu4[1], ic_inf = svy_revenu4_ic[1],
  ic_sup = svy_revenu4_ic[2])
svy_revenu3 <- subset(df3_pondMESURE, revenu_declare_quin == "quintile 3")
svy_revenu3 <- svyciprop(~ surpoids, design = svy_revenu3, level = 0.90)
svy_revenu3_ic <- confint(svy_revenu3)
svy_revenu3 <- data.frame(estimation = svy_revenu3[1], ic_inf = svy_revenu3_ic[1],
  ic_sup = svy_revenu3_ic[2])
svy_revenu2 <- subset(df3_pondMESURE, revenu_declare_quin == "quintile 2")
svy_revenu2 <- svyciprop(~ surpoids, design = svy_revenu2, level = 0.90)
svy_revenu2_ic <- confint(svy_revenu2)
svy_revenu2 <- data.frame(estimation = svy_revenu2[1], ic_inf = svy_revenu2_ic[1],
  ic_sup = svy_revenu2_ic[2])
svy_revenu1 <- subset(df3_pondMESURE, revenu_declare_quin == "quintile 1")
svy_revenu1 <- svyciprop(~ surpoids, design = svy_revenu1, level = 0.90)
svy_revenu1_ic <- confint(svy_revenu1)
svy_revenu1 <- data.frame(estimation = svy_revenu1[1], ic_inf = svy_revenu1_ic[1],
  ic_sup = svy_revenu1_ic[2])
svy_table_revenu <- as.data.frame(rbind(svy_revenu5, svy_revenu4, svy_revenu3, svy_revenu2, svy_revenu1))
svy_table_revenu$Var3 <- c("quintile 5", "quintile 4", "quintile 3", "quintile 2",
  "quintile 1")  # Ajout d'une colonne avec les labels pour chaque groupe
svy_table_revenu$Var3 <- fct_relevel(svy_table_revenu$Var3, "quintile 5", "quintile 4", "quintile 3",
  "quintile 2", "quintile 1")
# Graph
svy_graph_revenu <- ggplot(svy_table_revenu, aes(x = Var3, y = estimation, fill = estimation)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Revenu par unité de consommation") + ylab("")

# Combiner l'ensemble des graphs
ggarrange(svy_graph_migration, svy_graph_education_m, svy_graph_csp_m, svy_graph_ehii, ncol=2,
  nrow=2)  # Avec l'EHII
ggarrange(svy_graph_migration, svy_graph_education_m, svy_graph_csp_m, svy_graph_revenu, ncol=2,
  nrow=2)  # Avec le revenu par unité de consommation

## Graphiques sans pondération et sans imputation multiple ----

# Préparation du jeu de donnée pour le graph #Indicateur statut migratoire
df_migration <- as.data.frame(table(df3$migration2_m, df3$surpoids))
ic_migration_maj <- filter(df_migration, Var1=="Population majoritaire")
ic_migration_maj <- BinomCI(ic_migration_maj[2,3], sum(ic_migration_maj$Freq))
ic_migration_descendant <- filter(df_migration, Var1=="Descendants d'immigrés")
ic_migration_descendant <- BinomCI(ic_migration_descendant[2,3], sum(ic_migration_descendant$Freq))
ic_migration_immigrant <- filter(df_migration, Var1=="Immigrés")
ic_migration_immigrant <- BinomCI(ic_migration_immigrant[2,3], sum(ic_migration_immigrant$Freq))
table_migration <- as.data.frame(rbind(ic_migration_maj, ic_migration_descendant, ic_migration_immigrant))
table_migration$Var3 <- c("Population majoritaire", "Descendants d'immigrés",
  "Immigrés")  # Ajout d'une colonne avec les labels pour chaque groupe
table_migration$Var3 <- fct_relevel(table_migration$Var3, "Population majoritaire",
  "Descendants d'immigrés", "Immigrés")
# Graph
graph_migration <- ggplot(table_migration, aes(x = Var3, y = est, fill = est)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = lwr.ci, ymax = upr.ci), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Migration history") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur Niveau d'étude de la mère
df_educ_m <- as.data.frame(table(df3$educ_m, df3$surpoids))
ic_educ_bac2 <- filter(df_educ_m, Var1=="Enseignement 2ème et 3ème cycle (Licence et plus)")
ic_educ_bac2 <- BinomCI(ic_educ_bac2[2,3], sum(ic_educ_bac2$Freq))
ic_educ_bac <- filter(df_educ_m, Var1=="Enseignement 1er cycle jusqu'à Bac +2 inclus")
ic_educ_bac <- BinomCI(ic_educ_bac[2,3], sum(ic_educ_bac$Freq))
ic_educ_MoinsBac <- filter(df_educ_m, Var1=="Bac ou moins")
ic_educ_MoinsBac <- BinomCI(ic_educ_MoinsBac[2,3], sum(ic_educ_MoinsBac$Freq))
table_educ <- as.data.frame(rbind(ic_educ_bac2, ic_educ_bac, ic_educ_MoinsBac))
table_educ$Var3 <- c("Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus",
  "Bac ou moins")  # Ajout d'une colonne avec les labels pour chaque groupe
table_educ$Var3 <- fct_relevel(table_educ$Var3, "Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus", "Bac ou moins")
# Graph
graph_educ <- ggplot(table_educ, aes(x = Var3, y = est, fill = est)) + geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = lwr.ci, ymax = upr.ci), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Education level") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur CSP
df_csp_m <- as.data.frame(table(df3$csp_m, df3$surpoids))
ic_csp_cadre <- filter(df_csp_m, Var1=="Cadres ou profession intellectuelle supérieure")
ic_csp_cadre <- BinomCI(ic_csp_cadre[2,3], sum(ic_csp_cadre$Freq))
ic_csp_intermediaire <- filter(df_csp_m,
  Var1=="Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)")
ic_csp_intermediaire <- BinomCI(ic_csp_intermediaire[2,3], sum(ic_csp_intermediaire$Freq))
ic_csp_agri <- filter(df_csp_m,
  Var1=="Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise")
ic_csp_agri <- BinomCI(ic_csp_agri[2,3], sum(ic_csp_agri$Freq))
ic_csp_employe <- filter(df_csp_m, Var1=="Employés")
ic_csp_employe <- BinomCI(ic_csp_employe[2,3], sum(ic_csp_employe$Freq))
ic_csp_ouvrier_etudiant <- filter(df_csp_m,
  Var1=="Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
ic_csp_ouvrier_etudiant <- BinomCI(ic_csp_ouvrier_etudiant[2,3], sum(ic_csp_ouvrier_etudiant$Freq))
table_csp <- as.data.frame(rbind(ic_csp_cadre, ic_csp_intermediaire, ic_csp_agri, ic_csp_employe,
  ic_csp_ouvrier_etudiant))
table_csp$Var3 <- c("Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")  # Ajout d'une colonne avec les labels pour chaque groupe
table_csp$Var3 <- fct_relevel(table_csp$Var3, "Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
# Graph
graph_csp <- ggplot(table_csp, aes(x = Var3, y = est, fill = est)) + geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = lwr.ci, ymax = upr.ci), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Occupational status") + ylab("")

# Préparation du jeu de donnée pour le graph #Indicateur CSP
df_ehii_quintile <- as.data.frame(table(df3$ehii_quintile, df3$surpoids))
ic_ehii5 <- filter(df_ehii_quintile, Var1=="quintile 5")
ic_ehii5 <- BinomCI(ic_ehii5[2,3], sum(ic_ehii5$Freq))
ic_ehii4 <- filter(df_ehii_quintile, Var1=="quintile 4")
ic_ehii4 <- BinomCI(ic_ehii4[2,3], sum(ic_ehii4$Freq))
ic_ehii3 <- filter(df_ehii_quintile, Var1=="quintile 3")
ic_ehii3 <- BinomCI(ic_ehii3[2,3], sum(ic_ehii3$Freq))
ic_ehii2 <- filter(df_ehii_quintile, Var1=="quintile 2")
ic_ehii2 <- BinomCI(ic_ehii2[2,3], sum(ic_ehii2$Freq))
ic_ehii1 <- filter(df_ehii_quintile, Var1=="quintile 1")
ic_ehii1 <- BinomCI(ic_ehii1[2,3], sum(ic_ehii1$Freq))
table_ehii <- as.data.frame(rbind(ic_ehii5, ic_ehii4, ic_ehii3, ic_ehii2, ic_ehii1))
table_ehii$Var3 <- c("quintile 5", "quintile 4", "quintile 3", "quintile 2",
  "quintile 1")  # Ajout d'une colonne avec les labels pour chaque groupe
table_ehii$Var3 <- fct_relevel(table_ehii$Var3, "quintile 5", "quintile 4", "quintile 3", "quintile 2",
  "quintile 1")
# Graph
graph_ehii <- ggplot(table_ehii, aes(x = Var3, y = est, fill = est)) + geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = lwr.ci, ymax = upr.ci), position = position_dodge(0.9), width = 0.2) +
  scale_y_continuous(labels = percent, limits = c(0, 0.21)) +
  theme_bw() +
  theme(legend.position = "none", text = element_text(size = 20),
    axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Household income level") + ylab("")

# Combiner l'ensemble des graphs
ggarrange(graph_migration, graph_educ, graph_csp, graph_ehii, ncol=2, nrow=2)

## Graphiques poster ----

# Graphique des indicateurs par âge.
# Sans Pondération
graph_m3_migration <- fonction_distribution_graph(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire maternel")
graph_m3_education <- fonction_distribution_graph(df3$statut_ponderal2, df3$educ_m_sl,
  "Niveau d'étude mère")
graph_m3_csp <- fonction_distribution_graph(df3$statut_ponderal2, df3$csp_m_sl, "Catégorie socio-professionnelle maternelle")
graph_m3_revenu <- fonction_distribution_graph(df3$statut_ponderal2, df3$revenu_declare_quin,
  "Niveau de revenu")
grid.arrange(graph_m3_migration, graph_m3_education, graph_m3_csp, graph_m3_revenu, ncol=2, nrow=2)

# Avec pondérations initiales
graph_m3_migration_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire de la mère", df3$pond3) + theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_education_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$educ_m_sl,
  "Niveau d'étude de la mère", df3$pond3) + theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_csp_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$csp_m_sl,
  "Catégorie socio-professionnelle maternelle", df3$pond3) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_revenu_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$revenu_declare_quin,
  "Niveau de revenu déclaré du ménage", df3$pond3) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_pays_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère", df3$pond3) + theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))

# Avec nouvelles pondérations
graph_m3_migration_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire de la mère", df3$pondMESURE3A) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_education_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$educ_m_sl,
  "Niveau d'étude de la mère", df3$pondMESURE3A) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_csp_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$csp_m_sl,
  "Catégorie socio-professionnelle maternelle", df3$pondMESURE3A) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_revenu_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$revenu_declare_quin,
  "Niveau de revenu déclaré du ménage", df3$pondMESURE3A) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_pays_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère", df3$pondMESURE3A) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
  panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
# Meme chose mais sans l'arrière plan bleu
graph_m3_migration_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire de la mère", df3$pondMESURE3A) + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_education_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$educ_m_sl,
  "Niveau d'étude de la mère", df3$pondMESURE3A) + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_csp_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$csp_m_sl,
  "Catégorie socio-professionnelle maternelle", df3$pondMESURE3A) +
  theme(panel.grid.major.x = element_blank()) + scale_fill_manual(values=c("#7d2358", "#57765f",
  "#399a9d"))
graph_m3_revenu_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$revenu_declare_quin,
  "Niveau de revenu déclaré du ménage", df3$pondMESURE3A) +
  theme(panel.grid.major.x = element_blank()) + scale_fill_manual(values=c("#7d2358", "#57765f",
  "#399a9d"))
graph_m3_pays_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère", df3$pondMESURE3A) + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
# Meme chose mais sans l'arrière plan bleu et sans les pondération
graph_m3_migration <- fonction_distribution_graph(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire de la mère") + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_education <- fonction_distribution_graph(df3$statut_ponderal2, df3$educ_m_sl,
  "Niveau d'étude de la mère") + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_csp <- fonction_distribution_graph(df3$statut_ponderal2, df3$csp_m_sl,
  "Catégorie socio-professionnelle maternelle") + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_revenu <- fonction_distribution_graph(df3$statut_ponderal2, df3$ehii_quintile,
  "Niveau de revenu du ménage (EHII)") + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))
graph_m3_pays <- fonction_distribution_graph(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère") + theme(panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))

## Autres graphiques ----

## Graphique prévalences globale avec et sans pondération
# Création du data frame
prev3 <- as.data.frame(prop.table(table(df3$statut_ponderal2))*100)
prev5 <- as.data.frame(prop.table(table(df5$statut_ponderal2))*100)
prev7 <- as.data.frame(prop.table(table(df7$statut_ponderal2))*100)
prev3_pond <- as.data.frame(prop.table(wtd.table(df3$statut_ponderal2, weights = df3$pond3))*100)
prev5_pond <- as.data.frame(prop.table(wtd.table(df5$statut_ponderal2, weights = df5$pond5))*100)
prev7_pond <- as.data.frame(prop.table(wtd.table(df7$statut_ponderal2, weights = df7$pond7))*100)
prev3_pond2 <- as.data.frame(prop.table(wtd.table(df3$statut_ponderal2, weights = df3$pondMESURE3A))*100)
prev5_pond2 <- as.data.frame(prop.table(wtd.table(df5$statut_ponderal2, weights = df5$pondMESURE5A))*100)
prev7_pond2 <- as.data.frame(prop.table(wtd.table(df7$statut_ponderal2, weights = df7$pondMESURE7A))*100)
prev3$Var2 <- rep("3,5 ans",3)
prev3$Pond <- rep("Non Pondéré",3)
prev5$Var2 <- rep("5 ans",3)
prev5$Pond <- rep("Non Pondéré",3)
prev7$Var2 <- rep("7,5 ans",3)
prev7$Pond <- rep("Non Pondéré",3)
prev9$Var2 <- rep("9 ans",3)
prev9$Pond <- rep("Non Pondéré",3)
prev3_pond$Var2 <- rep("3,5 ans",3)
prev3_pond$Pond <- rep("Pondéré",3)
prev5_pond$Var2 <- rep("5 ans",3)
prev5_pond$Pond <- rep("Pondéré",3)
prev7_pond$Var2 <- rep("7,5 ans",3)
prev7_pond$Pond <- rep("Pondéré",3)
prev3_pond2$Var2 <- rep("3,5 ans",3)
prev3_pond2$Pond <- rep("Pondéré 2",3)
prev5_pond2$Var2 <- rep("5 ans",3)
prev5_pond2$Pond <- rep("Pondéré 2",3)
prev7_pond2$Var2 <- rep("7,5 ans",3)
prev7_pond2$Pond <- rep("Pondéré 2",3)
prev <- rbind(prev3, prev5, prev7, prev3_pond2, prev5_pond2, prev7_pond2)
# Création du graph
prev_graph <- ggplot(prev, aes(x=Var2, y=Freq, fill=str_wrap(Var1,20))) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_hue(c=45, l=80) +
  scale_y_continuous(labels = percent) +
  geom_text(aes(label=round(Freq, 1)), position = position_fill(vjust= 0.5), color = "white") +
  ggtitle("Prévalences globales") +
  facet_grid(cols = vars(Pond)) +
  guides(fill=guide_legend(title=" ")) +
  theme(plot.background = element_rect(fill = "#cfe9eb"),
    panel.background = element_rect(fill = "#cfe9eb"), panel.grid.major.x = element_blank()) +
  scale_fill_manual(values=c("#7d2358", "#57765f", "#399a9d"))

# Pour les graphs pondérés, utiliser ces lignes à la place

## Graphique prévalences globale très détaillée avec et sans pondération
# Création du data frame
prev3 <- as.data.frame(prop.table(table(df3$statut_ponderal_detail_plus))*100)
prev5 <- as.data.frame(prop.table(table(df5$statut_ponderal_detail_plus))*100)
prev7 <- as.data.frame(prop.table(table(df7$statut_ponderal_detail_plus))*100)
prev3_pond <- as.data.frame(prop.table(wtd.table(df3$statut_ponderal_detail_plus, weights = df3$pond3))*100)
prev5_pond <- as.data.frame(prop.table(wtd.table(df5$statut_ponderal_detail_plus, weights = df5$pond5))*100)
prev7_pond <- as.data.frame(prop.table(wtd.table(df7$statut_ponderal_detail_plus, weights = df7$pond7))*100)
prev3_pond2 <- as.data.frame(prop.table(wtd.table(df3$statut_ponderal_detail_plus,
  weights = df3$pondMESURE3A))*100)
prev5_pond2 <- as.data.frame(prop.table(wtd.table(df5$statut_ponderal_detail_plus,
  weights = df5$pondMESURE5A))*100)
prev7_pond2 <- as.data.frame(prop.table(wtd.table(df7$statut_ponderal_detail_plus,
  weights = df7$pondMESURE7A))*100)
prev3$Var2 <- rep("3,5 ans",5)
prev3$Pond <- rep("Non Pondéré",5)
prev5$Var2 <- rep("5 ans",5)
prev5$Pond <- rep("Non Pondéré",5)
prev7$Var2 <- rep("7,5 ans",5)
prev7$Pond <- rep("Non Pondéré",5)
prev3_pond$Var2 <- rep("3,5 ans",5)
prev3_pond$Pond <- rep("Pondéré",5)
prev5_pond$Var2 <- rep("5 ans",5)
prev5_pond$Pond <- rep("Pondéré",5)
prev7_pond$Var2 <- rep("7,5 ans",5)
prev7_pond$Pond <- rep("Pondéré",5)
prev3_pond2$Var2 <- rep("3,5 ans",5)
prev3_pond2$Pond <- rep("Pondéré 2",5)
prev5_pond2$Var2 <- rep("5 ans",5)
prev5_pond2$Pond <- rep("Pondéré 2",5)
prev7_pond2$Var2 <- rep("7,5 ans",5)
prev7_pond2$Pond <- rep("Pondéré 2",5)
prev <- rbind(prev3, prev5, prev7, prev3_pond2, prev5_pond2, prev7_pond2)
# Création du graph
prev_graph <- ggplot(prev, aes(x=Var2, y=Freq, fill=str_wrap(Var1,20))) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_hue(c=45, l=80) +
  scale_y_continuous(labels = percent) +
  geom_text(aes(label=round(Freq, 2)), position = position_fill(vjust= 0.5), color = "white") +
  ggtitle("Prévalences globales") +
  facet_grid(cols = vars(Pond)) +
  guides(fill=guide_legend(title=" "))

# Pour modifier les graphiques il faut donc modifier ces fonctions

# Même chose pour le père
graph_m3p_migration_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration2_p,
  "Statut migratoire du père", df3$pond3)
graph_m3p_education_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$educ_p_sl,
  "Niveau d'étude du père", df3$pond3)
graph_m3p_csp_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$csp_p_sl,
  "CSP  du père", df3$pond3)
graph_m3p_revenu_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$ehii_quintile,
  "Niveau de revenu (EHII) du foyer", df3$pond3)
graph_m3p_pays_pond <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_p,
  "Pays de naissance du père", df3$pond3)

# Statut migratoire de la mère - Non pondéré
graph_migration_m3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$migration_m,
  "Statut migratoire maternel - Statut pondéral à 3,5 ans (Sans pondération)")
graph_migration_m5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$migration_m,
  "Statut migratoire maternel - Statut pondéral à 5 ans (Sans pondération)")
graph_migration_m7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$migration_m,
  "Statut migratoire maternel - Statut pondéral à 7,5 ans (Sans pondération)")
graph_migration_m9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$migration_m,
  "Statut migratoire maternel - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_migration_m3, graph_migration_m5, graph_migration_m7, graph_migration_m9, ncol=2, nrow=2)
# Statut migratoire  de la mère - Pondéré
graph_migration_m3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration_m,
  "Statut migratoire maternel - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_migration_m5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$migration_m,
  "Statut migratoire maternel - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_migration_m7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$migration_m,
  "Statut migratoire maternel - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_migration_m9 <- fonction_distribution_graph_pond(df9$statut_ponderal2, df9$migration_m,
  "Statut migratoire maternel - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_migration_m3, graph_migration_m5, graph_migration_m7, graph_migration_m9, ncol=2, nrow=2)
# Statut migratoire 2 de la mère - Non pondéré
graph_migration_m3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 3,5 ans (Sans pondération)")
graph_migration_m5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 5 ans (Sans pondération)")
graph_migration_m7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 7,5 ans (Sans pondération)")
graph_migration_m9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_migration_m3, graph_migration_m5, graph_migration_m7, graph_migration_m9, ncol=2, nrow=2)
# Statut migratoire 2  de la mère - Pondéré
graph_migration_m3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_migration_m5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_migration_m7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_migration_m9 <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$migration2_m,
  "Statut migratoire maternel - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_migration_m3, graph_migration_m5, graph_migration_m7, graph_migration_m9, ncol=2, nrow=2)
# Statut migratoire 2 du père - Non pondéré
graph_migration_p3 <- fonction_distribution_graph(df3$statut_ponderal, df3$migration2_p, " ")
graph_migration_p5 <- fonction_distribution_graph(df5$statut_ponderal, df5$migration2_p, " ")
graph_migration_p7 <- fonction_distribution_graph(df7$statut_ponderal, df7$migration2_p, " ")
graph_migration_p9 <- fonction_distribution_graph(df9$statut_ponderal, df9$migration2_p, " ")
grid.arrange(graph_migration_p3, graph_migration_p5, graph_migration_p7, graph_migration_p9, ncol=2, nrow=2)
# Statut migratoire 2  du père - Pondéré
graph_migration_p3 <- fonction_distribution_graph_pond(df3$statut_ponderal, df3$migration2_p, " ",
  df3$pond3)
graph_migration_p5 <- fonction_distribution_graph_pond(df5$statut_ponderal, df5$migration2_p, " ",
  df5$pond5)
graph_migration_p7 <- fonction_distribution_graph_pond(df7$statut_ponderal, df7$migration2_p, " ",
  df7$pond7)
graph_migration_p9 <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$migration2_p, " ",
  df9$pond9)
grid.arrange(graph_migration_p3, graph_migration_p5, graph_migration_p7, graph_migration_p9, ncol=2, nrow=2)

# Pays d'origine de la mère - Non pondéré
graph_pays_m3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 3,5 ans (Sans pondération)")
graph_pays_m5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 5 ans (Sans pondération)")
graph_pays_m7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 7,5 ans (Sans pondération)")
graph_pays_m9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_pays_m3, graph_pays_m5, graph_pays_m7, graph_pays_m9, ncol=2, nrow=2)
# Pays d'origine  de la mère - Pondéré
graph_pays_m3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_pays_m5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_pays_m7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_pays_m9 <- fonction_distribution_graph_pond(df9$statut_ponderal2, df9$pays_m,
  "Pays de naissance de la mère - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_pays_m3, graph_pays_m5, graph_pays_m7, graph_pays_m9, ncol=2, nrow=2)
# Pays d'origine du père - Non pondéré
graph_pays_p3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$pays_p, " ")
graph_pays_p5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$pays_p, " ")
graph_pays_p7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$pays_p, " ")
graph_pays_p9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$pays_p, " ")
grid.arrange(graph_pays_p3, graph_pays_p5, graph_pays_p7, graph_pays_p9, ncol=2, nrow=2)
# Pays d'origine  de la mère - Pondéré
graph_pays_p3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$pays_p, " ", df3$pond3)
graph_pays_p5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$pays_p, " ", df5$pond5)
graph_pays_p7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$pays_p, " ", df7$pond7)
graph_pays_p9 <- fonction_distribution_graph_pond(df9$statut_ponderal2, df9$pays_p, " ", df9$pond9)
grid.arrange(graph_pays_p3, graph_pays_p5, graph_pays_p7, graph_pays_p9, ncol=2, nrow=2)

# Niveau d'étude de la mère - Non pondéré
graph_educ_m3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 3,5 ans (Sans pondération)")
graph_educ_m5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 5 ans (Sans pondération)")
graph_educ_m7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 7,5 ans (Sans pondération)")
graph_educ_m9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_educ_m3, graph_educ_m5, graph_educ_m7, graph_educ_m9, ncol=2, nrow=2)
# Niveau d'étude de la mère - Pondéré
graph_educ_m3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_educ_m5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_educ_m7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_educ_m9 <- fonction_distribution_graph_pond(df9$statut_ponderal2, df9$educ_m,
  "Niveau d'étude de la mère - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_educ_m3, graph_educ_m5, graph_educ_m7, graph_educ_m9, ncol=2, nrow=2)
graph_educ_m3_test <- fonction_distribution_graph(df3$statut_ponderal, df3$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 3,5 ans (Sans pondération)")
graph_educ_m5_test <- fonction_distribution_graph(df5$statut_ponderal, df5$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 5 ans (Sans pondération)")
graph_educ_m7_test <- fonction_distribution_graph(df7$statut_ponderal, df7$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 7,5 ans (Sans pondération)")
graph_educ_m9_test <- fonction_distribution_graph(df9$statut_ponderal, df9$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_educ_m3_test, graph_educ_m5_test, graph_educ_m7_test, graph_educ_m9_test, ncol=2, nrow=2)
graph_educ_m3_test <- fonction_distribution_graph_pond(df3$statut_ponderal, df3$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_educ_m5_test <- fonction_distribution_graph_pond(df5$statut_ponderal, df5$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_educ_m7_test <- fonction_distribution_graph_pond(df7$statut_ponderal, df7$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_educ_m9_test <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$educ_m_test,
  "Niveau d'étude de la mère - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_educ_m3_test, graph_educ_m5_test, graph_educ_m7_test, graph_educ_m9_test, ncol=2, nrow=2)
# Niveau d'étude du père - Non pondéré
graph_educ_p3 <- fonction_distribution_graph(df3$statut_ponderal, df3$educ_p, " ")
graph_educ_p5 <- fonction_distribution_graph(df5$statut_ponderal, df5$educ_p, " ")
graph_educ_p7 <- fonction_distribution_graph(df7$statut_ponderal, df7$educ_p, " ")
graph_educ_p9 <- fonction_distribution_graph(df9$statut_ponderal, df9$educ_p, " ")
grid.arrange(graph_educ_p3, graph_educ_p5, graph_educ_p7, graph_educ_p9, ncol=2, nrow=2)
# Niveau d'étude du père - Pondéré
graph_educ_p3 <- fonction_distribution_graph_pond(df3$statut_ponderal, df3$educ_p, " ", df3$pond3)
graph_educ_p5 <- fonction_distribution_graph_pond(df5$statut_ponderal, df5$educ_p, " ", df5$pond5)
graph_educ_p7 <- fonction_distribution_graph_pond(df7$statut_ponderal, df7$educ_p, " ", df7$pond7)
graph_educ_p9 <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$educ_p, " ", df9$pond9)
grid.arrange(graph_educ_p3, graph_educ_p5, graph_educ_p7, graph_educ_p9, ncol=2, nrow=2)

# Catégorie socio-professionnelle maternelle - Non pondéré
graph_csp_M3 <- fonction_distribution_graph(df3$statut_ponderal, df3$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 3,5 ans (Sans pondération)")
graph_csp_M5 <- fonction_distribution_graph(df5$statut_ponderal, df5$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 5 ans (Sans pondération)")
graph_csp_M7 <- fonction_distribution_graph(df7$statut_ponderal, df7$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 7,5 ans (Sans pondération)")
graph_csp_M9 <- fonction_distribution_graph(df9$statut_ponderal, df9$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_csp_M3, graph_csp_M5, graph_csp_M7, graph_csp_M9, ncol=2, nrow=2)
# Catégorie socio-professionnelle maternelle - Pondéré
graph_csp_M3 <- fonction_distribution_graph_pond(df3$statut_ponderal, df3$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_csp_M5 <- fonction_distribution_graph_pond(df5$statut_ponderal, df5$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_csp_M7 <- fonction_distribution_graph_pond(df7$statut_ponderal, df7$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_csp_M9 <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$csp_m,
  "Catégorie socio-professionnelle maternelle - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_csp_M3, graph_csp_M5, graph_csp_M7, graph_csp_M9, ncol=2, nrow=2)
# Catégorie socio-professionnelle paternelle - Non pondéré
graph_csp_P3 <- fonction_distribution_graph(df3$statut_ponderal, df3$csp_p, " ")
graph_csp_P5 <- fonction_distribution_graph(df5$statut_ponderal, df5$csp_p, " ")
graph_csp_P7 <- fonction_distribution_graph(df7$statut_ponderal, df7$csp_p, " ")
graph_csp_P9 <- fonction_distribution_graph(df9$statut_ponderal, df9$csp_p, " ")
grid.arrange(graph_csp_P3, graph_csp_P5, graph_csp_P7, graph_csp_P9, ncol=2, nrow=2)
# Catégorie socio-professionnelle paternelle - Pondéré
graph_csp_P3 <- fonction_distribution_graph_pond(df3$statut_ponderal, df3$csp_p, " ", df3$pond3)
graph_csp_P5 <- fonction_distribution_graph_pond(df5$statut_ponderal, df5$csp_p, " ", df5$pond5)
graph_csp_P7 <- fonction_distribution_graph_pond(df7$statut_ponderal, df7$csp_p, " ", df7$pond7)
graph_csp_P9 <- fonction_distribution_graph_pond(df9$statut_ponderal, df9$csp_p, " ", df9$pond9)
grid.arrange(graph_csp_P3, graph_csp_P5, graph_csp_P7, graph_csp_P9, ncol=2, nrow=2)

# Niveau de revenu du ménage
# Quintiles de revenu (EHII) - Non pondéré
fonction_n(df9$statut_ponderal, df9$ehii_quintile)
graph_ehii_quintile_3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 3,5 ans (Sans pondération)")
graph_ehii_quintile_5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 5 ans (Sans pondération)")
graph_ehii_quintile_7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 7,5 ans (Sans pondération)")
graph_ehii_quintile_9 <- fonction_distribution_graph(df9$statut_ponderal2, df9$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_ehii_quintile_3, graph_ehii_quintile_5, graph_ehii_quintile_7, graph_ehii_quintile_9,
  ncol=2, nrow=2)
# Quintiles de revenu (EHII) - Pondéré
graph_ehii_quintile_3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 3,5 ans (Avec pondération)", df3$pond3)
graph_ehii_quintile_5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_ehii_quintile_7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_ehii_quintile_9 <- fonction_distribution_graph_pond(df9$statut_ponderal2, df9$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_ehii_quintile_3, graph_ehii_quintile_5, graph_ehii_quintile_7, graph_ehii_quintile_9,
  ncol=2, nrow=2)
# Quintiles de revenu (EHII) - Avec les nouvelles pondérations
graph_ehii_quintile_3 <- fonction_distribution_graph_pond(df3$statut_ponderal2, df3$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 3,5 ans (Avec pondération)", df3$pondMESURE3A)
graph_ehii_quintile_5 <- fonction_distribution_graph_pond(df5$statut_ponderal2, df5$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 5 ans (Avec pondération)", df5$pondMESURE5A)
graph_ehii_quintile_7 <- fonction_distribution_graph_pond(df7$statut_ponderal2, df7$ehii_quintile,
  "Quintiles de revenu (EHII) - Statut pondéral à 7,5 ans (Avec pondération)", df7$pondMESURE7A)
grid.arrange(graph_ehii_quintile_3, graph_ehii_quintile_5, graph_ehii_quintile_7, ncol=2, nrow=2)
# Revenu déclaré (revenu par unité de consommation du ménage) - Non Pondéré
graph_revenu_declare_quin_3 <- fonction_distribution_graph(df3$statut_ponderal2,
  df3$revenu_declare_quin, "Quintiles de revenu déclaré - Statut pondéral à 3,5 ans (Sans pondération)")
graph_revenu_declare_quin_5 <- fonction_distribution_graph(df5$statut_ponderal2,
  df5$revenu_declare_quin, "Quintiles de revenu déclaré - Statut pondéral à 5 ans (Sans pondération)")
graph_revenu_declare_quin_7 <- fonction_distribution_graph(df7$statut_ponderal2,
  df7$revenu_declare_quin, "Quintiles de revenu déclaré - Statut pondéral à 7,5 ans (Sans pondération)")
graph_revenu_declare_quin_9 <- fonction_distribution_graph(df9$statut_ponderal2,
  df9$revenu_declare_quin, "Quintiles de revenu déclaré - Statut pondéral à 9 ans (Sans pondération)")
grid.arrange(graph_revenu_declare_quin_3, graph_revenu_declare_quin_5, graph_revenu_declare_quin_7,
  graph_revenu_declare_quin_9, ncol=2, nrow=2)
# Revenu déclaré (revenu par unité de consommation du ménage) - Pondéré
graph_revenu_declare_quin_3 <- fonction_distribution_graph_pond(df3$statut_ponderal2,
  df3$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 3,5 ans  (Avec pondération)", df3$pond3)
graph_revenu_declare_quin_5 <- fonction_distribution_graph_pond(df5$statut_ponderal2,
  df5$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 5 ans (Avec pondération)", df5$pond5)
graph_revenu_declare_quin_7 <- fonction_distribution_graph_pond(df7$statut_ponderal2,
  df7$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 7,5 ans (Avec pondération)", df7$pond7)
graph_revenu_declare_quin_9 <- fonction_distribution_graph_pond(df9$statut_ponderal2,
  df9$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 9 ans (Avec pondération)", df9$pond9)
grid.arrange(graph_revenu_declare_quin_3, graph_revenu_declare_quin_5, graph_revenu_declare_quin_7,
  graph_revenu_declare_quin_9, ncol=2, nrow=2)
# Revenu déclaré (revenu par unité de consommation du ménage) - Avec les nouvelles pondérations
graph_revenu_declare_quin_3 <- fonction_distribution_graph_pond(df3$statut_ponderal2,
  df3$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 3,5 ans  (Avec pondération)", df3$pondMESURE3A)
graph_revenu_declare_quin_5 <- fonction_distribution_graph_pond(df5$statut_ponderal2,
  df5$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 5 ans (Avec pondération)", df5$pondMESURE5A)
graph_revenu_declare_quin_7 <- fonction_distribution_graph_pond(df7$statut_ponderal2,
  df7$revenu_declare_quin,
  "Quintiles de revenu déclaré - Statut pondéral à 7,5 ans (Avec pondération)", df7$pondMESURE7A)
grid.arrange(graph_revenu_declare_quin_3, graph_revenu_declare_quin_5, graph_revenu_declare_quin_7,
  ncol=2, nrow=2)

# Monoparentalité - Non Pondéré
graph_mere_seule_3 <- fonction_distribution_graph(df3$statut_ponderal2, df3$mere_seule,
  "Mere_seule - Statut pondéral à 3,5 ans (Sans pondération)")
graph_mere_seule_5 <- fonction_distribution_graph(df5$statut_ponderal2, df5$mere_seule,
  "Mere_seule - Statut pondéral à 5 ans (Sans pondération)")
graph_mere_seule_7 <- fonction_distribution_graph(df7$statut_ponderal2, df7$mere_seule,
  "Mere_seule - Statut pondéral à 7,5 ans (Sans pondération)")
grid.arrange(graph_mere_seule_3, graph_mere_seule_5, graph_mere_seule_7, ncol=3, nrow=1)

# Ligne pour obtenir les n
tbl_summary(df9, by = statut_ponderal,  include = revenu_declare_quin) %>%
  modify_caption("(N = {N})") %>% add_n() %>% add_p()

# Tests ----

## Tests du χ² ----

# Chi2 Statut migratoire mère - 3 ans
prop.test(table(df3$statut_ponderal=="surpoids", df3$migration2_m=="Immigrés"), correct = FALSE)
t <- table(df3$statut_ponderal=="surpoids", df3$migration2_m)  # construction d'une table avec les données
t <- t[,-1]
prop.test(t, correct = FALSE)

t <- table(df3$statut_ponderal=="surpoids", df3$migration2_m)  # construction d'une table avec les données
t <- t[,-3]
prop.test(t, correct = FALSE)
t <- table(df3$statut_ponderal=="surpoids", df3$migration2_m)  # construction d'une table avec les données
t <- t[,-1]
prop.test(t, correct = FALSE)
t

sum(t)

## Intervalle de confiance ----

### IC globaux Non pondéré ----

# IC à ajouter dans le tableau descriptif de l'article

# Compter le nombre de personnes dans chaque catégorie pour la variable statut_ponderal
count <- table(df3$surpoids)
# Calculer la proportion et l'intervalle de confiance à 95% pour chaque catégorie
for (i in seq_along(count)) {
  cat <- names(count)[i]
  prop <- prop.test(count[i], sum(count))$estimate
  conf.int <- prop.test(count[i], sum(count))$conf.int
  cat("\nProportion de personnes en", cat, ":", prop)
  cat("\nIntervalle de confiance à 95% :", conf.int, "\n")}

### IC globaux Pondéré ----

# IC à ajouter dans le tableau descriptif de l'article

svyciprop(~I(surpoids == "Est en situation de surpoids"), df3_pondMESURE, method = "likelihood", level=0.90)
svyciprop(~I(surpoids == "N'est pas en situation de surpoids"), df3_pondMESURE, method = "likelihood",
  level=0.90)

### IC par catégorie ----

# IC Statut pondéral par catégorie # Non pondéré
# Compter le nombre de personnes dans chaque catégorie pour le déterminant et le statut_ponderal
count <- table(df3$migration2_m, df3$surpoids)
# Calculer la proportion et l'intervalle de confiance à 95% pour chaque catégorie
for (i in unique(df3$migration2_m)) {
  cat("\n--------\nDeterminant:", i)
  for (j in unique(df3$surpoids)) {
    prop <- prop.test(count[i, j], sum(count[i, ]))$estimate
    conf.int <- prop.test(count[i, j], sum(count[i, ]))$conf.int
    cat("\nStatut pondéral:", j, "\nProportion :", prop, "\nIntervalle de confiance à 95% :", conf.int)}}

# IC pondéré statut pondéral par catégories  #Pondéré
svyciprop(~I(statut_ponderal == "surpoids"),
  design=subset(t3,migration2_m=="generation1"),method="beta", level=0.90)
svyciprop(~I(statut_ponderal == "surpoids"),
  design=subset(t3,migration2_m=="generation2"),method="beta", level=0.90)
svyciprop(~I(statut_ponderal == "surpoids"), design=subset(t3,migration2_m=="français"),method="beta",
  level=0.90)

# Carte des prévalences ----

## Régions 2014 - Sans pondération ----

# Création de la table avec les prévalences
# Regroupement des enfants par région et création d'une variable de prévalence du surpoids par région
df3_par_region <- df3 %>% group_by(region)  # Regroupement par région
df3_par_region <- df3_par_region %>% filter(!region %in% c("01"), !is.na(region)) %>%
  droplevels()  # Suppression de la Guadeloupe
prev_region <- df3_par_region %>%
  summarise(n_surpoids = sum(surpoids == "Est en situation de surpoids"), n_total = n()) %>%
  mutate(prevalence = n_surpoids / n_total)  # Création de la variable prévalence pour chaque region
region_label <- df3_par_region %>%
  summarise(region_label = first(region_label))  # Création d'une table avec les label par région
prev_region <- full_join(prev_region, region_label, by  = "region")
prev_region <- rename(prev_region, code_insee = region)
prev_region$prevalence <- round(prev_region$prevalence * 100, 1)  # Convertir les taux en pourcentage
prev_region <- as.data.frame(prev_region)  # Transformation en data frame plutôt que tible
prev_region$code_insee <-
  as.character(prev_region$code_insee)  # Permet le merge sur la variable "code_insee" ensuite

# Chargement du fichier shapefile pour le fond de carte
data_fond_carte <- st_read(dsn ="data/Shapefile/regions-20140306-100m.shp")
data_fond_carte <- data_fond_carte %>% filter(!code_insee %in% c("01", "02", "03", "04", "06",
  "94"))  # Suppression des région d'outre mer + Corse

# Merge du fond de carte avec les données de prévalence
data_carte_prev <- full_join(prev_region, data_fond_carte, by = "code_insee")
data_carte_prev <- data_carte_prev %>% filter(!is.na(nom))

# Création de la carte
ggplot(data_carte_prev) +
  geom_sf(aes(fill = prevalence, geometry = geometry), color = "white") +
  scale_fill_gradientn(colors = brewer.pal(7, "BuPu"), na.value = "grey")

## Régions 2018 - Sans pondération ----

# Création de la table avec les prévalences
# Regroupement des enfants par région et création d'une variable de prévalence du surpoids par région
df3_par_region2 <- df3 %>% group_by(region)  # Regroupement par région (ancienne regions)
df3_par_region2 <- df3_par_region2 %>% filter(!region %in% c("01"), !is.na(region)) %>%
  droplevels()  # Suppression de la Guadeloupe
# Formation des nouvelles régions à partir des anciennes en utilisant le code geographique
df3_par_region2$region <- as.factor(fct_collapse(df3_par_region2$region,
                                                 "11" = c("11"),
                                                 "24" = c("24"),
                                                 "27" = c("26", "43"),
                                                 "28" = c("23", "25"),
                                                 "32" = c("31","22"),
                                                 "44" = c("41", "42", "21"),
                                                 "52" = c("52"),
                                                 "53" = c("53"),
                                                 "75" = c("72", "74","54"),
                                                 "76" = c("73", "91"),
                                                 "84" = c("82", "83"),
                                                 "93" = c("93")))

prev_region2 <- df3_par_region2 %>%
  summarise(n_surpoids = sum(surpoids == "Est en situation de surpoids"), n_total = n()) %>%
  mutate(prevalence = n_surpoids / n_total)  # Création de la variable prévalence pour chaque region

# Création d'une colonne avec les label par région
prev_region2$region_label <- as.factor(fct_collapse(prev_region2$region, "Ile-de-France" = c("11"),
  "Centre-Val-de-Loire" = c("24"), "Bourgogne-Franche-Compte" = c("27"), "Normandie" = c("28"),
  "Haut-de-France" = c("32"),
                                                    "Grand-Est" = c("44"), "Pays-de-la-Loire" = c("52"),
                            "Bretagne" = c("53"), "Nouvelle-Aquitaine" = c("75"),
                            "Occitanie" = c("76"), "Auvergne-Rhône-Alpes" = c("84"),
                                                    "Provence-Alpes-Côte d'Azure" = c("93")))

prev_region2 <- rename(prev_region2, code_insee = region)
prev_region2$prevalence <- round(prev_region2$prevalence * 100, 1)  # Convertir les taux en pourcentage
prev_region2 <- as.data.frame(prev_region2)  # Transformation en data frame plutôt que tible
prev_region2$code_insee <-
  as.character(prev_region2$code_insee)  # Permet le merge sur la variable "code_insee" ensuite

# Chargement du fichier shapefile pour le fond de carte
data_fond_carte2 <- st_read(dsn ="data/Shapefile/regions-20180101.shp")
data_fond_carte2 <- data_fond_carte2 %>% filter(!code_insee %in% c("01", "02", "03", "04", "06",
  "94"))  # Suppression des région d'outre mer + Corse

# Merge du fond de carte avec les données de prévalence
data_carte_prev2 <- full_join(prev_region2, data_fond_carte2, by = "code_insee")
data_carte_prev2 <- data_carte_prev2 %>% filter(!is.na(nom))

# Création de la carte
couleur <- colorRampPalette(c("#ffe0ee", "#6a0431"))(7)  # Création de l'échelle de couleur avec 7 variantes
ggplot(data_carte_prev2) +
  geom_sf(aes(fill = prevalence, geometry = geometry), color = "white") +
  scale_fill_gradientn(colors = couleur, na.value = "grey")

## Régions 2018 - Avec pondération ----

# Création du data set df3_region_nettoye à partir du data set df3 avec les nouvelles régions
df3_region_nettoye <- df3 %>% group_by(region)  # Regroupement par région (ancienne regions)
df3_region_nettoye <- df3_region_nettoye %>% filter(!region %in% c("01"), !is.na(region)) %>%
  droplevels()  # Suppression de la Guadeloupe
# Formation des nouvelles régions à partir des anciennes en utilisant le code geographique
df3_region_nettoye$region <- as.factor(fct_collapse(df3_region_nettoye$region,
                                                    "11" = c("11"),
                                                    "24" = c("24"),
                                                    "27" = c("26", "43"),
                                                    "28" = c("23", "25"),
                                                    "32" = c("31","22"),
                                                    "44" = c("41", "42", "21"),
                                                    "52" = c("52"),
                                                    "53" = c("53"),
                                                    "75" = c("72", "74","54"),
                                                    "76" = c("73", "91"),
                                                    "84" = c("82", "83"),
                                                    "93" = c("93")))

# Créer une variable avec le nombre de personnes en situation de surpoids par région
df3_region_nettoye$surpoids_num <- ifelse(df3_region_nettoye$surpoids == "Est en situation de surpoids",
  1, 0)
prev_surpoids_num <- aggregate(cbind(surpoids_num) ~ region, data = df3_region_nettoye, FUN = sum)
# Créer une variable avec le nombre de personnes sans surpoids par région
df3_region_nettoye$normal_num <-
  ifelse(df3_region_nettoye$surpoids == "N'est pas en situation de surpoids", 1, 0)
prev_normal_num <- aggregate(cbind(normal_num) ~ region, data = df3_region_nettoye, FUN = sum)
# Créé un data set avec la somme des pondération par région
prev_somme_pond <- aggregate(cbind(pondMESURE3A) ~ region, data = df3_region_nettoye, FUN = sum)

# Calculer la somme pondérée de toutes les personnes en situation de surpoids par région
prev_surpoids_num_pond <- aggregate(pondMESURE3A ~ region, data = subset(df3_region_nettoye,
  surpoids_num == 1), sum)
prev_surpoids_num_pond <- prev_surpoids_num_pond %>% rename(prev_surpoids_num_pond = pondMESURE3A)
# Calculer la somme pondérée de toutes les personnes sans surpoids par région
prev_normal_num_pond <- aggregate(pondMESURE3A ~ region, data = subset(df3_region_nettoye,
  normal_num == 1), sum)
prev_normal_num_pond <- prev_normal_num_pond %>% rename(prev_normal_num_pond = pondMESURE3A)

# Fusionner les tables par région.
prev_region2_pond <- merge(prev_surpoids_num, prev_normal_num, by = "region")
prev_region2_pond <- merge(prev_region2_pond, prev_somme_pond, by = "region")
prev_region2_pond <- merge(prev_region2_pond, prev_surpoids_num_pond, by = "region")
prev_region2_pond <- merge(prev_region2_pond, prev_normal_num_pond, by = "region")

# Calcul des prévalences par région.
prev_region2_pond$prevalence_surpoids <-
  prev_region2_pond$prev_surpoids_num_pond/prev_region2_pond$pondMESURE3A  # Calcul pondéré des personnes en situation de surpoids
prev_region2_pond$prevalence_surpoids <- round(prev_region2_pond$prevalence_surpoids * 100,
  1)  # Afficher sous forme de pourcentage
prev_region2_pond$prevalence_normal <-
  prev_region2_pond$prev_normal_num_pond/prev_region2_pond$pondMESURE3A  # Calcul pondéré des personnes normal
prev_region2_pond$prevalence_normal <- round(prev_region2_pond$prevalence_normal * 100,
  1)  # Afficher sous forme de pourcentage

# Création d'une colonne avec les label par région
prev_region2_pond$region_label <- as.factor(fct_collapse(prev_region2_pond$region,
  "Ile-de-France" = c("11"), "Centre-Val-de-Loire" = c("24"), "Bourgogne-Franche-Compte" = c("27"),
  "Normandie" = c("28"), "Haut-de-France" = c("32"),
                                                         "Grand-Est" = c("44"),
                            "Pays-de-la-Loire" = c("52"), "Bretagne" = c("53"),
                            "Nouvelle-Aquitaine" = c("75"), "Occitanie" = c("76"),
                            "Auvergne-Rhône-Alpes" = c("84"),
                                                         "Provence-Alpes-Côte d'Azure" = c("93")))

prev_region2_pond <- rename(prev_region2_pond, code_insee = region)
prev_region2_pond <- as.data.frame(prev_region2_pond)  # Transformation en data frame plutôt que tible
prev_region2_pond$code_insee <-
  as.character(prev_region2_pond$code_insee)  # Permet le merge sur la variable "code_insee" ensuite

# Chargement du fichier shapefile pour le fond de carte
data_fond_carte2 <- st_read(dsn ="data/Shapefile/regions-20180101.shp")
data_fond_carte2 <- data_fond_carte2 %>% filter(!code_insee %in% c("01", "02", "03", "04", "06",
  "94"))  # Suppression des région d'outre mer + Corse

# Merge du fond de carte avec les données de prévalence
data_carte_prev2_pond <- full_join(prev_region2_pond, data_fond_carte2, by = "code_insee")
data_carte_prev2_pond <- data_carte_prev2_pond %>% filter(!is.na(nom))

# Création de la carte avec les données pondérés
couleur <- colorRampPalette(c("#ffe0ee", "#6a0431"))(7)  # Création de l'échelle de couleur avec 7 variantes
ggplot(data_carte_prev2_pond) +
  geom_sf(aes(fill = prevalence_surpoids, geometry = geometry), color = "white") +
  scale_fill_gradientn(colors = couleur, na.value = "grey")

# Autres lignes de code ----

# Fonction pour récupérer la p-value
# Contruction des vecteurs de données y et des strats g
# Pour les variables numérique : t-test
# Pour les variables catégorielles : test de Chi-2
# Format pour la mise en page de la p-value dans le tableau

# Construction du tableau html présenant les résutats

# Autre manières de faire des tableaux similaires mais avec une autre fonction
# Effectifs migration mère

# Effectifs migration2 mère

# Ancien code ----

# Distribution de chaque indicateur selon le statut pondéral.
# Création du barplot

# Distribution de chaque indicateur selon le statut pondéral.
