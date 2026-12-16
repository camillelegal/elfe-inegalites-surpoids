# Préparation des variables et des échantillons par âge | ELFE

# Créé le : 07 / 06 / 2022
# Objectifs :
# - Importer la base SAS qui a été créée à partir du fichier sas/01-table.sas
# - Créer les variables, catégories et labels nécessaires aux analyses

# Chargement des packages nécessaires ----

library("haven")
library("sas7bdat")
library("ggplot2")
library("data.table")
library("dplyr")
library("DataExplorer")
library("frequency")
library("epiDisplay")
library("tidyverse")
library("forcats")
library("stringr")
library("rlang")
library("cowplot")
library("scales")
library("gridExtra")
library("DescTools")
library("survey")
library("esquisse")
library("gtsummary")
library("GGally")
library("broom")
library("dotwhisker")
library("egg")
library("mediation")
library("binom")
library("grid")
library("ggmap")
library("maps")
library("mapsf")
library("sf")
library("RColorBrewer")
library("srvyr")
library("mice")
library("missForest")

# Base ----

## Importation des données ----

base <- read_sas("data/table.sas7bdat")  # Importation de la base SAS
ponderation <- read_sas("data/ponderation2.sas7bdat")
region <- read_sas("data/m02m_regm.sas7bdat")

## Fusion des données ----

base <- full_join(base, ponderation, by = "id_etude")
base <- full_join(base, region, by = "id_etude")

## Format des variables ----

# Convertir les formats des variables
base$id_etude <- as.factor(base$id_etude)  # Identifiant ELFE
base$pondMESURE3A <- as.numeric(base$pondMESURE3A)  # Nouvelles pondérations calculées
base$pondMESURE5A <- as.numeric(base$pondMESURE5A)
base$pondMESURE7A <- as.numeric(base$pondMESURE7A)
base$M00M1_VAGUE <- as.factor(base$M00M1_VAGUE)  # Numéro de vague (suivi auquel correspond la mesure)
base$weight_who_ga <- as.factor(base$weight_who_ga)  # Poids de naissance pour l'age gestationnel (SAG, LGA)
base$M00X_DIABGEST <- as.factor(base$M00X_DIABGEST)  # Diabète gestationnel
base$M00X_TYPACC <- as.factor(base$M00X_TYPACC)  # Type d'accouchement : voie basse, césarienne
base$M00M2_POIMAVTG <- as.numeric(base$M00M2_POIMAVTG)  # Poids de la mère avant grossesse
base$M00M2_POIMFING <- as.numeric(base$M00M2_POIMFING)  # Poids de la mère à l'issue de la grossesse
base$M00M2_TAIM <- as.numeric(base$M00M2_TAIM)  # Taille de la mère
base$M00P_PDS <- as.numeric(base$M00P_PDS)  # Poids du père
base$M00P_TLL <- as.numeric(base$M00P_TLL)  # Taille du père
base$M00M2_TABAG <- as.factor(base$M00M2_TABAG)  # Tabagisme pendant la grossesse
base$M00M2_TABA3G <- as.factor(base$M00M2_TABA3G)  # Tabagisme pendant le troisième trimestre de grossesse
base$m_age_2m <- as.numeric(base$m_age_2m)
base$M02M_REGM <- as.factor(base$M02M_REGM)
base$M00X_DM <- as.factor(base$M00X_DM)
base$age <- as.numeric(base$age)  # Âge de l'enfant lors de la mesure
base$SEXE_ENF <- as.factor(base$SEXE_ENF)  # Sexe de l'enfant, la bonne variable à utiliser
base$M00X_SEXEC1 <- as.factor(base$M00X_SEXEC1)  # Sexe de l'enfant
base$M00X_SEXEC3 <- as.factor(base$M00X_SEXEC3)  # Sexe de l'enfant dans la base transpo
base$M00M2_NBGANT <- as.factor(base$M00M2_NBGANT)  # Nombre de grossesse antérieurs
base$parity_m <- as.factor(base$parity_m)  # Variable parité de LifeCycle
base$IOTF <- as.factor(base$IOTF)  # Valeur iotf
base$Zscore_IOTF <- as.numeric(base$Zscore_IOTF)
base$IMC <- as.numeric(base$IMC)
base$M00M2_CSP1M_detail <- as.factor(base$M00M2_CSP1M)  # Mère #CSP
base$M00M2_CSP1P_detail <- as.factor(base$M00M2_CSP1P)  # Père
base$M00M2_CSP1M <- as.factor(base$M00M2_CSP1M)
base$M00M2_CSP1P <- as.factor(base$M00M2_CSP1P)
base$mctry <- as.factor(base$mctry)  # Mère #Pays d'origine
base$fctry <- as.factor(base$fctry)  # Père
base$mimm <- as.factor(base$mimm)  # Mère #Statut migratoire
base$fimm <- as.factor(base$fimm)  # Père
base$meduc_2m <- as.factor(base$meduc_2m)  # Mère #Niveau d'étude
base$feduc_2m <- as.factor(base$feduc_2m)  # Père
base$mpeduc_2m <- as.factor(base$mpeduc_2m)  # Conjoint Mère
base$eusilc_income <- as.numeric(base$eusilc_income)  # EHII
base$eusilc_income_quintiles <- as.factor(base$eusilc_income_quintiles)  # Quintiles de revenu (EHII)
base$A02E_PONDREF <- as.numeric(base$A02E_PONDREF)
base$A03E_PONDREF <- as.numeric(base$A03E_PONDREF)
base$A05E_PONDREF <- as.numeric(base$A05E_PONDREF)
base$A07E_PONDREF <- as.numeric(base$A07E_PONDREF)
base$A09R_POND_T1_OU_T2 <- as.numeric(base$A09R_POND_T1_OU_T2)
base$revenu_part_qui_2m <- as.factor(base$revenu_part_qui_2m)
base$revenu_tot_2m <- as.numeric(base$revenu_tot_2m)
base$CoupleMatri_M_2m <- as.factor(base$CoupleMatri_M_2m)
base$CoupleMatri_M_1y <- as.factor(base$CoupleMatri_M_1y)
base$CoupleMatri_M_2y <- as.factor(base$CoupleMatri_M_2y)
base$M02M_NATIO1N_3 <- as.factor(base$M02M_NATIO1N_3)

## Création des nouvelles variables ----

# Création de la variable Intervalles d'âge
base <- base %>% mutate(intervalle_age = case_when(age <=730 ~ "0",
                                                  age >730 & age<=872 ~ "1",
                                                  age >872 & age<=1520 ~ "2",
                                                  age >1520 & age<=2360 ~ "3",
                                                  age >2360 & age<=2990 ~ "4",
                                                  age >2990 & age<=3367 ~ "5"))

# Variable : Statut pondéral : Mince = iotf -3 -2 -1 ; Normal = iotf 0 ; Surpoids = iotf 1, 2, 3
base$statut_ponderal <- as.factor(fct_collapse(base$IOTF, "surpoids" = c("1","2","3"),
  "normal" = c("0"), "mince" = c("-3", "-2", "-1")))
# Ordre des catégories sur les graphiques.
base$statut_ponderal2 <- as.factor(fct_collapse(base$IOTF, "a) surpoids" = c("1","2","3"),
  "b) normal" = c("0"), "c) mince" = c("-3", "-2", "-1")))
base$statut_ponderal_detail <- as.factor(fct_collapse(base$IOTF, "obésité"=c("2", "3"),
  "surpoids" = c("1"), "normal" = c("0"), "mince" = c("-3", "-2", "-1")))
base$statut_ponderal_detail_plus <- as.factor(fct_collapse(base$IOTF, "a) obésité"=c("2", "3"),
  "b) surpoids" = c("1"), "c) normal" = c("0"), "d) mince" = c("-1"), "e) maigre" = c("-2", "-3")))
# Variable : Surpoids : Est en situation de surpoids = 1 ; N'est pas en situation de surpoids = 0
base$surpoids <- as.factor(fct_collapse(base$statut_ponderal,
  "Est en situation de surpoids" = c("surpoids"), "N'est pas en situation de surpoids" = c("mince",
  "normal")))

# Variable : Pays d'origine
base$pays_m <- as.factor(fct_collapse(base$mctry, "France" = c("1"), "Union Européenne" = c("2"),
  "Maghreb" = c("3", "4", "5", "6"), "Afrique subsaharienne"=c("7", "8"), "Autre" = c("9", "10", "11",
  "12")))  # Mère
base$pays_p <- as.factor(fct_collapse(base$fctry, "France" = c("1"), "Union Européenne" = c("2"),
  "Maghreb" = c("3", "4", "5", "6"), "Afrique subsaharienne"=c("7", "8"), "Autre" = c("9", "10", "11",
  "12")))  # Père

# Variable : Niveau d'étude
# Transformation en variable à 3 catégories
base$educ_m <- as.factor(fct_collapse(base$meduc_2m,
  "Enseignement 2ème et 3ème cycle (Licence et plus)" = c("5", "6"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2", "3")))  # Mère
base$educ_p <- as.factor(fct_collapse(base$feduc_2m,
  "Enseignement 2ème et 3ème cycle (Licence et plus)" = c("5", "6"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2", "3")))  # Père
base$educ_cm <- as.factor(fct_collapse(base$mpeduc_2m,
  "Enseignement 2ème et 3ème cycle (Licence et plus)" = c("5", "6"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2",
  "3")))  # Conjoint Mère
base$educ_m_test <- as.factor(fct_collapse(base$meduc_2m,
  "Enseignement de 3ème cycle et plus (doctorat et grandes écoles)" = c("6"),
  "Enseignement de 2ème cycle jusqu'à Master inclus" = c("5"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2", "3")))  # Mère
base$educ_p_test <- as.factor(fct_collapse(base$feduc_2m,
  "Enseignement de3ème cycle et plus (doctorat et grandes écoles)" = c("6"),
  "Enseignement de 2ème cycle jusqu'à Master inclus" = c("5"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2", "3")))  # Mère
base$educ_cm_test <- as.factor(fct_collapse(base$mpeduc_2m,
  "Enseignement de 3ème cycle et plus (doctorat et grandes écoles)" = c("6"),
  "Enseignement de 2ème cycle jusqu'à Master inclus" = c("5"),
  "Enseignement 1er cycle jusqu'à Bac +2 inclus" = c("4"), "Bac ou moins" = c("0", "1", "2", "3")))  # Mère
base$educ_m_sl <- as.factor(fct_collapse(base$educ_m,
  "1" = c("Enseignement 2ème et 3ème cycle (Licence et plus)"),
  "2" = c("Enseignement 1er cycle jusqu'à Bac +2 inclus"), "3" = c("Bac ou moins")))  # Mère
base$educ_p_sl <- as.factor(fct_collapse(base$educ_p,
  "1" = c("Enseignement 2ème et 3ème cycle (Licence et plus)"),
  "2" = c("Enseignement 1er cycle jusqu'à Bac +2 inclus"), "3" = c("Bac ou moins")))  # Mère
base$educ_m_binaire <- as.factor(fct_collapse(base$educ_m,
  "Enseignement supérieur" = c("Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus"), "Bac ou moins" = c("Bac ou moins")))

# Variable : CSP
base$csp_m_6cat <-
  as.factor(fct_collapse(base$M00M2_CSP1M,"Cadres ou profession intellectuelle supérieure"=c("3"),
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"=c("4"),
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"=c("1","2"),
  "Employés"=c("5"), "Ouvriers"=c("6"),
  "Sans Profession, Etudiant, Ne peut classer la profession"=c("7", "8", "9")))
base$csp_p_6cat <-
  as.factor(fct_collapse(base$M00M2_CSP1P,"Cadres ou profession intellectuelle supérieure"=c("3"),
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"=c("4"),
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"=c("1","2"),
  "Employés"=c("5"), "Ouvriers"=c("6"),
  "Sans Profession, Etudiant, Ne peut classer la profession"=c("7", "8", "9")))
base$csp_m <-
  as.factor(fct_collapse(base$M00M2_CSP1M,"Cadres ou profession intellectuelle supérieure"=c("3"),
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"=c("4"),
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"=c("1","2"),
  "Employés"=c("5"), "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession"=c("6","7",
  "8","9")))
base$csp_p <-
  as.factor(fct_collapse(base$M00M2_CSP1P,"Cadres ou profession intellectuelle supérieure"=c("3"),
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"=c("4"),
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"=c("1","2"),
  "Employés"=c("5"), "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession"=c("6","7",
  "8","9")))
base$csp_m_sl <-
  as.factor(fct_collapse(base$csp_m,"1"=c("Cadres ou profession intellectuelle supérieure"),
  "2"=c("Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"),
  "3"=c("Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"), "4"=c("Employés"),
  "5"=c("Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")))
base$csp_p_sl <-
  as.factor(fct_collapse(base$csp_p,"1"=c("Cadres ou profession intellectuelle supérieure"),
  "2"=c("Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)"),
  "3"=c("Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise"), "4"=c("Employés"),
  "5"=c("Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")))

# Variable : Statut migratoire
base$migration_m <- as.factor(fct_collapse(base$mimm, "N'est pas de nationalité française"=c("1"),
  "De nationalité française et descendant de deux parents immigrés"=c("2"),
  "De nationalité française et descendant d'un parent immigré"=c("3"), "Français"=c("4")))
base$migration_p <- as.factor(fct_collapse(base$fimm, "N'est pas de nationalité française"=c("1"),
  "De nationalité française et descendant de deux parents immigrés"=c("2"),
  "De nationalité française et descendant d'un parent immigré"=c("3"), "Français"=c("4")))
# Transformation en variable à 3 catégories
base$migration2_m <- as.factor(fct_collapse(base$mimm, "Immigrés"=c("1"),
  "Descendants d'immigrés"=c("2","3"), "Population majoritaire"=c("4")))
base$migration2_p <- as.factor(fct_collapse(base$fimm, "Immigrés"=c("1"),
  "Descendants d'immigrés"=c("2","3"), "Population majoritaire"=c("4")))

# Variable : nationalité
base$nationalite_m <- as.factor(fct_collapse(base$M02M_NATIO1N_3,
  "Français(e) de naissance, y compris par réintégration"= c("1"),
  "Français(e) par naturalisation, mariage, déclaration ou option à la majorité"= c("2"),
  "Étrangère"=c("3"), "Apatride"=c("4")))

# Variables revenus
# Libellés des quintiles de revenu.
base$eusilc_income_quintiles <- as.factor(fct_collapse(base$eusilc_income_quintiles,
  "quintile 1"=c("0"), "quintile 2"=c("1"), "quintile 3"=c("2"), "quintile 4"=c("3"), "quintile 5"=c("4")))
# Création d'une variable revenu binaire EHII sous forme numérique (0 et 1) pour l'analyse de médiation
base$eusilc_income_binaire <- as.factor(fct_collapse(base$eusilc_income_quintiles,
  "quintile 1, 2"=c("quintile 1", "quintile 2"), "quintile 3, 4, 5"=c("quintile 3", "quintile 4",
  "quintile 5")))
base$eusilc_income_binaire <- as.numeric(base$eusilc_income_binaire)-1
# Libellés des quintiles de revenu déclaré.
base$revenu_part_qui_2m <- as.factor(fct_collapse(base$revenu_part_qui_2m, "quintile 1"=c("0"),
  "quintile 2"=c("1"), "quintile 3"=c("2"), "quintile 4"=c("3"), "quintile 5"=c("4")))
# Création d'une variable revenu déclaré binaire sous forme numérique (0 et 1) pour l'analyse de médiation
base$revenu_part_qui_2m_binaire <- as.factor(fct_collapse(base$revenu_part_qui_2m,
  "quintile 1, 2"=c("quintile 1", "quintile 2"), "quintile 3, 4, 5"=c("quintile 3", "quintile 4",
  "quintile 5")))
base$revenu_part_qui_2m_binaire <- as.numeric(base$revenu_part_qui_2m_binaire)-1

# Libellés des modalités du sexe.
base$SEXE_ENF <- as.factor(fct_collapse(base$SEXE_ENF, "garçon"=c("1"), "fille"=c("2")))
base$M00X_SEXEC1 <- as.factor(fct_collapse(base$M00X_SEXEC1, "garçon"=c("1"), "fille"=c("2")))
base$M00X_SEXEC3 <- as.factor(fct_collapse(base$M00X_SEXEC3, "garçon"=c("1"), "fille"=c("2")))

# Regroupement de la parité en trois catégories.
base$parite <- as.factor(fct_collapse(base$parity_m, "primipare"=c("0"), "secondipare"=c("1"),
  "multipare"=c("2", "3", "4")))

# Création de la variable monoparentalité
base$CoupleMatri_M_2m <- as.factor(fct_collapse(base$CoupleMatri_M_2m,
  "mère vit en couple avec le père et est mariée avec lui"=c("1"),
  "mère vit en couple avec quelqu’un d’autre que le père et est mariée avec lui"=c("2"),
                                                "mère vit en couple avec le père et est pascée avec lui"=c("3"), "mère vit en couple avec quelqu’un d’autre que le père et est pascée avec lui"=c("4"),
                                                "mère vit en couple avec le père et n’est ni mariée, ni pascée, avec lui"=c("5"), "mère vit en couple avec quelqu’un d’autre que le père et n’est ni mariée, ni pascée avec lui"=c("6"),
                                                "mère ne vit pas en couple avec le père qui est dans le ménage"=c("7"), "mère ne vit pas en couple avec un conjoint qui est dans le ménage"=c("8"),
                                                "mère ne vit pas en couple et il n’y ni père ni conjoint dans le ménage"=c("9")))
base$CoupleMatri_M_1y <- as.factor(fct_collapse(base$CoupleMatri_M_1y,
  "mère vit en couple avec le père et est mariée avec lui"=c("1"),
  "mère vit en couple avec quelqu’un d’autre que le père et est mariée avec lui"=c("2"),
                                                "mère vit en couple avec le père et est pascée avec lui"=c("3"), "mère vit en couple avec quelqu’un d’autre que le père et est pascée avec lui"=c("4"),
                                                "mère vit en couple avec le père et n’est ni mariée, ni pascée, avec lui"=c("5"), "mère vit en couple avec quelqu’un d’autre que le père et n’est ni mariée, ni pascée avec lui"=c("6"),
                                                "mère ne vit pas en couple avec le père qui est dans le ménage"=c("7"), "mère ne vit pas en couple avec un conjoint qui est dans le ménage"=c("8"),
                                                "mère ne vit pas en couple et il n’y ni père ni conjoint dans le ménage"=c("9")))
base$CoupleMatri_M_2y <- as.factor(fct_collapse(base$CoupleMatri_M_2y,
  "mère vit en couple avec le père et est mariée avec lui"=c("1"),
  "mère vit en couple avec quelqu’un d’autre que le père et est mariée avec lui"=c("2"),
                                                "mère vit en couple avec le père et est pascée avec lui"=c("3"), "mère vit en couple avec quelqu’un d’autre que le père et est pascée avec lui"=c("4"),
                                                "mère vit en couple avec le père et n’est ni mariée, ni pascée, avec lui"=c("5"), "mère vit en couple avec quelqu’un d’autre que le père et n’est ni mariée, ni pascée avec lui"=c("6"),
                                                "mère ne vit pas en couple avec le père qui est dans le ménage"=c("7"), "mère ne vit pas en couple avec un conjoint qui est dans le ménage"=c("8"),
                                                "mère ne vit pas en couple et il n’y ni père ni conjoint dans le ménage"=c("9")))
base$mere_seule <- as.factor(fct_collapse(base$CoupleMatri_M_2m,
  "Mère qui ne vit pas seule"=c("mère vit en couple avec le père et est mariée avec lui",
  "mère vit en couple avec quelqu’un d’autre que le père et est mariée avec lui",
                                                                                               "mère vit en couple avec le père et est pascée avec lui", "mère vit en couple avec quelqu’un d’autre que le père et est pascée avec lui",
                                                                                               "mère vit en couple avec le père et n’est ni mariée, ni pascée, avec lui", "mère vit en couple avec quelqu’un d’autre que le père et n’est ni mariée, ni pascée avec lui",
                                                                                               "mère ne vit pas en couple avec le père qui est dans le ménage", "mère ne vit pas en couple avec un conjoint qui est dans le ménage"),
                                          "Mère qui vit seule"=c("mère ne vit pas en couple et il n’y ni père ni conjoint dans le ménage")))

# Régions telles qu'elles étaient avant le remaniement
base$M02M_REGM <- as.factor(fct_collapse(base$M02M_REGM, "01"=c("01"), "11"=c("11"), "21"=c("21"),
  "22"=c("22"), "23"=c("23"),
                                         "24"=c("24"), "25"=c("25"), "26"=c("26"), "31"=c("31"),
                            "41"=c("41"),
                                         "42"=c("42"), "43"=c("43"), "52"=c("52"), "53"=c("53"),
                            "54"=c("54"),
                                         "72"=c("72"), "73"=c("73"), "74"=c("74"), "82"=c("82"),
                            "83"=c("83"), "91"=c("91"),
                                         "93"=c("93", "94")))

base$region_label <- as.factor(fct_collapse(base$M02M_REGM, "Guadeloupe" = c("01"),
  "Nord-Pas-de-Calais" = c("31"), "Picardie" = c("22"), "Alsace" = c("42"),
                                            "Lorraine" = c("41"), "Champagne-Ardenne" = c("21"),
                            "Bourgogne" = c("26"), "Franche-Comte" = c("43"),
                                            "Pays de la Loire" = c("52"), "Bretagne" = c("53"),
                            "Haute-Normandie" = c("23"), "Basse-Normandie" = c("25"), "Centre" = c("24"),
                                            "Basse-Normandie" = c("25"), "Haute-Normandie" = c("23"),
                            "Ile-de-France" = c("11"), "Poitou-Charentes" = c("54"),
                                            "Aquitaine" = c("72"), "Midi-Pyrenees"= c("73"),
                            "Limousin" = c("74"), "Rhone-Alpes" = c("82"), "Auvergne" = c("83"),
                            "Languedoc-Roussillon" = c("91"),
                                            "Provence-Alpes-Cote d'Azur" = c("93")))

# Création de la variable poids pour age gestationnel
base$weight_who_ga <- as.factor(fct_collapse(base$weight_who_ga, "SGA"=c("1"), "AGA"=c("2"), "LGA"=c("3")))

# Création de la variable diabète gestationnel
base$M00X_DIABGEST <- as.factor(fct_collapse(base$M00X_DIABGEST, "Non"=c("0"), "Oui"=c("1")))

# Création de la variable tabagisme pendant la grossesse
base$M00M2_TABAG <- as.factor(fct_collapse(base$M00M2_TABAG, "Non"=c("0"), "Oui"=c("1")))

# Création de la variable tabagisme pendant le troisième trimestre de grossesse
base$M00M2_TABA3G <- as.factor(fct_collapse(base$M00M2_TABA3G, "Non"=c("0"), "Oui"=c("1"),
  "Ne sait pas"=c("9")))

# Création de la variable type d'accouchement en 4 actégories
base$M00X_TYPACC <- as.factor(fct_collapse(base$M00X_TYPACC, "Voie basse spontanée"=c("1"),
  "Forceps, spatules, ventouses"=c("2"), "Césarienne"=c("3"), "Ne sait pas"=c("9")))

# Création des variables IMC des parents
base$imc_m <- (base$M00M2_POIMAVTG / (base$M00M2_TAIM^2))*10000
base$imc_p <- (base$M00P_PDS / (base$M00P_TLL^2))*10000

# Création des variables statut pondéral des parents
base <- base %>% mutate(statut_ponderal_m = case_when(imc_m < 18.5 ~ "mince",
                                                      imc_m >= 18.5 & imc_m < 25 ~ "normal",
                                                      imc_m >= 25 ~ "surpoids"))
base <- base %>% mutate(statut_ponderal_p = case_when(imc_p < 18.5 ~ "mince",
                                                      imc_p >= 18.5 & imc_p < 25 ~ "normal",
                                                      imc_p >= 25 ~ "surpoids"))
base$statut_ponderal_m <- as.factor(base$statut_ponderal_m)
base$statut_ponderal_p <- as.factor(base$statut_ponderal_p)

## Réoordonner les niveaux de variables ----

base$migration2_m <- fct_relevel(base$migration2_m, "Population majoritaire", "Descendants d'immigrés",
  "Immigrés")
base$migration2_p <- fct_relevel(base$migration2_p, "Population majoritaire", "Descendants d'immigrés",
  "Immigrés")
base$educ_m <- fct_relevel(base$educ_m,  "Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus", "Bac ou moins")  # Mère
base$educ_p <- fct_relevel(base$educ_p,  "Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus", "Bac ou moins")  # Père
base$educ_cm <- fct_relevel(base$educ_cm,  "Enseignement 2ème et 3ème cycle (Licence et plus)",
  "Enseignement 1er cycle jusqu'à Bac +2 inclus", "Bac ou moins")  # Conjoint mère
base$educ_m_sl <- fct_relevel(base$educ_m_sl, "1" , "2", "3")
base$educ_p_sl <- fct_relevel(base$educ_p_sl, "1" , "2", "3")
base$eusilc_income_quintiles <- (fct_relevel(base$eusilc_income_quintiles, "quintile 5", "quintile 4",
  "quintile 3", "quintile 2", "quintile 1"))
base$revenu_part_qui_2m <- (fct_relevel(base$revenu_part_qui_2m, "quintile 5", "quintile 4",
  "quintile 3", "quintile 2", "quintile 1"))
base$csp_m <- fct_relevel(base$csp_m, "Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
base$csp_p <- fct_relevel(base$csp_p, "Cadres ou profession intellectuelle supérieure",
  "Professions intermédiaires (instituteur, infirmier, technicien, contremaitre)",
  "Agriculteurs, exploitants, commerçants, artisans et chefs d’entreprise", "Employés",
  "Ouvriers, Sans Profession, Etudiant, Ne peut classer la profession")
base$csp_m_sl <- fct_relevel(base$csp_m_sl,"1", "2","3","4", "5")
base$csp_p_sl <- fct_relevel(base$csp_p_sl,"1", "2","3","4", "5")
base$statut_ponderal <- fct_relevel(base$statut_ponderal, "surpoids", "normal", "mince")

# Nouveau dataframe (seulement variables nécessaires + renommage des variables) ----

base_data <- data.frame(ident = base$id_etude,  # Numéro d'identifiant de l'enfant ELFE
                        num_suivi = base$M00M1_VAGUE,
                        age = base$age,  # Âge de l'enfant au moment de la mesure
                        age_mere = base$m_age_2m,
                        parite = base$parite,
                        parite_nb = base$parity_m,
                        sexe = base$SEXE_ENF,  # Variable sexe, la bonne variable à utiliser
                        sexe_C1 = base$M00X_SEXEC1,  # Variable sexe
                        sexe_C3_transpo = base$M00X_SEXEC3,  # Variable sexe de la bse transpo (moins de DM)
                        a_sexe = base$SEXE_ENF,
                        jumeau = base$M00M1_RANGALEA,  # Rang du jumeau généré de manière aléatoire
                        iotf = base$IOTF,  # Classe iotf
                        iotf_zscore = base$Zscore_IOTF,  # Zscore IOTF
                        imc = base$IMC,  # IMC
                        statut_ponderal = base$statut_ponderal,  # Statut pondéral de l'enfant
                        statut_ponderal2 = base$statut_ponderal2,
                        statut_ponderal_detail_plus = base$statut_ponderal_detail_plus,
                        surpoids = base$surpoids,  # Surpoids de l'enfant
                        csp_m = base$csp_m,  # CSP
                        csp_m_sl = base$csp_m_sl,  # Variable sans labet
                        csp_p_sl = base$csp_p_sl,
                        d_csp_m = base$csp_m,  # Catégorie socio-professionnelle
                        csp_p = base$csp_p,
                        d_csp_p = base$csp_p,
                        csp_m_base = base$M00M2_CSP1M,
                        csp_p_base = base$M00M2_CSP1P,
                        csp_m_detail = base$M00M2_CSP1M_detail,
                        csp_p_detail = base$M00M2_CSP1P_detail,
                        pays_m = base$pays_m,  # Pays d'origine
                        pays_p = base$pays_p,
                        pays_m_base = base$mctry,
                        pays_p_base = base$fctry,
                        migration_m = base$migration_m,  # Statut migratoire
                        migration_p = base$migration_p,
                        migration2_m = base$migration2_m,
                        b_migration2_m = base$migration2_m,
                        migration2_p = base$migration2_p,
                        b_migration2_p = base$migration2_p,
                        migration_m_base = base$mimm,
                        migration_p_base = base$fimm,
                        educ_m = base$educ_m,  # Niveau d'étude
                        educ_m_sl = base$educ_m_sl,  # Variable sans labels
                        educ_p_sl = base$educ_p_sl,
                        c_educ_m = base$educ_m,  # Niveau d'étude
                        educ_m_binaire = base$educ_m_binaire,
                        educ_p = base$educ_p,
                        c_educ_p = base$educ_p,
                        educ_cm = base$educ_cm,
                        educ_m_test = base$educ_m_test,  # Niveau d'education - Variable test
                        educ_p_test = base$educ_p_test,
                        educ_cm_test = base$educ_cm_test,
                        educ_m_base = base$meduc_2m,
                        educ_p_base = base$feduc_2m,
                        intervalle_age = base$intervalle_age,
                        pond2 = base$A02E_PONDREF,
                        pond3 = base$A03E_PONDREF,
                        pond5 = base$A05E_PONDREF,
                        pond7 = base$A07E_PONDREF,
                        pond9 = base$A09R_POND_T1_OU_T2,
                        pondMESURE3A = base$pondMESURE3A,
                        pondMESURE5A = base$pondMESURE5A,
                        pondMESURE7A = base$pondMESURE7A,
                        ehii = base$eusilc_income,
                        ehii_quintile = base$eusilc_income_quintiles,
                        ehii_binaire = base$eusilc_income_binaire,
                        e_ehii_quintile = base$eusilc_income_quintiles,
                        revenu_declare = base$revenu_part_2m,
                        revenu_declare_quin = base$revenu_part_qui_2m,
                        revenu_declare_quin_binaire = base$revenu_part_qui_2m_binaire,
                        revenu_declare_tot = base$revenu_tot_2m,
                        intervalle_age = base$intervalle_age,
                        region_label = base$region_label,
                        region = base$M02M_REGM,
                        monoparentalite2m = base$CoupleMatri_M_2m,
                        monoparentalite1a = base$CoupleMatri_M_1y,
                        monoparentalite2a = base$CoupleMatri_M_2y,
                        nationalite_m = base$nationalite_m,
                        mere_seule = base$mere_seule,
                        mere_seule_base = base$CoupleMatri_M_2m,
                        pds_gest = base$weight_who_ga,
                        diabgest = base$M00X_DIABGEST,
                        accouchement = base$M00X_TYPACC,
                        imc_m = base$imc_m,
                        imc_p = base$imc_p,
                        statut_ponderal_m = base$statut_ponderal_m,
                        statut_ponderal_p = base$statut_ponderal_p,
                        tabag = base$M00M2_TABAG,
                        tabag_3 = base$M00M2_TABA3G)

data <- base_data %>% filter(jumeau == 1 | is.na(jumeau))
data_complet <- distinct(data, ident, .keep_all = TRUE)

# Jeux de données par intervalle d'âge ----

## DF Non pondéré ----

# Sélection d'une mesure par intervalles d'âge par individu
# Exclusion de toutes les mesures de moins de 2 ans (car pas d'iotf sous les 2 ans)
df <- data %>% filter(intervalle_age !="0" | is.na(intervalle_age)) %>% as.data.frame()
# Sélection de la mesure iotf la plus récente dans chaque intervalle d'âge pour chaque individu
dfNA <- data %>% group_by(ident) %>% filter(is.na(intervalle_age)) %>% as.data.frame()
df2 <- data %>% group_by(ident) %>% filter(intervalle_age == "1") %>% filter(!is.na(iotf)) %>%
  slice(which.is.max(age)) %>% as.data.frame()
df3 <- data %>% group_by(ident) %>% filter(intervalle_age == "2") %>% filter(!is.na(iotf)) %>%
  slice(which.is.max(age)) %>% as.data.frame()
df5 <- data %>% group_by(ident) %>% filter(intervalle_age == "3") %>% filter(!is.na(iotf)) %>%
  slice(which.is.max(age)) %>% as.data.frame()
df7 <- data %>% group_by(ident) %>% filter(intervalle_age == "4") %>% filter(!is.na(iotf)) %>%
  slice(which.is.max(age)) %>% as.data.frame()
df9 <- data %>% group_by(ident) %>% filter(intervalle_age == "5") %>% filter(!is.na(iotf)) %>%
  slice(which.is.max(age)) %>% as.data.frame()
df <- rbind(df2, df3, df5, df7, df9, dfNA)
df <- df %>% arrange(ident)  # On tri le dataframe par ordre d'identifiant ELFE

## DF Pondéré ----

# Création des jeux de données pondérés
df3_pond <- df3 %>% filter(!is.na(pond3))
df5_pond <- df5 %>% filter(!is.na(pond5))
df7_pond <- df7 %>% filter(!is.na(pond7))
df3_pond <- svydesign(ids = ~1, data = df3_pond, weights = ~ df3_pond$pond3)
df5_pond <- svydesign(ids = ~1, data = df5_pond, weights = ~ df5_pond$pond5)
df7_pond <- svydesign(ids = ~1, data = df7_pond, weights = ~ df7_pond$pond7)
# Nouvelle variable de ponderation
df3_pondMESURE <- df3 %>% filter(!is.na(pondMESURE3A))
df5_pondMESURE <- df5 %>% filter(!is.na(pondMESURE5A))
df7_pondMESURE <- df7 %>% filter(!is.na(pondMESURE7A))
df3_pondMESURE <- svydesign(ids = ~1, data = df3_pondMESURE, weights = ~ df3_pondMESURE$pondMESURE3A)
df5_pondMESURE <- svydesign(ids = ~1, data = df5_pondMESURE, weights = ~ df5_pondMESURE$pondMESURE5A)
df7_pondMESURE <- svydesign(ids = ~1, data = df7_pondMESURE, weights = ~ df7_pondMESURE$pondMESURE7A)

## DF Enfants Exclus ----

# Constitution du groupe des enfants exclus.

# Comparaison des enfants inclus et exclus.
exclus_jumeau <- base_data %>% filter(jumeau == 2)
exclus_interval <- data %>% anti_join(data %>% filter(intervalle_age == "2") %>% select(ident) %>%
  distinct(), by = "ident")  # Exclus car hors de l'interval
exclus_iotf_manquant <- data %>% group_by(ident) %>% filter(intervalle_age == "2") %>%
  filter(all(is.na(iotf)))  # Exclus car IOTF manquant
exclus <- bind_rows(exclus_jumeau, exclus_interval, exclus_iotf_manquant) %>%
  # Merge des différentes tables
  arrange(ident, age) %>%
  group_by(ident) %>%  # On les regroupe par identifiant
  slice(1)

# Diagramme de sélection détaillé ----

# Suppression des data frame intermédiaires ----

rm(df)
rm(dfNA)
rm(df2)
rm(df9)
rm(region)
rm(ponderation)
rm(data)
rm(df3_pond)
rm(df5)
rm(df5_pond)
rm(df5_pondMESURE)
rm(df7)
rm(df7_pond)
rm(df7_pondMESURE)
rm(exclus)
rm(exclus_interval)
rm(exclus_iotf_manquant)
rm(exclus_jumeau)

# Exportation des bases de données ----
