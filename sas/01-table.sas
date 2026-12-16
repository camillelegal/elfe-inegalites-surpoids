/* Assemblage des tables ELFE. Les bibliothèques et formats doivent être configurés en environnement autorisé. */

libname crois "data/Endobesity";
libname crois_l "data/Lifecycle";
libname croisc_p "data/work/ponderation";
libname croiscl "data/work";
libname f "data/work/format";
options fmtsearch=(f) sasautos=(m);

*** Préparation des bases à fusionner et création de la base source ***;

/*
***;
* Proc contents de la base principale et des EQR ;
***;

*varnum affiche les variables dans leur ordre d'apparition dans le fichier;

*Base principale;
proc contents data=crois.data_etude varnum;run;
*Alimentation grossesse;
proc contents data=crois.eqr1 varnum;run;
*Codage des professions et secteurs d'activité des mères pendant la grossesse pour caractériser les expositions professionnelles ;
proc contents data=crois.eqr2 varnum;run;
*Alimentation lactée du nourrisson;
proc contents data=crois.eqr3 varnum;run;
*Activité physique de la mère pendant la grossesse;
proc contents data=crois.eqr9 varnum;run;
*Variables sociodémographiques construites 0-2 ans, 3,5 ans;
proc contents data=crois.eqr12 varnum;run;
*Indicateurs de croissance fœtale;
proc contents data=crois.eqr13 varnum;run;
*Diversification alimentaire;
proc contents data=crois.eqr16 varnum;run;
*Croissance postnatale: variables apurées issues des questionnaires maternité à 3,5 ans et indicateurs;
proc contents data=crois.eqr20 varnum;run;
*Score de qualité de l'alimentation de la mère pendant la grossesse;
proc contents data=crois.eqr21 varnum;run;
*Langues parlées à l'enfant à 2 mois, 1 an, 2 ans;
proc contents data=crois.eqr29 varnum;run;
*Sommeil;
proc contents data=crois.eqr38 varnum;run;

*Bases lifecycle;
proc contents data=crois.lifecycle_wp1 varnum;run;
proc contents data=crois.lifecycle_wp3 varnum;run;
proc contents data=crois.lifecycle_wp4 varnum;run;
*/

***;
* Formats des variables dans les différentes bases  ;
***;
/*
%include "data/work/format/PROCFORMAT_etude.sas";
%include "data/work/format/PROCFORMAT_EQR12_SocioEcoINED.sas";
%include "data/work/format/PROCFORMAT_EQR20_Anthropometrie_09A.sas";
%include "data/work/format/PROCFORMAT_EQR3_Allaitement.sas";
%include "data/work/format/PROCFORMAT_EQR9_ActivPhysGross.sas";
%include "data/work/format/PROCFORMAT_EQR16_DiversAlim_SOFI.sas";
%include "data/work/format/PROCFORMAT_EQR21_QualitAlimGrossM.sas";
*/
***;
* Récupération des variables des bases  ;
***;

* Récupération des variables de la base data_etude : Base principale;
data croiscl.principale;
    set crois.data_etude;
    %include "data/work/label/label_etude.sas";
    keep id_etude M00X_SEXEC1
    M00X_DM
    M00M1_VAGUE
    M00M2_POIMAVTG
    M00M2_POIMFING
    M00M2_TAIM
    M00M3_REGIME
    M00M3_REGAVTG
    M00M3_REGPDTG
    M00P_PDS
    M00P_RA
    M00P_TLL
    M00P_ASR
    M00P_MAR
    M00M2_AGEM
    M00M2_AGEP
    M00M2_GANT
    M00M2_NBGANT
    M00M2_ENFGANT
    M00M1_NAISGEM
    M00M1_RANGALEA
    M00X_NGROSS
    M00X_NACC
    M00X_MAP
    M00X_AGEGESTS
    M00X_TYPACC
    M00X_TYPCES
    M00X_DIABETE
    M00X_DIABGEST
    M00X_DIABGESTP
    M00M2_TABAVTG
    M00M2_TABAG
    M00M2_TABA3G
    M02M_TABA
    M02M_NBTABA
    M02P_TABA
    M02P_NBTABA
    M00M2_FQALCOOL
    M00M3_NBVERDBG
    M00M3_NBVERG
    M00M3_ALCOOL3V
    M02F_ALCOOL2M
    M02F_ALCOOL26M
    M02F_ALCOOL9M
    M02F_ALCOOL610M
    A02M_DEPRIM
    A02P_DEPRIM
    M00M2_CSP1M
    M00M2_CSP1P
    A02E_PONDREF
    A03E_PONDREF
    M02M_NATIO1N_3
    M02X_QMERECOMP2M
    A02X_QMERECOMP2A
    SEXE_ENF;
run;

* Récupération des variables de la base EQR12 : Variables sociodémographiques construites 0-2 ans, 3,5 ans;
data croiscl.eqr12;
    set crois.eqr12;
    %include "data/work/label/label_EQR12_SocioEcoINED.sas";
    keep id_etude
    CoupleMatri_M_2m
    CoupleMatri_M_1y
    CoupleMatri_M_2y
    ParentsCoh_2m
    Rang_Elfe
    Child_hhld_2m
    grandpar_2m
    samesex_2m
    lat_2m
    sib_2m
    m_age_2m
    f_age_2m
    m_ageg_2m
    f_ageg_2m
    meduc_2m
    feduc_2m
    mpeduc_2m
    fpeduc_2m
    mother_occup_status_2m
    father_occup_status_2m
    mp_occup_2m
    fp_occup_2m
    p_emp_2m
    c_emp_2m
    professional_category_2m
    m_parttime_2m
    revenu_tot_2m
    revenu_part_2m
    revenu_part_qui_2m
    unemployment_benefit_2m
    active_solidarity_benefit_2m
    housing_benefit_2m
    house_ownership_2m
    mctry
    fctry
    mbirthfr
    fbirthfr
    mnationfr
    fnationfr
    mimm
    fimm
    m_gmbirthfr_2m
    m_gfbirthfr_2m
    f_gmbirthfr_2m
    f_gfbirthfr_2m
    m_gmbirthfr_h
    m_gfbirthfr_h
    f_gmbirthfr_h
    f_gfbirthfr_h
    m_gmnationfr_2m
    m_gfnationfr_2m
    f_gmnationfr_2m
    f_gfnationfr_2m
    m_gmnationfr_h
    m_gfnationfr_h
    f_gmnationfr_h
    f_gfnationfr_h;
run;

* Récupération des variables de la base EQR20 : Croissance postnatale: variables apurées issues des questionnaires maternité à 3,5 ans et indicateurs;
proc Datasets lib=croiscl; modify eqr20;
data croiscl.eqr20;
    set crois.eqr20;
    %include "data/work/label/label_EQR20_Anthropometrie_09A.sas";
    keep id_etude
    A02X2_IMC_Z_iotf_ap
    A03F1_IMC_Z_iotf_ap
    A04X2_IMC_Z_iotf_ap
    A05R_IMC_DER_Z_iotf_ap
    A05R_IMC_ENF4_Z_iotf_ap
    A05F1_IMC_Z_iotf_ap
    A07R_IMC_Z_iotf_ap
    A09R_T2_IMC_Z_iotf_ap
    A02X2_DEXAMJR_iotf_ap
    A03F1_IMC_iotf_ap
    A03R_AGE24J_iotf_ap
    A03R_AGEDERJ_iotf_ap
    A04X2_AGEEXAMJ_iotf_ap
    A05F1_AGEXAM_iotf_ap
    A05R_AGEDER_iotf_ap
    A05R_AGENF4_iotf_ap
    A07R_AGENF_iotf_ap
    A09R_T2_AGEDERQUEST_iotf_ap;
run;

* Base Anthropo_transpo;
proc Datasets lib=croiscl; modify eqr20_transpo;
data croiscl.eqr20_transpo;
    set crois.eqr20_transpo;
    %include "data/work/label/label_EQR20_Anthropometrie_09ATRANSPO.sas";
    keep id_etude
    varAge
    varPoids
    M00X_SEXEC3
    age
    poids
    M00X_AGEGESTS
    varTaille
    taille
    varCrane
    crane
    IMC
    Zscore_PA
    Zscore_TA
    Zscore_PT
    Zscore_IMCA
    Zscore_CA
    Zscore_P_AUD
    Zscore_T_AUD
    Zscore_C_AUD
    Zscore_P_G
    Zscore_P_GC
    Zscore_TF
    Zscore_PF
    Zscore_CF
    Zscore_IMCF
    Zscore_IOTF
    IOTF;
run;

* Récupération des variables de la base EQR3 : Alimentation lactée du nourrisson;
proc Datasets lib=croiscl; modify eqr3;
data croiscl.eqr3;
    set crois.eqr3;
    %include "data/work/label/label_EQR3_Allaitement.sas";
    keep id_etude
    Alimlong0
    Alimlong2
    Alimlong10
    Alimlong12
    Alim2A
    duree_tot_imp1
    duree_tot_imp2
    duree_exc_imp1
    duree_exc_imp2
    Duree_PredomBF_imp1
    Duree_NoDiverBF_imp1
    Duree_PredomBF_imp2
    Duree_NoDiverBF_imp2;
run;

PROC FREQ DATA=croiscl.eqr3;
  TABLES AlimLong0 AlimLong2 / MISSING;
RUN;

* Récupération des variables de la base EQR9 : Activité physique de la mère pendant la grossesse;
proc Datasets lib=croiscl; modify eqr9;
data croiscl.eqr9;
    set crois.eqr9;
    %include "data/work/label/label_EQR9_ActivPhysGross.sas";
    keep id_etude
    ACTIVITY_SCORE
    SCORE_GLOBAL
    NJTRAV2
    TravailFinG;
run;

* Récupération des variables de la base EQR16 : Diversification alimentaire;
proc Datasets lib=croiscl; modify eqr16;
data croiscl.eqr16;
    set crois.eqr16;
    %include "data/work/label/label_EQR16_DiversAlim_SOFI.sas";
    keep id_etude
    DIV_ageInitDiv_OMS_SE
    DIV_ageInitDiv_REG_SE
    DIV_ageInitDiv_OMS_SE_SBSUC
    DIV_ageInitDiv_REG_SE_SBSUC;
run;

* Récupération des variables de la base EQR21 : Score de qualité de l'alimentation de la mère pendant la grossesse;
proc Datasets lib=croiscl; modify eqr21;
data croiscl.eqr21;
    set crois.eqr21;
    %include "data/work/label/label_EQR21_QualitAlimGrossM.sas";
    keep id_etude
    ScoreQualite
    ScoreGross;
run;

* Récupération des variables des bases lifecycle:;

*WP1;
proc Datasets lib=croiscl; modify lifecycle_wp1;
data croiscl.lifecycle_wp1;
    set crois_l.lifecycle_wp1 (keep= id_etude
    parity_m
    weight_who_ga
    ethn1_m
    ethn3_m
    ethn1_p
    ethn3_p
    ethn_p_fath);
run;

*WP3;
proc Datasets lib=croiscl; modify lifecycle_wp3;
data croiscl.lifecycle_wp3;
    set crois_l.lifecycle_wp3 (keep= id_etude
    eusilc_income
    eusilc_income_quintiles);
run;

* Récupération des variables de la base pondération;

proc Datasets lib=croiscl; modify data_etude_pond;
data croiscl.data_etude_pond;
    set croisc_p.data_etude_pond (keep= id_etude
    A05E_PONDREF
    A05E_LONGPONDREF
    A09R_POND_T1
    A09R_POND_T2
    A09R_POND_T1_OU_T2
    A09R_POND_T1_ET_T2);
run;

* Récupération des variables de la base pondération 7 ans;

data croiscl.data_etude_pond7ans;
    set croisc_p.data_etude_pond7ans;
    keep id_etude
    A07E_PONDREF
    A07E_PONDREF_PUBERTE;
run;

***;
* Jointure des bases ;
***;

*Trier les bases par identité;
proc sort data=croiscl.principale;    by id_etude;
proc sort data=croiscl.eqr12;         by id_etude;
proc sort data=croiscl.eqr20;         by id_etude;
proc sort data=croiscl.eqr20_transpo; by id_etude;
proc sort data=croiscl.eqr3;          by id_etude;
proc sort data=croiscl.eqr9;          by id_etude;
proc sort data=croiscl.eqr16;         by id_etude;
proc sort data=croiscl.eqr21;         by id_etude;
proc sort data=croiscl.lifecycle_wp1;   by id_etude;
proc sort data=croiscl.lifecycle_wp3;   by id_etude;
proc sort data=croiscl.lifecycle_wp4;   by id_etude;
proc sort data=croiscl.data_etude_pond;   by id_etude;
proc sort data=croiscl.data_etude_pond7ans;   by id_etude;
run;

*Merger les bases;
data croiscl.source;
   merge croiscl.principale
   croiscl.eqr12
   croiscl.eqr20
   croiscl.eqr20_transpo
   croiscl.eqr3
   croiscl.eqr9
   croiscl.eqr16
   croiscl.eqr21
   croiscl.lifecycle_wp1
   croiscl.lifecycle_wp3
   croiscl.lifecycle_wp4
   croiscl.data_etude_pond
   croiscl.data_etude_pond7ans;
   by id_etude;
run;

/*
proc contents;
run;
*/

*** Data management et création de la base table ***;

***;
* Création de la base "table"       ;
***;

data croiscl.table;
set croiscl.source;

***;
* Retrait des valeurs aberrantes    ;
***;

run;

***;
* Catégories de variables   ;
***;

/*
*Catégories de variables pour l'IMC;
    *0=maigre;
    *1=normal;
    *2=surpoids;
    *3=obésité;

proc univariate data=croiscl.table plot nextrobs=5;
var A02X2_IMC_Z_iotf_ap;
run;

if A02X2_IMC_Z_iotf_ap=. then imc_2ans=.;
    else if A02X2_IMC_Z_iotf_ap<0 then imc_2ans=0;
    else if A02X2_IMC_Z_iotf_ap>=0 and A02X2_IMC_Z_iotf_ap<1 then imc_2ans=2;
    else if A02X2_IMC_Z_iotf_ap>=1 then imc_2ans=3;

proc freq data=croiscl.table;
tables imc_2ans;
run;
*/

*** Création de la base table_format qui contient tous les formats ***;

/*

***;
* Création du même fichier avec attribution des formats;
    * Permet d'avoir deux fichiers l'un avec les formats et l'autre sans les formats ;
    * Remarque : le fichier sans format peut parfois être plus pratique pour l'affichage des résultats;
***;

data croiscl.table_format; set croiscl.table;
%include "data/work/format/AttributionFormat_etude.sas";
%include "data/work/format/AttributionFormat_EQR12_SocioEcoINED.sas";
%include "data/work/format/AttributionFormat_EQR20_Anthropometrie_09A.sas";
%include "data/work/format/AttributionFormat_EQR3_Allaitement.sas";
%include "data/work/format/AttributionFormat_EQR9_ActivPhysGross.sas";
%include "data/work/format/AttributionFormat_EQR16_DiversAlim_SOFI.sas";
%include "data/work/format/AttributionFormat_EQR21_QualitAlimGrossM.sas";

proc contents data=croiscl.table_format;
run;
*/
