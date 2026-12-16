/* Sélection des variables du premier article. Les bibliothèques et formats doivent être configurés en environnement autorisé. */

*** Création de la base table_papier1 pour les analyse descriptive en faction des facteurs eco ***;

data croiscl.table_papier1;
set croiscl.table;
keep id_etude
    A02X2_IMC_Z_iotf_ap
    A03F1_IMC_Z_iotf_ap
    A04X2_IMC_Z_iotf_ap
    A05R_IMC_DER_Z_iotf_ap
    A05R_IMC_ENF4_Z_iotf_ap
    A05F1_IMC_Z_iotf_ap
    A07R_IMC_Z_iotf_ap
    A09R_T2_IMC_Z_iotf_ap
    mctry
    fctry
    mimm
    fimm
    eusilc_income
    eusilc_income_quintiles
    revenu_part_2m
    revenu_part_qui_2m
    meduc_2m
    feduc_2m
    mpeduc_2m
    M00M2_CSP1M
    M00M2_CSP1P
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

data croiscl.table_papier1_format; set croiscl.table_papier1;
%include "data/work/format/AttributionFormat_etude.sas";
%include "data/work/format/AttributionFormat_EQR12_SocioEcoINED.sas";
%include "data/work/format/AttributionFormat_EQR20_Anthropometrie_09A.sas";
%include "data/work/format/AttributionFormat_EQR3_Allaitement.sas";
%include "data/work/format/AttributionFormat_EQR9_ActivPhysGross.sas";
%include "data/work/format/AttributionFormat_EQR16_DiversAlim_SOFI.sas";
%include "data/work/format/AttributionFormat_EQR21_QualitAlimGrossM.sas";
run;
