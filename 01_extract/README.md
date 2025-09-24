# Step 1: Collapse

## Scripts
### 01R_collapse.R
This is a shell script that sources and executes the collapse function.

#### Things to modify
- `extract.path.full`, representing the path to where the extractions are stored. It's important that this folder contains only data (no config files), etc.
  - J extractions path: `/mnt/team/hs/pub/lsae/microdata/maternal/anc_quality_extractions/`.
  - L extractions path: `/ihme/limited_use/LIMITED_USE/LU_GBD/ubcov_extractions/pregnancy_care/anc_quality_extractions`.
- `output.path`m representing where the collapse-ready data will be stored. Note that prepped data is still microdata, so prepped limited use data has to stay in the L drive
  - J prepped data path: `/mnt/team/hs/pub/anc_quality/data/prepped/`
- `config$output.root`, representing where the collapsed data will be stored. Collapsed data is no longer identifying, so all collapsed data can be saved wherever.
  - J prepped data path: `/mnt/team/hs/pub/anc_quality/data/collapsed/`
  - L prepped data path: `/mnt/team/hs/pub/anc_quality/data/collapsed_l/`
  
#### Things to note
- This code uses a slightly modified version of ubcov collapse, which I've copied into this directory [TODO]. Eventually, someone is going to need to iron out the issues with the central version of the collapse code.
- Heed the pause at line 38!

### 01S_collapse_prep.R
This is a script that has the workhorse function `collapse_prep`, which generates the indicators to be collapsed. It shouldn't need to be modified often, but is a good place to look if something is going wrong!

### 01S_collapse_template.R
This is the UbCov collapse template configured for pregnancy care.

### 01S_config.csv
This is the config for UbCov Collapse.

### 01D_pull_metadata.R
This script pulls some of the metadata from the prepped sources (sample sizes for each variable). This is NOT the script that identifies where each source is erroring out, that's in `./util`.

### 02R_make_dataset.R
This script takes the collapsed data from both J and L creates the dataset for the next phase of modeling. It's just an `rbind`.

#### Things to modify
- `j_sources`, the file with the final collapsed data from J drive sources, e.g. `/mnt/team/hs/pub/anc_quality/data/collapsed/collapse_maternal_2024_07-11.csv`.
- `l_sources`, the file with the final collapsed data from J drive sources, e.g. `/mnt/team/hs/pub/anc_quality/data/collapsed_l/collapse_maternal_2024-07-11.csv`.

#### Things to note
- You may want to add a date to the final output path for version control purposes, or add a few lines that archives the previous version of the data. Up to you!


## Collapse Specs

### Binary Variables
|   | Variable name  | Val = 1  | Val = 0  | Val = NA  |
|---|---|---|---|---|
| Iron-folic acid supplementation  | anc_iron_folic  | (iron_supp_pregnancy==1 & folic_supp_pregnancy==1) \| iron_folic_supp_pregnancy==1  | (iron_supp_pregnancy==0 \| folic_supp_pregnancy==0) \| iron_folic_supp_pregnancy==0  | ((is.na(iron_supp_pregnancy) \| is.na(folic_supp_pregnancy)) & is.na(iron_folic_supp_pregnancy)) \| anc_ever==0  |
| Iron supplementation  | anc_iron  | iron_supp_pregnancy==1 \| iron_folic_supp_pregnancy==1 | iron_supp_pregnancy==0 & iron_folic_supp_pregnancy==0  | (is.na(iron_supp_pregnancy) & is.na(iron_folic_supp_pregnancy)) \| anc_ever==0 |
| Tetanus toxoid vaccination reference def  | anc_tt  |  (tt_beforepreg_ever==0 & tt_duringpreg_times==2) \|   (tt_beforepreg_times>0 & tt_beforepreg_times<4 & tt_duringpreg_times==1) \|   (tt_beforepreg_times>=5)  |   | is.na(tt_duringpreg_times) \| is.na(tt_beforepreg_ever) \| is.na(tt_beforepreg_times) \| anc_ever==0    |
| Tetanus toxoid vaccination alternative def 1  | anc_tt_alt1  | tt_duringpreg_times=>1  | tt_duringpreg_times<1 \| tt_duringpreg_ever==0  | is.na(tt_duringpreg_times) \| anc_ever ==0  |
| Tetanus toxoid vaccination alternative def 2  | anc_tt_alt2  | tt_duringpreg_times=>2   | tt_duringpreg_times<2 \| tt_duringpreg_ever==0  | is.na(tt_duringpreg_times) \| anc_ever ==0  |
| Tetanus toxoid vaccination alternative def 3 ever during this preg  | anc_tt_alt3  | tt_duringpreg_ever==1  | tt_duringpreg_ever==0  | is.na(tt_duringpreg_ever) \| anc_ever ==0  |
| Tetanus toxoid vaccination alternative def 4 ever   | anc_tt_alt4  | tt_ever==1  | tt_ever==0  | is.na(tt_ever) \| anc_ever ==0  |
| Malaria prophylaxis2  | anc_iptp  | (year_id>=2004 & location_id %in% malaria_locs & anc_malaria_fansidar==1) \| ((year<2004 & location_id %in% malaria_locs) & (anc_malaria_medicine==1 \| anc_malaria_fansidar==1 \| anc_malaria_chloroquine==1)  | (year_id>=2004 & location_id %in% malaria_locs & anc_malaria_fansidar==0) \| (year<2004 & location_id %in% malaria_locs & (anc_malaria_medicine==0 & anc_malaria_fansidar==0 & anc_malaria_chloroquine==0)  | !(location_id %in% malaria_locs) \| is.na(anc_malaria_fansidar) \| anc_ever ==0  |
| HIV  | anc_hiv  | anc_hiv_counseling==1 \| anc_hiv_testing==1 \| anc_aids_counselandtest==1   | (anc_hiv_counseling==0 & anc_hiv_testing==0) \| anc_aids_counselandtest==0  | (is.na(anc_hiv_counseling) & is.na(anc_hiv_testing) & is.na(anc_aids_counselandtest)) \| anc_ever ==0  |
| Quality binary3  | anc_quality_bin  | anc_iron_folic==1 &    anc_weight==1 &    anc_bp==1 &    anc_bloodsample==1 &    anc_urine==1 &    anc_tt==1 &  anc_dangersigns_counseling==1    If any of the indicators are missing, anc_quality should still =1 if all the non-missing columns =1  | anc_iron_folic==0 \|   anc_weight==0 \|  anc_bp==0 \|  anc_bloodsample==0 \|  anc_urine==0 \|  anc_tt==0 \|  anc_dangersigns_counseling==0     If any of the indicators are missing, anc_quality should =0 if any of the non-missing columns =0  | anc_ever ==0 \| anc_quality_count<=4  |
| Quality coverage  | anc_quality_4  | anc_quality_bin==1 & anc4==1  | anc_quality_bin==0 \| anc4==0  | is.na(anc_quality_bin) \| is.na(anc4)  |

### Continuous and string vars
|   | Variable Name  | Type  | Definition  |
|---|---|---|---|
| Quality mean  | anc_quality_mean  | Continuous (range from 0-1)  | mean(anc_iron_folic,  anc_weight,  anc_bp, anc_bloodsample,    anc_urine, anc_tt,  anc_dangersigns_counseling), ignoring any missingness.   Set to missing if anc_quality_count<=4  |
| Quality count  | anc_quality_count  | Continuous (range from 0-7)  | Number of non-missing columns among anc_iron_folic  anc_weight   anc_bp   anc_bloodsample   anc_urine   anc_tt  anc_dangersigns_counseling  |
| Quality indicators  | anc_quality_ind  |  String variable  | A string for which columns are non-missing. For example, if a row only has data on iron folic supp, weight, blood sample and tt, it would be equal to “abdf”. Set to missing if anc_quality_count<=4    a anc_iron_supp   b anc_weight   c anc_bp   d anc_bloodsample   e anc_urine   f anc_tt  g anc_dangersigns_counseling  |
