# ANC Content and Timing Modeling

## About
This is the repo for the IHME GBD Intrapartum care and burden estimation project on Antenatal Care (ANC) Content and timing modeling. The variables modeled here, in part or in full, are:

- `anc_iron_folic`: iron-folic acid supplementation during pregnancy
- `anc_iron`: iron supplementation during pregnancy
- `anc_weight`: whether weight was measured during ANC
- `anc_bp`: whether blood pressure was measured during ANC
- `anc_bloodsample`: whether a blood sample was taken during ANC 
- `anc_urine`: whether a urine sample was taken during ANC
- `anc_tt`: tetanus toxoid vaccination reference definition
- `anc_hiv`: whether HIV counseling and/or testing was received during ANC
- `anc_iptp`: malaria prophylaxis during pregnancy
- `anc_tx_worms`: whether deworming treatment was received during pregnancy(?)
- `anc1_first3months`: whether ANC was initiated during the first three months of pregnancy
- `anc_bin_comp`: whether all basic ANC services were provided
- `anc_mean_comp`: summary measure of how many ANC services were provided (0-1)
- `anc_times`:number of ANC visits


## Format
There are four folders in this repo:
- `01_extract` contains all the scripts and info needed to collapse and prep data once it has already been extracted
- `02_pre_process` contains the crosswalking code needed for the two composite indicators
- `03_model` contains the ST-GPR launch and config, postprocessing and figure generation
- `04_analysis` contains the health outcomes analysis and additional figure and table generation


Within each folder, the scripts are numbered in the order they should be run, with some (hopefully) helpful suffices.
- `R` is a suffix for scripts that are essential to run as part of the pipeline. These typically require small modifications (most often filepath updates) every time they are run.
- `D` is a suffix for scripts that generate diagnostics. They don't have to be run, but can be helpful.
- `S` is a suffix for scripts or files that are sourced within the pipeline, but don't need to be run by themselves. These should require very few to no changes, but you may need to dig into them to debug.
