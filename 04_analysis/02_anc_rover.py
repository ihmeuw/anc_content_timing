################################################################################################### 
## Rover for health outcomes analysis
## Anna Gage, annagage@uw.edu
## August 20, 2025
################################################################################################### 

import numpy as np
import pandas as pd
from modrover import Rover
from datetime import date

outcomes = ["mmr", "nmb", "sbr"]
#spec = ["anc4", "anc_times", "anc_early", "anc_bin", "anc_mean", "pca", "anc_bp", "anc_blood", "anc_urine", "anc_iron", "anc_weight"]
#spec = ["ldi", "tfr", "mat_edu", "edu", "haq", "sdi", "ifd", "sba", "hiv", "over35", "over40", "hosp_beds", "adol_asfr", "anc4", "anc_mean"]
spec = ["anc4", "anc_times", "anc_early", "anc_mean", "anc_iron", "anc_blood", "anc_bp", "anc_urine", "anc_weight"]

for outcome in outcomes:
    if outcome == "lbw":
      input_data = pd.read_csv('/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/rover_input_lbw.csv')
    else: 
      input_data = pd.read_csv('/mnt/share/scratch/projects/hssa/pcp/anc_quality/data/rover_input.csv')
      
  # create rover object
    rover = Rover(
        model_type="gaussian",
        obs= outcome,
        cov_fixed=["intercept", "mat_edu", "sdi", "sba", "hosp_beds", "adol_asfr"],
        cov_exploring=spec,
        holdouts=["holdout_0", "holdout_1"]
    )
  
    # fit and predict
    rover.fit(data=input_data, strategies=["full"], top_pct_learner=0.01)
      
    ## summary
    summary_rover = rover.summary
    summary_rover = summary_rover.sort_values(by='ranking', ascending=True)
    summary_rover.to_csv(f"/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/summary_{outcome}_anc_8_22.csv")
      
    # learner info 
    learner_info_rover = rover.learner_info
    learner_info_rover.learner_id = learner_info_rover.learner_id.astype(str)
    learner_info_rover = learner_info_rover.sort_values(by='score', ascending=False)
    learner_info_rover.to_csv(f"/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/learner_{outcome}_anc_8_22.csv")
      
    plot
    fig = rover.plot()
    fig.tight_layout()
    fig.savefig(f"/mnt/share/scratch/projects/hssa/pcp/anc_quality/rover/plot_{outcome}_only_6_23.png")
