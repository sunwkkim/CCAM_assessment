#!/usr/bin/env bash

#PBS -N CCAMtas_DHWsummary
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/climate/TmpLogs
#PBS -l select=1:ncpus=1:mem=30gb
#PBS -l walltime=24:00:00
#PBS -J 0-6

module purge

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-fiona-animate

# Shell variables
variable="tas"
region="QLD"
experiment="historical"

script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/DHW_trendSummary.py"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/5_DHW/CCAM_BC/ncdf"
outdir="/scratchq/dec2/CCAM/MarineHazards/5_DHW/CCAM_BC/Summary"

# Model list
models=("ACCESS-CM2" "ACCESS-ESM1-5" "CMCC-ESM2" "CNRM-ESM2-1" "EC-Earth3" \
"NCAR-CESM2" "NorESM2-MM")

# Variant list
ensembles=("r4i1p1f1" "r6i1p1f1" "r1i1p1f1" "r1i1p1f2" "r1i1p1f1" \
"r1i1p1f1" "r1i1p1f1")

# RCM list
downscalers=("CSIRO-CCAM10oc" "CSIRO-CCAM10oc" "CSIRO-CCAM10oc" "CSIRO-CCAM10oc" "CSIRO-CCAM10oc" \
"CSIRO-CCAM10oc" "CSIRO-CCAM10oc")

# Parallelisation params
model_index=${PBS_ARRAY_INDEX}
model=${models[${model_index}]}
ensemble=${ensembles[${model_index}]}
downscaler=${downscalers[${model_index}]}

pattern="${variable}_QLD_day_${model}_${experiment}_${ensemble}_${downscaler}_aus-10i_1980-2014"
data_path=$(find "${base_data_path}" -maxdepth 1 -type f -name "*${pattern}*")
internal_var="DHW"

echo "Analysing ${data_path}"

python ${script_path} ${data_path} ${outdir} ${internal_var}