#!/usr/bin/env bash

#PBS -N Perkins_CMIP6tas
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=1:mem=20gb
#PBS -l walltime=100:00:00
#PBS -J 0-15

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
#activate conda so can use conda environments
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

# Parameters
variable="tas"
project="cmip6"
experiment="historical"
startyear=1980
endyear=2014

# Region list
region="QLD"

# Path config
script="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/Perkins_calc_grids.py"
obs_dir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/tas/PDF/Obs"
data_dir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/${variable}_BC/PDF/CMIP6"
output_dir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/${variable}_BC/Perkins/CMIP6"

# Model list
models=("ACCESS-CM2" "ACCESS-CM2" "ACCESS-ESM1-5" "ACCESS-ESM1-5" "ACCESS-ESM1-5" \
"CMCC-ESM2" "CNRM-CM6-1-HR" "CNRM-ESM2-1" "EC-Earth3" "FGOALS-g3" \
"GFDL-ESM4" "GISS-E2-1-G" "MPI-ESM1-2-LR" "MRI-ESM2-0" "NCAR-CESM2" \
"NorESM2-MM")

# Variant list
variants=("r2i1p1f1" "r4i1p1f1" "r20i1p1f1" "r40i1p1f1" "r6i1p1f1" \
"r1i1p1f1" "r1i1p1f2" "r1i1p1f2" "r1i1p1f1" "r4i1p1f1" \
"r1i1p1f1" "r1i1p1f2" "r9i1p1f1" "r1i1p1f1" "r1i1p1f1" \
"r1i1p1f1")

# Parallelisation params
model_index=${PBS_ARRAY_INDEX}
model=${models[${model_index}]}
variant=${variants[${model_index}]}
downscaler="CMIP6"

python ${script} ${obs_dir} ${data_dir} ${variable} ${model} ${experiment} ${variant} ${downscaler} ${startyear} ${endyear} ${project} ${region} ${output_dir}