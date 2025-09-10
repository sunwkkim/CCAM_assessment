#!/usr/bin/env bash

#PBS -N DHW_CCAMtas
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=100gb
#PBS -l walltime=24:00:00
#PBS -J 0-22

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

# Parameter config
variable="tas"
region="QLD"
experiment="historical"
start_year=1980
end_year=2014

# Path config
script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/DHW.py"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/3_Mask/CCAM_BC/${variable}"
output_dir="/scratchq/dec2/CCAM/MarineHazards/5_DHW/CCAM_BC/csv"
ncdf_path="/scratchq/dec2/CCAM/MarineHazards/5_DHW/CCAM_BC/ncdf"

# Model list
models=("ACCESS-CM2" "ACCESS-CM2" "ACCESS-ESM1-5" "ACCESS-ESM1-5" "ACCESS-ESM1-5" \
"ACCESS-ESM1-5" "CMCC-ESM2" "CMCC-ESM2" "CNRM-CM6-1-HR" "CNRM-CM6-1-HR" \
"CNRM-ESM2-1" "EC-Earth3" "EC-Earth3" "EC-Earth3" "FGOALS-g3" \
"GFDL-ESM4" "GISS-E2-1-G" "MPI-ESM1-2-LR" "MRI-ESM2-0" "NCAR-CESM2" \
"NorESM2-MM" "NorESM2-MM" "NorESM2-MM")

# Variant list
ensembles=("r2i1p1f1" "r4i1p1f1" "r20i1p1f1" "r40i1p1f1" "r6i1p1f1" \
"r6i1p1f1" "r1i1p1f1" "r1i1p1f1" "r1i1p1f2" "r1i1p1f2" \
"r1i1p1f2" "r1i1p1f1" "r1i1p1f1" "r1i1p1f1" "r4i1p1f1" \
"r1i1p1f1" "r2i1p1f2" "r9i1p1f1" "r1i1p1f1" "r1i1p1f1" \
"r1i1p1f1" "r1i1p1f1" "r1i1p1f1")

# RCM list
downscalers=("CCAM10oc" "CSIRO-CCAM10oc" "CCAM10oc" "CCAM10oc" "CCAM10_" \
"CSIRO-CCAM10oc" "CCAM10_" "CSIRO-CCAM10oc" "CCAM10_" "CCAM10oc" \
"CSIRO-CCAM10oc" "CCAM10_" "CCAM10oc" "CSIRO-CCAM10oc" "CCAM10_" \
"CCAM10_" "CCAM10_" "CCAM10_" "CCAM10_" "CSIRO-CCAM10oc" \
"CCAM10_" "CCAM10oc" "CSIRO-CCAM10oc")

# Parallelisation params
model_index=${PBS_ARRAY_INDEX}
model=${models[${model_index}]}
ensemble=${ensembles[${model_index}]}
downscaler=${downscalers[${model_index}]}

pattern="${variable}_${model}_${experiment}_${ensemble}_${downscaler}"
data_path=$(find "${base_data_path}" -maxdepth 1 -type f -name "*${pattern}*")

# Compute DHW
# Get parameters from file name
base_path=$(basename "${data_path}")

# Assign variables
prefix=$(echo "${base_path}" | cut -d '_' -f1)
gcm=$(echo "${base_path}" | cut -d '_' -f2)
experiment=$(echo "${base_path}" | cut -d '_' -f3)
variant=$(echo "${base_path}" | cut -d '_' -f4)
rcm=$(echo "${base_path}" | cut -d '_' -f5)
grid=$(echo "${base_path}" | cut -d '_' -f6)
frequency=$(echo "${base_path}" | cut -d '_' -f8)

# Config output
name="${variable}_${region}_${frequency}_${gcm}_${experiment}_${variant}_${rcm}_${grid}_${start_year}-${end_year}"
output_path="${output_dir}/${name}.csv"

echo "Computing DHW for ${data_path}"
python ${script_path} ${data_path} ${variable} ${output_path} ${ncdf_path}

echo "DHW computation for ${base_path} completed"