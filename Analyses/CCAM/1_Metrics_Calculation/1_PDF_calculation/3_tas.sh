#!/usr/bin/env bash

#PBS -N PDF_CCAMtas
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=20gb
#PBS -l walltime=24:00:00
#PBS -J 0-22

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

# Shell variables
variable="tas"
start_year="1980"
end_year="2014"
seasons=("annual" "summer" "autumn" "winter" "spring" \
"jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec")

script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/PDF_calc_grids.py"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/3_Mask/CCAM/${variable}"
output_dir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/${variable}/PDF/CCAM"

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

# Region list
region="QLD"

# Experiment list
experiment="historical"

# Parallelisation params
model_index=${PBS_ARRAY_INDEX}
model=${models[${model_index}]}
ensemble=${ensembles[${model_index}]}
downscaler=${downscalers[${model_index}]}

pattern="${variable}_${model}_${experiment}_${ensemble}_${downscaler}"
data_path=$(find "${base_data_path}" -maxdepth 1 -type f -name "*${pattern}*")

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

for season in ${seasons[@]}; do
    # Config output
    name="${variable}_${region}_${season}_${frequency}Dist_${gcm}_${experiment}_${variant}_${rcm}_${grid}_${start_year}-${end_year}"
    output_path="${output_dir}/${name}.csv"

    echo "${name} $(printf %06s ${season})"
    python ${script_path} ${data_path} ${variable} ${season} \
        --start-year ${start_year} --end-year ${end_year} \
        --project ccam \
        --output-path ${output_path}
    if [[ $? -ne 0 ]]; then
        exit 1
    fi
done

echo "${output_path}"
echo