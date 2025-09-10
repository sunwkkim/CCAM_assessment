#!/usr/bin/env bash

#PBS -N PDF_BARRA
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=20gb
#PBS -l walltime=24:00:00

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

# Parameter config
seasons=("annual" "summer" "autumn" "winter" "spring" \
"jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec")
region="QLD"
start_year="1980"
end_year="2014"

# Path config
script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/PDF_calc_grids.py"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/3_Mask/Obs"
output_dir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/tas/PDF/Obs"

for season in ${seasons[@]}; do
    # Config output
    name="BARRA_${region}_${season}_dayDist_${start_year}-${end_year}"
    output_path="${output_dir}/${name}.csv"
    variable="sst"
    data_path=($(find "${base_data_path}" -maxdepth 1 -type f -name "*BARRA*"))

    echo "${name} $(printf %06s ${season})"
    python ${script_path} ${data_path} ${variable} ${season} \
        --start-year ${start_year} --end-year ${end_year} \
        --project barra \
        --output-path ${output_path}
    if [[ $? -ne 0 ]]; then
        exit 1
    fi
done