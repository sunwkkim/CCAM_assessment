#!/usr/bin/env bash

#PBS -N CMIPtos_unitConversion
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=1:mem=30gb
#PBS -l walltime=24:00:00
#PBS -J 0-10

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

replace=True

# Shell variables
variable="tos"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/2_Regrid/CMIP6/tos"

# Model list
models=("ACCESS-CM2" "ACCESS-CM2" "ACCESS-ESM1-5" "ACCESS-ESM1-5" "ACCESS-ESM1-5" \
"CMCC-ESM2" "CNRM-CM6-1-HR" "CNRM-ESM2-1" "EC-Earth3" "NCAR-CESM2" \
"NorESM2-MM")

# Variant list
ensembles=("r2i1p1f1" "r4i1p1f1" "r20i1p1f1" "r40i1p1f1" "r6i1p1f1" \
"r1i1p1f1" "r1i1p1f2" "r1i1p1f2" "r1i1p1f1" "r1i1p1f1" \
"r1i1p1f1")

# Experiment list
experiment="historical"

# Parallelisation params
model_index=${PBS_ARRAY_INDEX}
model=${models[${model_index}]}
ensemble=${ensembles[${model_index}]}

# Loop through files
data_paths=()

# Use the find command to get a list of files that match the criteria
readarray -t data_paths < <(find "${base_data_path}" -type f -maxdepth 1 \
-name "*${variable}*" -a -name "*${experiment}*" -a -name "*${model}*" -a -name "*${ensemble}*")

# Check if data_paths is populated
if [ ${#data_paths[@]} -eq 0 ]; then
    echo "Skipping ${model} ${variable}"
    continue
fi

for data_path in "${data_paths[@]}"; do

    echo "Converting unit for ${data_path}"

    base_path=$(basename "${data_path%.*}")

    interim_path=${base_data_path}/${base_path}_interim.nc

    cdo -O -addc,273.15 ${data_path} ${interim_path}

    rm -f ${data_path}

    cdo -O -setattribute,tos@units=K ${interim_path} ${data_path}

    rm -f ${interim_path}

    if [[ $? -ne 0 ]]; then
        exit 1
    fi
done