#!/usr/bin/env bash

#PBS -N DHW_BARRA
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=100gb
#PBS -l walltime=10:00:00

module purge
module load modpathQCCCE
module load QCEstandard

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-iris

# Parameter config
variable="sst"
region="QLD"

# Path config
script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/DHW.py"
base_data_path="/scratchq/dec2/CCAM/MarineHazards/3_Mask/Obs"
output_dir="/scratchq/dec2/CCAM/MarineHazards/5_DHW/Obs/csv"
ncdf_path="/scratchq/dec2/CCAM/MarineHazards/5_DHW/Obs/ncdf"

data_path=($(find "${base_data_path}" -maxdepth 1 -type f -name "*BARRA*"))
base_path=$(basename "${data_path}")
output_path="${output_dir}/${base_path}.csv"

python ${script_path} ${data_path} ${variable} ${output_path} ${ncdf_path}

if [[ $? -ne 0 ]]; then
        exit 1
fi

echo "DHW computation for ${base_path} completed"