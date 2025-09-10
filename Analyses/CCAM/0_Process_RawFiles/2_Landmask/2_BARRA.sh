#!/usr/bin/env bash

#PBS -N BARRA_mask
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=1:mem=20gb
#PBS -l walltime=10:00:00

# Load modules
module purge
module load modpathQCCCE
module load QCEstandard

# Parameter config
variable="BARRA"

# File config
input_dir="/scratchq/dec2/CCAM/MarineHazards/2_Regrid/Obs"
output_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask/Obs"
mask_file="/scratch/qclimprod/Masks/CMIP6_Processing/gridded_masks/AUS-10i_oc/QLDocMask.nc"

# Get the list of files as an array
files=($(find "${input_dir}" -maxdepth 1 -type f -name "*${variable}*"))

# Process array
for file in ${files[@]}; do
    filename=$(basename "$file")
    filename_without_ext=${filename%.*}

    output_file="${output_dir}/${filename_without_ext}.nc"

    cdo -O mul ${mask_file} ${file} ${output_file}

    echo "Masking $file. Output saved to $output_file"
done

echo "Process finished"