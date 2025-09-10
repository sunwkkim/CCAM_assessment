#!/usr/bin/env bash

#PBS -N tos_mask
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=1:mem=20gb
#PBS -l walltime=10:00:00
#PBS -J 0-12

# Load modules
module purge
module load modpathQCCCE
module load QCEstandard

# Parameter config
variable="tos"

# File config
input_dir="/scratchq/dec2/CCAM/MarineHazards/2_Regrid/CCAM/${variable}"
output_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask/CCAM/${variable}"
mask_file="/scratch/qclimprod/Masks/CMIP6_Processing/gridded_masks/AUS-10i_oc/QLDocMask.nc"

# Get the list of files as an array
files=($(find "${input_dir}" -maxdepth 1 -type f -name "*QLD10km*"))

# Assign an array index
index=${PBS_ARRAY_INDEX}
file=${files[${index}]}

# Process array
if [ ! -z "$file" ]; then
    filename=$(basename "$file")
    filename_without_ext=${filename%.*}

    interim_path="${output_dir}/${filename_without_ext}_interim.nc"
    output_file="${output_dir}/${filename_without_ext}.nc"

    cdo -O mul ${mask_file} ${file} ${interim_path}
    cdo -O -setrtomiss,330,999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999 ${interim_path} ${output_file} # Clean invalid values on land

    rm -f ${interim_path}
    
    echo "Masking $file. Output saved to $output_file"

else
    echo "Error: No file to process for task ${PBS_ARRAY_INDEX}"
fi

echo "Process for task ${PBS_ARRAY_INDEX} finished"