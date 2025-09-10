#!/usr/bin/env bash

#PBS -N tas_CMIP6process
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=20gb
#PBS -l walltime=10:00:00
#PBS -J 0-15

# Load modules
module purge
module load modpathQCCCE
module load QCEstandard

# Date config
start_date="1980-01-01"
end_date="2014-12-31"
start_year="1980"
end_year="2014"

# Search terms
variable="tas"
experiment="historical"

# File config
input_dir="/scratchq/dec2/CCAM/MarineHazards/1_RawData/CMIP6/${variable}_seldate"
output_dir="/scratchq/dec2/CCAM/MarineHazards/2_Regrid/CMIP6/${variable}"
grid_file="/scratch/qclimprod/Grids/QLD_oc.grd"

# Process config
threads=50

# Get the list of files as an array
files=($(find "${input_dir}" -type f -name "*${variable}*" -name "*${experiment}*"))

# Assign an array index
index=${PBS_ARRAY_INDEX}
file=${files[${index}]}

# Process array
if [ ! -z "$file" ]; then
    filename=$(basename "$file")

    # Assign variables
    var=$(echo "${filename}" | cut -d '_' -f1)
    gcm=$(echo "${filename}" | cut -d '_' -f2)
    experiment=$(echo "${filename}" | cut -d '_' -f3)
    variant=$(echo "${filename}" | cut -d '_' -f4)
    rcm=$(echo "${filename}" | cut -d '_' -f5)
    grid=$(echo "${filename}" | cut -d '_' -f6)
    frequency=$(echo "${filename}" | cut -d '_' -f8)

    output_file="${output_dir}/${variable}_${gcm}_${experiment}_${variant}_${rcm}_${grid}_QLD10km_${frequency}_${start_year}01_${end_year}12.nc"
    
    cdo -P ${threads} -O -v -f nc4 -z zip -remapnn,${grid_file} -seldate,${start_date},${end_date} ${file} ${output_file}

    echo "Regridding $file. Output saved to $output_file"
else
    echo "Error: No file to process for task ${PBS_ARRAY_INDEX}"
fi

echo "Process for task ${PBS_ARRAY_INDEX} finished"