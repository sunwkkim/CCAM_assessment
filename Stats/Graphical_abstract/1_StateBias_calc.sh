#!/usr/bin/env bash

#PBS -N BiasCalc
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -l select=1:ncpus=1:mem=20gb
#PBS -l walltime=100:00:00

module purge
source /opt/sw/spack/qclim/startQclim.sh
spack load cdo

base_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask"
out_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask/GraphicalAbsData"

CMIP_dir="${base_dir}/CMIP6/tos"
CCAM_dir="${base_dir}/CCAM/tos"
Obs_path="${base_dir}/Obs/tos_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"

CMIP_paths=($(find "${CMIP_dir}" -type f))
CCAM_paths=($(find "${CCAM_dir}" -type f))

for path in ${CMIP_paths[@]}; do
    file_name="${path%.*}"
    outpath="${file_name}_CMIPbias.nc"

    cdo -O -v -f nc4 -z zip sub "${path}" "${Obs_path}" "${outpath}"
done

for path in ${CCAM_paths[@]}; do
    file_name="${path%.*}"
    outpath="${file_name}_CCAMbias.nc"

    cdo -O -v -f nc4 -z zip sub "${path}" "${Obs_path}" "${outpath}"
done