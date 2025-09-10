#!/usr/bin/env bash

#PBS -N BiasMerge
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -l select=1:ncpus=1:mem=20gb
#PBS -l walltime=100:00:00

module purge
source /opt/sw/spack/qclim/startQclim.sh
spack load cdo

base_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask/GraphicalAbsData"
out_dir="/scratchq/dec2/CCAM/MarineHazards/3_Mask/GraphicalAbsData/ensmean"

# CMIP_paths=($(find "${base_dir}" -type f -name "*CMIPbias*"))
# CCAM_paths=($(find "${base_dir}" -type f -name "*CCAMbias*"))

# cdo -O -v -f nc4 -z zip ensmean "${CMIP_paths[@]}" "${out_dir}/CMIPtosBias_ensmean.nc"
# cdo -O -v -f nc4 -z zip timmean "${out_dir}/CMIPtosBias_ensmean.nc" "${out_dir}/CMIPtosBiasMean.nc"
# cdo -O -v -f nc4 -z zip ensmean "${CCAM_paths[@]}" "${out_dir}/CCAMtosBias_ensmean.nc"
# cdo -O -v -f nc4 -z zip timmean "${out_dir}/CCAMtosBias_ensmean.nc" "${out_dir}/CCAMtosBiasMean.nc"

cdo -O -v -f nc4 -z zip timmean "${base_dir}/tos_ACCESS-CM2_historical_r2i1p1f1_CCAM10oc_aus-10i_QLD10km_day_198001_201412_CCAMbias.nc" "${out_dir}/tos_ACCESS-CM2_historical_r2i1p1f1_CCAM10oc_aus-10i_QLD10km_day_198001_201412_CCAMbias.nc"
cdo -O -v -f nc4 -z zip timmean "${base_dir}/tos_ACCESS-CM2_historical_r2i1p1f1_CMIP6_aus-10i_QLD10km_day_198001_201412_CMIPbias.nc" "${out_dir}/tos_ACCESS-CM2_historical_r2i1p1f1_CMIP6_aus-10i_QLD10km_day_198001_201412_CMIPbias.nc"