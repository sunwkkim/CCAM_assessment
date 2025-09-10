#!/usr/bin/env bash

#PBS -N BARRA_process
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=50:mem=20gb
#PBS -l walltime=10:00:00

# Load modules
module purge
module load modpathQCCCE
module load QCEstandard

# File config
in_file="/scratchq/dec2/CCAM/MarineHazards/1_RawData/BARRA/sst_AGCD-05i_ERA5_historical_hres_BOM_BARRA-R2_v1_day_1979-2023_kelvin.nc"
out_file="/scratchq/dec2/CCAM/MarineHazards/2_Regrid/Obs/sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"
grid_file="/scratch/qclimprod/Grids/QLD_oc.grd"

# Date config
start_date="1980-01-01"
end_date="2014-12-31"

# Process config
threads=50

cdo -P ${threads} -O -v -f nc4 -z zip -remapavg,${grid_file} -seldate,${start_date},${end_date} ${in_file} ${out_file}