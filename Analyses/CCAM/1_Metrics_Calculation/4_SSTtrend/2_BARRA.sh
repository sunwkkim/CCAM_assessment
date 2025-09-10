#!/usr/bin/env bash

#PBS -N BARRA_summary
#PBS -A qccceclim
#PBS -p 10
#PBS -j oe
#PBS -o /scratch/qclimdata/CMIP6_2022/CCAM/Derived/MarineHazards/logs
#PBS -l select=1:ncpus=1:mem=30gb
#PBS -l walltime=24:00:00

module purge

# Activate Python virtual environment
source /export/home/qclim/miniconda3/etc/profile.d/conda.sh
conda activate env-fiona-animate

# Shell variables
internal_var="sst"
script_path="/export/home/qclim/skim/MarineHazards/CCAM_assessment/Functions/SST_trendSummary.py"
source_data="/scratchq/dec2/CCAM/MarineHazards/3_Mask/Obs/sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"
outdir="/scratchq/dec2/CCAM/MarineHazards/4_ErrorEval/SST_trend/Obs"

echo "Analysing ${source_data}"
echo "Data path: ${source_data}"
echo "Output Directory: ${outdir}"
echo "Variable: ${internal_var}"

python ${script_path} ${source_data} ${outdir} ${internal_var}