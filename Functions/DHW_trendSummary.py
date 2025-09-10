'''
Summarise temporal mean and trend of DHW ncdf files

Created by: Sun Kim

'''
#%% Import packages
import xarray as xr
import numpy as np
import pandas as pd
import argparse
from pathlib import Path

#%% Function definition
def process_ncdf_file(input_file, outdir, variable):

    input_path = Path(input_file)
    outdir = Path(outdir)
    
    months = [1, 2, 3]
    
    ds = xr.open_dataset(input_path)
    ds = ds.sel(time=(ds['time'].dt.month.isin(months))) # only summer month when DHW is relevant
    
    # 1) Yearly mean of DHW
    yearly_mean = ds[variable].resample(time='A').mean()
    
    # 2) Cumulative sum of DHW at the end of each year
    cum_sum = ds[variable].cumsum('time').resample(time='A').last()
    
    # 3) Yearly max value of DHW
    yearly_max = ds[variable].resample(time='A').max()
    
    # 4) Yearly counts where DHW goes over threshold 4
    count_over_4 = (ds[variable] > 4).resample(time='A').sum()
    
    # 5) Yearly counts where DHW goes over threshold 8
    count_over_8 = (ds[variable] > 8).resample(time='A').sum()
    
    # Combine all summaries into one dataset
    summary_dataset = xr.Dataset({
        'yearly_mean': yearly_mean,
        'cumulative_sum': cum_sum,
        'yearly_max': yearly_max,
        'count_over_threshold_4': count_over_4,
        'count_over_threshold_8': count_over_8
    })
    
    summary_file = outdir / f'summary_trend_{input_path.name}'
    summary_dataset.to_netcdf(summary_file)
    
    # Close the datasets to free up resources
    ds.close()
    summary_dataset.close()

#%% Define arguments
if __name__ == "__main__":

    parser = argparse.ArgumentParser(description='Process NetCDF file for temporal summary')
    
    parser.add_argument('input_file', type=str, help='Path to the input NetCDF file')
    parser.add_argument('outdir', type=str, help='Path to the output directory')
    parser.add_argument('variable', type=str, help='The name of the data variable to process')

    args = parser.parse_args()

    process_ncdf_file(
        input_file=args.input_file,
        outdir=args.outdir, 
        variable=args.variable
        )