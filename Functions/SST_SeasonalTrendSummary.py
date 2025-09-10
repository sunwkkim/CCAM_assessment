'''
Summarise temporal mean and trend of SST ncdf files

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
    
    spring = [10, 11, 12]
    summer = [1, 2, 3]
    autumn = [4, 5, 6]
    winter = [7, 8, 9]
    
    ds = xr.open_dataset(input_path)
    spring_ds = ds.sel(time=(ds['time'].dt.month.isin(spring)))
    summer_ds = ds.sel(time=(ds['time'].dt.month.isin(summer)))
    autumn_ds = ds.sel(time=(ds['time'].dt.month.isin(autumn)))
    winter_ds = ds.sel(time=(ds['time'].dt.month.isin(winter)))
    
    # Seasonal mean of SST
    spring_mean = spring_ds[variable].resample(time='A').mean()
    summer_mean = summer_ds[variable].resample(time='A').mean()
    autumn_mean = autumn_ds[variable].resample(time='A').mean()
    winter_mean = winter_ds[variable].resample(time='A').mean()
    
    
    # Combine all summaries into one dataset
    summary_dataset = xr.Dataset({
        'spring_mean': spring_mean,
        'summer_mean': summer_mean,
        'autumn_mean': autumn_mean,
        'winter_mean': winter_mean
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