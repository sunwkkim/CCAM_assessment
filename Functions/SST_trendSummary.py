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
    
    ds = xr.open_dataset(input_path)
    
    # 1) Yearly mean of SST
    yearly_mean = ds[variable].resample(time='A').mean()
    
    # 2) Yearly min value of SST
    yearly_min = ds[variable].resample(time='A').min()
    
    # 3) Yearly max value of SST
    yearly_max = ds[variable].resample(time='A').max()
    
    # Combine all summaries into one dataset
    summary_dataset = xr.Dataset({
        'yearly_mean': yearly_mean,
        'yearly_min': yearly_min,
        'yearly_max': yearly_max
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