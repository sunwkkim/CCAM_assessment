"""
Script to compute temperature anomalies at sea - Degree heating weeks

Created on Wed Feb 05 2025

@author: Sun Kim
"""

#%% Import modules
import xarray as xr
import dask
import sys
import numpy as np
import pandas as pd
from datetime import date
from scipy.stats import linregress
import datetime
import argparse
import os

#%% Function block
def dhw(sst, time_array=None, month_array=None, climYears=[1985,2012]):
    """
    Calculate Degree Heating Weeks (DHW) using climatology adjusted for climate drift
    via linear regression. This follows the method described in Heron et al. (2015).
    
    Input:
    - sst: sea surface temperature numpy array
    - time_array: list of datetime.datetime objects
    - month_array: numpy array of corresponding month indices for each time_array element
    - climYears: list of two integers [start_year, end_year]
    """
    
    # Filter sst and time using climatological years
    clim_start, clim_end = climYears
    clim_filter = [(clim_start <= arr.year <= clim_end) for arr in time_array]
    sst_clim_years = sst[clim_filter]
    time_array_clim_years = [time_array[i] for i in range(len(time_array)) if clim_filter[i]]
    month_array_clim_years = month_array[clim_filter]
    
    # Calculate the monthly means (MM) within the climatological years
    MM = np.array([sst_clim_years[month_array_clim_years == month].mean() 
                   for month in range(1, 13)])
    
    # Perform linear regression for each calendar month to adjust for climate drift
    adjusted_MM = np.empty_like(MM)
    for month in range(1, 13):
        # Extract the times and temperatures for the current month across all years
        month_times = [time.year + (time.month - 1) / 12 for time, m in zip(time_array_clim_years, month_array_clim_years) if m == month]
        month_ssts = sst_clim_years[month_array_clim_years == month]
        
        # Perform the linear regression
        slope, intercept, _, _, _ = linregress(month_times, month_ssts)
        
        # Set the adjusted MM for this month to the historical time point (early 1988)
        correction_factor = 1988.286
        adjusted_MM[month - 1] = slope * correction_factor + intercept
    
    # Max Monthly Mean (MMM) calculation using adjusted monthly mean (MM) values
    MMM = np.max(adjusted_MM)
    
    # Hot Spot (HS) calculation
    HS = np.maximum(sst - MMM, 0)
    
    # Degree Heating Weeks (DHW) calculation
    threshold = 1.0  # Impose a threshold
    masked_HS = np.where(HS >= threshold, HS, 0)

    # Convert the masked HS from degree-days to degree-weeks before summing
    masked_HS_weekly = masked_HS / 7

    # Calculate Degree Heating Weeks (DHW) using the weekly converted HS values
    DHW = np.zeros_like(masked_HS_weekly)

    # Accumulate weekly heat stress in a rolling window
    for i in range(len(masked_HS_weekly)):
        window_start_index = max(i - 83, 0)
        DHW[i] = masked_HS_weekly[window_start_index:i + 1].sum()

    # Building the output dictionary
    return {
        "Date": time_array,
        "DHW": DHW.tolist()
    }

def save_to_netcdf(lat, lon, time, dhw_data, output_nc_path):
    """
    Save the calculated Degree Heating Weeks (DHW) data to a NetCDF file.

    - lat: 1D array of latitude values
    - lon: 1D array of longitude values
    - time: 1D array of time values
    - dhw_data: 3D array of calculated DHW values 
    - output_nc_path: the output file path for the NetCDF file
    """
    ds_out = xr.Dataset({
        'DHW': (['time', 'lat', 'lon'], dhw_data)
    }, coords={
        'time': time,
        'lat': lat,
        'lon': lon
    })

    ds_out.to_netcdf(output_nc_path, encoding={'time': {'dtype': 'float64'}})

#%% Argument parser for terminal
if __name__ == '__main__':

    parser = argparse.ArgumentParser(description='Compute Marine Heatwaves')

    parser.add_argument('file_path', type=str)
    parser.add_argument('variable', type=str)
    parser.add_argument('output_path', type=str)
    parser.add_argument('ncdf_path', type=str)

    args = parser.parse_args()
    
    try:
        ds = xr.open_dataset(args.file_path)
        da = ds[args.variable]
        da = da.fillna(0)  # Fill NaN grids with 0 - handled later before writing data
        
        # time_array conversion - observations and models have different formats
        if da['time'].values.dtype == object:
            time_array = np.array([datetime.datetime(data.year, data.month, data.day) for data in da['time'].values])
        else:
            time_array = [pd.to_datetime(data).to_pydatetime() for data in da['time'].values]
        
        month_array = np.array([time_array[i].month for i in range(len(time_array))])
        
        result = xr.apply_ufunc(dhw,
                                da,
                                kwargs={"time_array": time_array,
                                        "month_array": month_array,
                                        "climYears": [1985,2012]},
                                input_core_dims=[["time"]],
                                vectorize=True,
                                dask="parallelized")
        
        result_dicts = result.to_series().tolist()
        coords_list = result.coords.to_index()

        first_df = True
        
        for i in range(len(result_dicts)):
            tmp_df = pd.DataFrame(result_dicts[i])
            
            # Skip empty grids
            if len(tmp_df) == 0:
                continue
                
            lat_val = round(coords_list[i][0], 2)
            lon_val = round(coords_list[i][1], 2)
            
            tmp_df['lat'] = lat_val
            tmp_df['lon'] = lon_val
            
            if first_df:
                tmp_df.to_csv(args.output_path, mode='w', index=False, header=True)
                first_df = False
            else:
                tmp_df.to_csv(args.output_path, mode='a', index=False, header=False)
        
        # Save as NetCDF
        lat_vals = da['lat'].values
        lon_vals = da['lon'].values
        time_vals = pd.to_datetime(time_array)
        dhw_data = np.array([d['DHW'] for d in result_dicts])
        
        # Reshape the 2D array into a 3D array with dimensions (time, lat, lon)
        dhw_data_3d = dhw_data.reshape((len(lat_vals), len(lon_vals), len(time_vals)))
        # Transpose the array to match the (time, lat, lon) dimension order
        dhw_data_3d = dhw_data_3d.transpose(2, 0, 1)

        # Extract the base file name without extension from output_path
        base_file_name = os.path.splitext(os.path.basename(args.output_path))[0]
        output_nc_file_name = base_file_name + '.nc'
        
        # Combine the directory and file name to create the full path for the NetCDF file
        output_nc_path = os.path.join(args.ncdf_path, output_nc_file_name)

        # Call the function to save as NetCDF
        save_to_netcdf(lat_vals, lon_vals, time_vals, dhw_data_3d, output_nc_path)

    except Exception as e:
        print("Failed to open or process dataset: " + str(e))