#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Nov 6 2024

Script to calculate probability density functions (PDFs) that in turn are used to compute Perkin's score

env: env-iris

@author: Modified histogram.py in ~/repositories/_archive/climate-analysis/aggregation by skim
"""
# Load modules
import sys
import os
import glob
import datetime
import argparse
import numpy as np
import xarray as xr
import dask
import dask.array as da
import logging
import cftime
import csv

# Append function path
sys.path.append("/export/home/qclim/skim/MarineHazards/CCAM_assessment/Codes/Functions")
from shared import *

# Logger config
logger = logging.getLogger(__name__)
handler = logging.StreamHandler(sys.stderr)
logger.setLevel(logging.INFO)
handler.setLevel(logging.INFO)
formatter = logging.Formatter('%(asctime)s %(name)s [%(levelname)7s] %(message)s')
handler.setFormatter(formatter)
logger.addHandler(handler)

# Function list
def get_metadata(metadata_path):
    fields = os.path.basename(metadata_path).split('_')

    metadata = {
            'model': fields[1],
            'experiment': fields[2],
            'variant': fields[3],
            'downscaler': fields[4],
            'domain': fields[5],
            'resolution': fields[6],
            'frequency': fields[7]
        }
    return metadata

def get_dataset(file_path, variable):
    ''' Get data from file with defined time slice '''
    # Open dataset
    if os.path.isdir(file_path):
        # Open dataset from multiple files if a directory is provided
        file_paths = glob.glob(
            os.path.join(file_path,
            '{:s}_*_*_*_r*_g*_????????-????????.nc'.format(variable)))
        if len(file_paths) == 0:
            logger.warning(file_path)
        else:
            dataset = xr.open_mfdataset(
                file_paths, combine='by_coords')
            metadata_path = file_paths[0]
    else:
        # Open dataset from a file if the file path is provided
        file_paths = [file_path]
        dataset = xr.open_dataset(file_path)
        metadata_path = file_path

    logger.debug(metadata_path)

    return dataset, metadata_path

def get_season(dataset, season, start_year, end_year, variable):
    ''' Subset a season from data '''
    # Define time slice
    if season == 'djf':
        time_slice = slice(
            f'{start_year-1}-12-01', f'{end_year}-11-30')
    elif season == 'ndjfma':
        if type(dataset.time.values[0]) is cftime.Datetime360Day:
            logger.warning('360_day')
            time_slice = slice(
                f'{start_year-1}-11-01', f'{end_year}-10-30')
        else:
            time_slice = slice(
                f'{start_year-1}-11-01', f'{end_year}-10-31')
    else:
        if type(dataset.time.values[0]) is cftime.Datetime360Day:
            logger.warning('360_day')
            time_slice = slice(
                f'{start_year}-01-01', f'{end_year}-12-31')
        else:
            time_slice = slice(
                f'{start_year}-01-01', f'{end_year}-12-31')

    # Define transformations
    if dataset[variable].units in ('K', 'kelvin'):
        add_offset = -273.15
    else:
        add_offset = 0.0

    # Extract data
    logger.debug('Extracting years')
    years = dataset[variable].sel(time=time_slice)
    
    if not season == "annual":
        logger.debug('Extracting season')
        with dask.config.set(**{'array.slicing.split_large_chunks': True}):
            data = years.sel(time=is_season(years.time.dt.month, season))
    else:
        data = years

    # Convert units
    if not (add_offset == 0.0):
        data = data + add_offset

    return data

def subset_data(file_path, season, start_year, end_year, variable):
    ''' Subset data to a time range '''
    dataset, metadata_path = get_dataset(file_path, variable)
    data = get_season(dataset, season, start_year, end_year, variable)
    metadata = get_metadata(metadata_path)

    return data, metadata

def compute_histogram(grid_cell_data, bins):
    # Compute histogram
    hist, edges = np.histogram(grid_cell_data, bins=bins, density=True)
    return hist

def compute_PDF(file_path, variable, season, project, start_year, end_year, output_path):
    ''' Compute PDF '''
    # Define PDF bins
    # Air temperature
    tas_array = np.arange(0, 40, 0.1)
    tas_array = np.round(tas_array, decimals=2)

    # Skin temperature
    ts_array = np.arange(0, 40, 0.1)
    ts_array = np.round(ts_array, decimals=2)

    # SST
    tos_array = np.arange(0, 40, 0.1)
    tos_array = np.round(tos_array, decimals=2)

    # Observations
    Obs_array = np.arange(0, 40, 0.1)
    Obs_array = np.round(Obs_array, decimals=2) 

    bins_map = {
        'tas':tas_array, 'tas_day':tas_array, 'tas_2x':tas_array, 'tas_mean':tas_array, 'tas_scr':tas_array, 'tas_stn':tas_array,
        'ts':ts_array, 'ts_day':ts_array, 'ts_2x':ts_array, 'ts_mean':ts_array, 'ts_scr':ts_array, 'ts_stn':ts_array,
        'tos':tos_array, 'tos_day':tos_array, 'tos_2x':tos_array, 'tos_mean':tos_array, 'tos_scr':tos_array, 'tos_stn':tos_array,
        'sst':Obs_array
    }

    bins = bins_map[variable]

    subsetted_data, metadata = subset_data(file_path, season, start_year, end_year, variable)        
    subsetted_data = subsetted_data.where(subsetted_data < 1000) # remove land values
    finites = subsetted_data.count().compute().values
    logger.info('{:d} {}'.format(finites, subsetted_data.shape))

    variable_map = {
        'tas' : 'AirTemp',
        'ts' : 'SkinTemp',
        'tos' : 'SST',
        'sst':'Obs_SST'
    }

    # Calculate the PDF for each grid cell using xarray.apply_ufunc
    # `vectorize=True` allows passing arrays to compute_histogram
    pdfs = xr.apply_ufunc(compute_histogram, 
        subsetted_data, kwargs={'bins': bins},
        input_core_dims=[['time']],  # 'time' dimension will be reduced by histogram
        output_core_dims=[['bin_centers']],  # New dimension for histogram bins
        vectorize=True, 
        dask='parallelized', 
        output_dtypes=[float],
        output_sizes={'bin_centers': len(bins) - 1},
        dask_gufunc_kwargs={'allow_rechunk': True}
    )

    # Convert Dask array to a NumPy array for CSV writing
    pdfs_computed = pdfs.compute()

    # Prepare data for CSV output
    header_cols = [
        'Latitude','Longitude','Season', 'Variable', 'Project', 
        'Domain', 'Downscaler', 'Region', 
        'Model', 'Experiment', 'Variant', 'Epoch', 'NumValues'
    ]
    
    header_cols.extend(bins)

    with open(output_path, 'w', newline='') as csvfile:
        writer = csv.writer(csvfile)
        writer.writerow(header_cols)
        rows = []

        for lat_idx in range(subsetted_data.sizes['lat']):
            for lon_idx in range(subsetted_data.sizes['lon']):
                pdf_vals = pdfs_computed.isel(lat=lat_idx, lon=lon_idx).values
                lat_val = round(float(subsetted_data['lat'].isel(lat=lat_idx).item()),2)
                lon_val = round(float(subsetted_data['lon'].isel(lon=lon_idx).item()),2)

                # Ignore empty grid cells or those with all-NaN values
                # This is now disabled to output all grids for grid-level comparison - Ignore warning message re: NaN values for a number of grids
                # if np.isnan(pdf_vals).all():
                #     continue

                row = [
                    lat_val, lon_val, season, variable, project, 
                    metadata.get('domain', ''), metadata.get('downscaler', ''),
                    '', metadata.get('model', ''), metadata.get('experiment', ''), 
                    metadata.get('variant', ''), f'{start_year}-{end_year}',
                    int(subsetted_data.isel(lat=lat_idx, lon=lon_idx).count()), 
                ] + pdf_vals.tolist()
                rows.append(row)

        writer.writerows(rows)

    print(f"CSV file has been created at {output_path}")

if __name__ == '__main__':

    parser = argparse.ArgumentParser(description='Compute probability distribution function')

    parser.add_argument('file_path', type=str)
    parser.add_argument('variable', type=str)
    parser.add_argument('season', type=str)
    parser.add_argument('--project', type=str)
    parser.add_argument('--start-year', type=int)
    parser.add_argument('--end-year', type=int)
    parser.add_argument('--output-path', type=str)

    args = parser.parse_args()
    logger.info(args)

    result = compute_PDF(
        file_path=args.file_path,
        variable=args.variable,
        season=args.season,
        project=args.project,
        start_year=args.start_year,
        end_year=args.end_year,
        output_path=args.output_path
    )