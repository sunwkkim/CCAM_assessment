'''
Calculates Perkins skill score between observations and model data
Updated script to calculate score for each grid

Created by: Kenneth Wong, modified by SC. Class conversion to functions by SK (source file: ~/repositories/model-analysis/MIPS/python_scripts/2_calc_perkins.py)

'''

#%% Import packages
import pandas as pd
import numpy as np
import glob
import argparse

#%%
def Perkins(obs_dir, data_dir, 
            variable, model, experiment, variant, downscaler, 
            startyear, endyear, project, region, output_dir):
    
    obs = dict() # dictionary for observation data
    mod = dict() # dictionary for model data

    if variable == "tos":
        obs_variable = "CCI"
    elif variable == "tas":
        obs_variable = "BARRA"

    # Read observed histograms
    print("Reading observed histogram")

    obs_path = f"{obs_dir}/{obs_variable}_{region}_*_dayDist_*.csv"
    dfs = [pd.read_csv(x).drop(['NumValues'], axis=1) for x in glob.glob(obs_path)]

    obs[obs_variable] = pd.concat(dfs)
    edges = np.array([float(x) for x in obs[obs_variable].columns[12:].values])
    obs_width = np.diff(edges)

    # Assign region value
    obs[obs_variable].loc[:,"Region"] = region

    # Read model histograms
    print("Reading model histograms")

    data_path = f"{data_dir}/{variable}_{region}_*_dayDist_{model}_{experiment}_{variant}_{downscaler}_*_*.csv"
    dfs = [pd.read_csv(x).drop(['NumValues'], axis=1) for x in glob.glob(data_path)]

    mod[variable] = pd.concat(dfs)

    # Assign region value
    mod[variable].loc[:,"Region"] = region

    # Calculate Perkins skill score
    print('Calculating Perkins Skill Scores')

    outDF = mod[variable].iloc[:,:12].copy()
    outDF['Perkins'] = np.nan
    outDF['Perkins-10'] = np.nan
    outDF['Perkins-90'] = np.nan
    outDF['Distance'] = np.nan
    outDF = outDF.reset_index(drop=True)

    for i in range(len(mod[variable])):
        mod_i = mod[variable].iloc[i,:]

        tmp_df = pd.DataFrame({
            "mod": mod_i.iloc[12:-1].values.astype(float).flatten(),
            "obs": obs[obs_variable].loc[(obs[obs_variable].Season == mod_i.Season) &
                                         (obs[obs_variable].Longitude == mod_i.Longitude) &
                                         (obs[obs_variable].Latitude == mod_i.Latitude)].iloc[:,12:-1].values.flatten(),
            "width": obs_width.flatten()})
        
        # Take non-zero observed bins only
        tmp_df = tmp_df[tmp_df['obs'] > 0.0]
        
        # Skip grid with no data (e.g., land)
        if tmp_df.empty:
            continue
        else:
            tmp_df['obs_adj'] = tmp_df['obs'] * tmp_df['width']
            tmp_df['obs_adj'] = tmp_df['obs_adj'] / tmp_df['obs_adj'].sum()
            tmp_df['mod_adj'] = tmp_df['mod'] * tmp_df['width']
            tmp_df['mod_adj'] = tmp_df['mod_adj'] / tmp_df['mod_adj'].sum()
            tmp_df['min'] = tmp_df[['obs_adj','mod_adj']].min(axis=1)
            tmp_df['cdf'] = tmp_df['obs_adj'].cumsum()
            
            # Adjust edge bin to get 0.1 and 0.9 probability ranges
            prob_df = tmp_df.copy()
            df10 = prob_df[prob_df['cdf'] < 0.1]
            df90 = prob_df[prob_df['cdf'] > 0.9]
            
            outDF.loc[i,"Perkins"] = tmp_df['min'].sum()
            outDF.loc[i,"Perkins-10"] = min(df10['mod_adj'].sum(), df10['obs_adj'].sum()) / max(df10['mod_adj'].sum(), df10['obs_adj'].sum())
            outDF.loc[i,"Perkins-90"] = min(df90['mod_adj'].sum(), df90['obs_adj'].sum()) / max(df90['mod_adj'].sum(), df90['obs_adj'].sum())
            
            outDF.loc[i,"Distance"] = 1 - ((1 - outDF.loc[i,"Perkins"])**2 + (1 - outDF.loc[i,"Perkins-10"])**2 + (1 - outDF.loc[i,"Perkins-90"])**2)**0.5

    # Store results in csv file
    print('Writing data to csv file')
    output_path = f"{output_dir}/{variable}_{region}_dayPerkins_{model}_{experiment}_{variant}_{downscaler}_{startyear}-{endyear}.csv"
    outDF.to_csv(output_path, float_format='%.6f', index=False)

    
if __name__ == "__main__":

    parser = argparse.ArgumentParser(
                description='''Creates a netCDF file containing statistics for the differences between observed and modelled data ''', 
                epilog='''Conditions: The input files must be monthly average netCDf files containing the dimensions year, latitude and longitude. ''')
    
    parser.add_argument('obs_dir', nargs='?', help='Source observation data directory')
    parser.add_argument('data_dir', nargs='?', help='Source model data directory')
    parser.add_argument('variable', nargs='?', help='Variable input')
    parser.add_argument('model', nargs='?', help='Model metadata')
    parser.add_argument('experiment', nargs='?', help='Experiment metadata')
    parser.add_argument('variant', nargs='?', help='Variant metadata')
    parser.add_argument('downscaler', nargs='?', help='Downscaler metadata')
    parser.add_argument('startyear', nargs='?', help='Data start year metadata')
    parser.add_argument('endyear', nargs='?', help='Data end year metadata')
    parser.add_argument('project', nargs='?', help='The name of the project e.g. cmip6')
    parser.add_argument('region', nargs='?', help='Regionalisation unit information')
    parser.add_argument('output_dir', nargs='?', help='Output destination directory')

    args = parser.parse_args()

    perkins = Perkins(obs_dir=args.obs_dir,
                      data_dir = args.data_dir,
                      variable = args.variable,
                      model = args.model,
                      experiment = args.experiment,
                      variant = args.variant,
                      downscaler = args.downscaler,
                      startyear = args.startyear,
                      endyear = args.endyear,
                      project = args.project,
                      region = args.region,
                      output_dir = args.output_dir)