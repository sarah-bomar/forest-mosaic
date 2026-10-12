#9.30.26 Data Analysis

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
import scipy.stats as stats

# 1. Load Data and Prepare Variables
df = pd.read_csv("02_Data/processed/ch1_2026_dem_fuel_ground.csv")

# Fill missing values for cover columns with 0
cover_cols = ['Bare_Soil', 'Leaf_Litter', 'Native_Forbs', 'Woody_Mesic', 'Woody_Pyrophytic', 
              'Native_Grasses', 'Invasive', 'Moss_and_Lichen', 'Ferns', 'Live_Tree', 'UNCLASSIFIED', 'Woody_Conifer']
df[cover_cols] = df[cover_cols].fillna(0)

# Create aggregated Herbaceous Cover variable
df['Native_Herb'] = df['Native_Forbs'] + df['Native_Grasses'] + df['Ferns']

# Map Subsite code to Treatment classes ('Burned' vs 'Control')
df['Treatment'] = df['Subsite'].astype(str).str[0].map({'B': 'Burned', 'U': 'Control', 'u': 'Control'})

dem_vars = ['elevation', 'slope_deg', 'trasp', 'tpi', 'twi']
response_vars = ['duff_depth_cm', 'Native_Herb', 'Woody_Pyrophytic', 'Woody_Mesic', 'mid_mesic', 'Mg_ha_FWD_total', 'Mg_ha_CWD_total', 'Invasive']


# 2. Summary Statistics & Correlations
print("=== Continuous Variable Ranges Across Dataset ===")
print(df[dem_vars].describe().round(3))

# Mean values by Site x Treatment for continuous DEM variables
site_dem_summary = df.groupby(['Site', 'Treatment'])[dem_vars].mean().round(2)
print("\n=== Mean DEM Variables by Site x Treatment ===")
print(site_dem_summary)

# Spearman correlations between DEM variables and Response Variables
corr_matrix = pd.DataFrame(index=dem_vars, columns=response_vars)
for dem in dem_vars:
    for resp in response_vars:
        corr_matrix.loc[dem, resp] = df[dem].corr(df[resp], method='spearman')

print("\n=== Spearman Correlations: DEM Gradients vs Response Variables ===")
print(corr_matrix.astype(float).round(3))


# 3. Overall Gradient Slopes (Linear Regression) by Treatment
gradients = ['elevation', 'slope_deg', 'trasp', 'tpi', 'twi']
responses = ['duff_depth_cm', 'Native_Herb', 'mid_mesic', 'Woody_Pyrophytic', 'Invasive']

slope_df = []
for resp in responses:
    for dem in gradients:
        for trt in ['Control', 'Burned']:
            sub = df[df['Treatment'] == trt].dropna(subset=[dem, resp])
            if len(sub) > 10:
                slope, intercept, r_val, p_val, std_err = stats.linregress(sub[dem], sub[resp])
                slope_df.append({
                    'Response': resp,
                    'DEM_Gradient': dem,
                    'Treatment': trt,
                    'Slope_Beta': round(slope, 4),
                    'R2': round(r_val**2, 3),
                    'Correlation_r': round(r_val, 3)
                })

slope_summary = pd.DataFrame(slope_df)
print("\n=== Gradient Slopes (Beta) & Correlations by Treatment ===")
print(slope_summary)


# 4. Site-Specific Gradient Trends
site_slopes = []
for site in df['Site'].unique():
    for trt in ['Control', 'Burned']:
        sub = df[(df['Site'] == site) & (df['Treatment'] == trt)]
        if len(sub) > 3:
            for dem in ['trasp', 'twi', 'elevation', 'slope_deg', 'tpi']:
                for resp in ['duff_depth_cm', 'Native_Herb', 'mid_mesic']:
                    s = sub.dropna(subset=[dem, resp])
                    if len(s) > 3:
                        slope, intercept, r_val, p_val, std_err = stats.linregress(s[dem], s[resp])
                        site_slopes.append({
                            'Site': site,
                            'Treatment': trt,
                            'DEM_Gradient': dem,
                            'Response': resp,
                            'Slope_Beta': round(slope, 3),
                            'R2': round(r_val**2, 3)
                        })

site_slopes_df = pd.DataFrame(site_slopes)
print("\n=== Site-Specific Gradient Trends ===")
print(site_slopes_df)


# 5. Visualizations: 5x2 Plot for Duff Depth & Native Herb Cover
fig, axes = plt.subplots(5, 2, figsize=(15, 20))
fig.suptitle('Response Variables along All 5 DEM Gradients', fontsize=16, fontweight='bold', y=0.995)

gradient_names = {
    'elevation': 'Elevation (m)',
    'slope_deg': 'Slope Angle (deg)',
    'trasp': 'TRASP Aspect Index (0=Cool, 1=Warm)',
    'tpi': 'Topographic Position Index (TPI)',
    'twi': 'Topographic Wetness Index (TWI)'
}

for idx, g in enumerate(['elevation', 'slope_deg', 'trasp', 'tpi', 'twi']):
    # Column 1: Duff Depth
    sns.scatterplot(data=df, x=g, y='duff_depth_cm', hue='Treatment', style='Site', ax=axes[idx, 0], palette={'Control':'teal', 'Burned':'coral'}, alpha=0.7, s=50)
    sns.regplot(data=df[df['Treatment']=='Control'], x=g, y='duff_depth_cm', ax=axes[idx, 0], color='teal', scatter=False, label='Control Trend')
    sns.regplot(data=df[df['Treatment']=='Burned'], x=g, y='duff_depth_cm', ax=axes[idx, 0], color='coral', scatter=False, label='Burned Trend')
    axes[idx, 0].set_title(f'Duff Depth vs. {gradient_names[g]}', fontweight='bold', fontsize=11)
    axes[idx, 0].set_xlabel(gradient_names[g])
    axes[idx, 0].set_ylabel('Duff Depth (cm)')
    
    # Column 2: Native Herb Cover
    sns.scatterplot(data=df, x=g, y='Native_Herb', hue='Treatment', style='Site', ax=axes[idx, 1], palette={'Control':'teal', 'Burned':'coral'}, alpha=0.7, s=50)
    sns.regplot(data=df[df['Treatment']=='Control'], x=g, y='Native_Herb', ax=axes[idx, 1], color='teal', scatter=False, label='Control Trend')
    sns.regplot(data=df[df['Treatment']=='Burned'], x=g, y='Native_Herb', ax=axes[idx, 1], color='coral', scatter=False, label='Burned Trend')
    axes[idx, 1].set_title(f'Native Herb Cover (%) vs. {gradient_names[g]}', fontweight='bold', fontsize=11)
    axes[idx, 1].set_xlabel(gradient_names[g])
    axes[idx, 1].set_ylabel('Native Herb Cover (%)')

plt.tight_layout(rect=[0, 0, 1, 0.99])
plt.savefig('all_dem_gradients_vs_duff_herb.png', dpi=300)
plt.show()

# 6. Visualizations: 5x2 Plot for Midstory Mesics & Pyrophytic Regen
fig, axes = plt.subplots(5, 2, figsize=(15, 20))
fig.suptitle('Midstory Mesics & Pyrophytic Regen along All 5 DEM Gradients', fontsize=16, fontweight='bold', y=0.995)

for idx, g in enumerate(['elevation', 'slope_deg', 'trasp', 'tpi', 'twi']):
    # Column 1: Midstory Mesic Stems
    sns.scatterplot(data=df, x=g, y='mid_mesic', hue='Treatment', style='Site', ax=axes[idx, 0], palette={'Control':'teal', 'Burned':'coral'}, alpha=0.7, s=50)
    sns.regplot(data=df[df['Treatment']=='Control'], x=g, y='mid_mesic', ax=axes[idx, 0], color='teal', scatter=False)
    sns.regplot(data=df[df['Treatment']=='Burned'], x=g, y='mid_mesic', ax=axes[idx, 0], color='coral', scatter=False)
    axes[idx, 0].set_title(f'Midstory Mesic Stems vs. {gradient_names[g]}', fontweight='bold', fontsize=11)
    axes[idx, 0].set_xlabel(gradient_names[g])
    axes[idx, 0].set_ylabel('Midstory Mesic Stems')
    
    # Column 2: Woody Pyrophytic
    sns.scatterplot(data=df, x=g, y='Woody_Pyrophytic', hue='Treatment', style='Site', ax=axes[idx, 1], palette={'Control':'teal', 'Burned':'coral'}, alpha=0.7, s=50)
    sns.regplot(data=df[df['Treatment']=='Control'], x=g, y='Woody_Pyrophytic', ax=axes[idx, 1], color='teal', scatter=False)
    sns.regplot(data=df[df['Treatment']=='Burned'], x=g, y='Woody_Pyrophytic', ax=axes[idx, 1], color='coral', scatter=False)
    axes[idx, 1].set_title(f'Pyrophytic Cover (%) vs. {gradient_names[g]}', fontweight='bold', fontsize=11)
    axes[idx, 1].set_xlabel(gradient_names[g])
    axes[idx, 1].set_ylabel('Pyrophytic Cover (%)')

plt.tight_layout(rect=[0, 0, 1, 0.99])
plt.savefig('all_dem_gradients_vs_mesic_pyro.png', dpi=300)
plt.show()