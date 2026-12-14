#!/usr/bin/env python3
# -*- coding: utf-8 -*-

import pandas as pd
import matplotlib.pyplot as plt
import os
import numpy as np

# Load data

for year in range(2019, 2024):
    print('-'*80)
    print(f'Importing Data for {year}')
    input_file=f"../../Data/data_axle/processed/num_tract_moves_all_{year}.dta"
    df = pd.read_stata(input_file)
    df = df.rename(columns={'nummoves': f'nummoves_{year}'})
    df = df.drop(['state1', 'county1', 'state2', 'county2'], axis=1)
    
    if year==2019:
        data = df
        data['nummoves']=data[f'nummoves_{year}']
        
        
        
    else:
        data = pd.merge(df, data, on=['statefips1', 'countyfips1', 'tract1', 
                                      'statefips2', 'countyfips2', 'tract2'], how='inner')
        
        data['nummoves']=data['nummoves']+data[f'nummoves_{year}']



# merge with tract neighborhood data in Boston/Chicago/All
mast_neighborhoods=pd.read_csv('../data/input/mast_tract_to_district_crosswalk.csv')

mast_chicago=mast_neighborhoods[mast_neighborhoods['cbsa_title']=='Chicago-Naperville-Elgin, IL-IN-WI']
mast_chicago=mast_chicago[['geoid10', 'district_id']]

mast_boston=mast_neighborhoods[mast_neighborhoods['cbsa_title']=='Boston-Cambridge-Newton, MA-NH']
mast_boston=mast_boston[['geoid10', 'district_id']]

mast_all=mast_neighborhoods[['geoid10', 'district_id']]


data['statefips1']  = data['statefips1'].astype(str).str.zfill(2)
data['countyfips1'] = data['countyfips1'].astype(str).str.zfill(3)
data['tract1']  = data['tract1'].astype(str).str.zfill(6)

data['geoid10_source'] = data['statefips1'] + data['countyfips1'] + data['tract1']
data['geoid10_source'] = data['geoid10_source'].astype(int)

data['statefips2']  = data['statefips2'].astype(str).str.zfill(2)
data['countyfips2'] = data['countyfips2'].astype(str).str.zfill(3)
data['tract2']  = data['tract2'].astype(str).str.zfill(6)

data['geoid10_dest'] = data['statefips2'] + data['countyfips2'] + data['tract2']
data['geoid10_dest'] = data['geoid10_dest'].astype(int)



merged_chicago=pd.merge(data, mast_chicago, left_on="geoid10_source", right_on="geoid10",  how="left")
merged_chicago = merged_chicago.rename(columns={'district_id': 'district_source'})
merged_chicago = merged_chicago.drop(['geoid10'], axis=1)


merged_chicago=pd.merge(merged_chicago, mast_chicago, left_on="geoid10_dest", right_on="geoid10",  how="left")
merged_chicago = merged_chicago.rename(columns={'district_id': 'district_dest'})
merged_chicago = merged_chicago.drop(['geoid10'], axis=1)

merged_chicago['district_source'] = merged_chicago['district_source'].fillna('000')
merged_chicago['district_dest'] = merged_chicago['district_dest'].fillna('000')


merged_boston=pd.merge(data, mast_boston, left_on="geoid10_source", right_on="geoid10",  how="left")
merged_boston = merged_boston.rename(columns={'district_id': 'district_source'})
merged_boston = merged_boston.drop(['geoid10'], axis=1)

merged_boston=pd.merge(merged_boston, mast_boston, left_on="geoid10_dest", right_on="geoid10",  how="inner")
merged_boston = merged_boston.rename(columns={'district_id': 'district_dest'})
merged_boston = merged_boston.drop(['geoid10'], axis=1)
merged_boston['district_source'] = merged_boston['district_source'].fillna('000')
merged_boston['district_dest'] = merged_boston['district_dest'].fillna('000')

chicago_nbhd_move = merged_chicago.groupby(['district_source', 'district_dest'], as_index=False)['nummoves'].sum()
boston_nbhd_move = merged_boston.groupby(['district_source', 'district_dest'], as_index=False)['nummoves'].sum()




merged_all=pd.merge(data, mast_all, left_on="geoid10_source", right_on="geoid10",  how="left")
merged_all = merged_all.rename(columns={'district_id': 'district_source'})
merged_all = merged_all.drop(['geoid10'], axis=1)


merged_all=pd.merge(merged_all, mast_all, left_on="geoid10_dest", right_on="geoid10",  how="left")
merged_all = merged_all.rename(columns={'district_id': 'district_dest'})
merged_all = merged_all.drop(['geoid10'], axis=1)

merged_all['district_source'] = merged_all['district_source'].fillna('000')
merged_all['district_dest'] = merged_all['district_dest'].fillna('000')

all_nbhd_move = merged_all.groupby(['district_source', 'district_dest'], as_index=False)['nummoves'].sum()


# run the pageranks

import networkx as nx

edges = pd.DataFrame(
    {"source": chicago_nbhd_move['district_source'],
     "target": chicago_nbhd_move['district_dest'],
     "weight": chicago_nbhd_move['nummoves'],
    }
)

DG = nx.from_pandas_edgelist(edges, edge_attr=["weight"], create_using=nx.DiGraph())

v=pd.DataFrame.from_dict(nx.pagerank(DG, alpha=0.85,
                                     personalization=None, max_iter=50000,
                                     nstart=None, weight='weight', dangling=None), orient="index")
v=v.rename({0: 'rank'}, axis='columns')
v.reset_index(inplace=True)
v= v.rename({'index':'district_id'}, axis='columns')

chicago_nbhd_rank=v.sort_values(by=['rank'], ascending=False)



chicago_nbhd_rank.to_csv("../data/rank/pagerank_data_axle_chicago_2019_2023.csv", index=False)



edges = pd.DataFrame(
    {"source": boston_nbhd_move['district_source'],
     "target": boston_nbhd_move['district_dest'],
     "weight": boston_nbhd_move['nummoves'],
    }
)

DG = nx.from_pandas_edgelist(edges, edge_attr=["weight"], create_using=nx.DiGraph())

v=pd.DataFrame.from_dict(nx.pagerank(DG, alpha=0.85,
                                     personalization=None, max_iter=50000,
                                     nstart=None, weight='weight', dangling=None), orient="index")
v=v.rename({0: 'rank'}, axis='columns')
v.reset_index(inplace=True)
v= v.rename({'index':'district_id'}, axis='columns')
boston_nbhd_rank=v.sort_values(by=['rank'], ascending=False)


boston_nbhd_rank.to_csv("../data/rank/pagerank_data_axle_boston_2019_2023.csv", index=False)


edges = pd.DataFrame(
    {"source": all_nbhd_move['district_source'],
     "target": all_nbhd_move['district_dest'],
     "weight": all_nbhd_move['nummoves'],
    }
)

DG = nx.from_pandas_edgelist(edges, edge_attr=["weight"], create_using=nx.DiGraph())

v=pd.DataFrame.from_dict(nx.pagerank(DG, alpha=0.85,
                                     personalization=None, max_iter=50000,
                                     nstart=None, weight='weight', dangling=None), orient="index")
v=v.rename({0: 'rank'}, axis='columns')
v.reset_index(inplace=True)
v= v.rename({'index':'district_id'}, axis='columns')
all_nbhd_rank=v.sort_values(by=['rank'], ascending=False)


all_nbhd_rank.to_csv("../data/rank/pagerank_data_axle_all_nbhd_2019_2023.csv", index=False)








