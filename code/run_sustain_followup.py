import os
import pandas
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
import pySuStaIn
import statsmodels.formula.api as smf
from scipy import stats
import sklearn.model_selection

"""
Follow-up SuStaIn analysis script.

This script:
1. Trains a SuStaIn model on baseline data.
2. Applies the trained model to follow-up/new data.
3. Estimates subtype and stage probabilities for new subjects.

Reference:
pySuStaIn:
https://github.com/ucl-pond/pySuStaIn
"""

if __name__ == "__main__":
    # Load baseline dataset (used to train SuStaIn model)
    data = pandas.read_excel('baselinefreesurfer.xlsx')
    # print(data.head())
    print(data.diagnosis.value_counts())
    # Inspect diagnosis distribution and biomarkers.
    # print(data.columns)

    leftfrontal = ['lh_superiorfrontal_volume', 'lh_rostralmiddlefrontal_volume', 'lh_caudalmiddlefrontal_volume',
                   'lh_parsopercularis_volume', 'lh_parstriangularis_volume',
                   'lh_parsorbitalis_volume', 'lh_lateralorbitofrontal_volume', 'lh_medialorbitofrontal_volume',
                   'lh_precentral_volume', 'lh_paracentral_volume', 'lh_frontalpole_volume',
                   'lh_caudalanteriorcingulate_volume', 'lh_rostralanteriorcingulate_volume']

    rightfrontal = ['rh_superiorfrontal_volume', 'rh_rostralmiddlefrontal_volume', 'rh_caudalmiddlefrontal_volume',
                    'rh_parsopercularis_volume', 'rh_parstriangularis_volume',
                    'rh_parsorbitalis_volume', 'rh_lateralorbitofrontal_volume', 'rh_medialorbitofrontal_volume',
                    'rh_precentral_volume', 'rh_paracentral_volume', 'rh_frontalpole_volume',
                    'rh_caudalanteriorcingulate_volume', 'rh_rostralanteriorcingulate_volume']

    leftparietal = ['lh_superiorparietal_volume', 'lh_inferiorparietal_volume', 'lh_supramarginal_volume',
                    'lh_postcentral_volume', 'lh_precuneus_volume', 'lh_posteriorcingulate_volume',
                    'lh_isthmuscingulate_volume']

    rightparietal = ['rh_superiorparietal_volume', 'rh_inferiorparietal_volume', 'rh_supramarginal_volume',
                     'rh_postcentral_volume', 'rh_precuneus_volume', 'rh_posteriorcingulate_volume',
                     'rh_isthmuscingulate_volume']

    lefttemporal = ['lh_superiortemporal_volume', 'lh_middletemporal_volume', 'lh_inferiortemporal_volume',
                    'lh_bankssts_volume', 'lh_fusiform_volume', 'lh_transversetemporal_volume',
                    'lh_temporalpole_volume']

    righttemporal = ['rh_superiortemporal_volume', 'rh_middletemporal_volume', 'rh_inferiortemporal_volume',
                     'rh_bankssts_volume', 'rh_fusiform_volume', 'rh_transversetemporal_volume',
                     'rh_temporalpole_volume']

    leftoccipital = ['lh_lateraloccipital_volume', 'lh_lingual_volume', 'lh_cuneus_volume', 'lh_pericalcarine_volume']

    rightoccipital = ['rh_lateraloccipital_volume', 'rh_lingual_volume', 'rh_cuneus_volume', 'rh_pericalcarine_volume']

    data['leftfrontal'] = data[leftfrontal].sum(axis=1)
    data['rightfrontal'] = data[rightfrontal].sum(axis=1)
    data['leftparietal'] = data[leftparietal].sum(axis=1)
    data['rightparietal'] = data[rightparietal].sum(axis=1)
    data['lefttemporal'] = data[lefttemporal].sum(axis=1)
    data['righttemporal'] = data[righttemporal].sum(axis=1)
    data['leftoccipital'] = data[leftoccipital].sum(axis=1)
    data['rightoccipital'] = data[rightoccipital].sum(axis=1)

    biomarkers = data.columns[
        [209, 213, 214, 216, 220, 221, 227, 237, 261, 271, 292, 293, 294, 295, 296, 297, 298, 299]]
    print(biomarkers)

    zdata = pandas.DataFrame(data, copy=True)
    for biomarker in biomarkers:
        mod = smf.ols('%s ~ Age + Gender + EDUTotal + TIV' % biomarker,
                      # Fit regression model to adjust for covariates.
                      data=data[data.diagnosis == 0]  # Fit model using control group only.
                      ).fit()  # Fit model.
        # print(mod.summary())
        predicted = mod.predict(data[['Age', 'Gender', 'EDUTotal', 'TIV']])  # , biomarker
        w_score = (data.loc[:, biomarker] - predicted) / mod.resid.std()
        zdata.loc[:, biomarker] = -1 * w_score
    zdata = zdata[zdata.diagnosis == 1]

    N = len(biomarkers)
    SuStaInLabels = biomarkers
    Z_vals = np.array([[1, 2, 3]] * N)  # Z-scores for each biomarker
    Z_max = np.array([5] * N)  # maximum z-score
    N_startpoints = 25
    N_S_max = 5
    N_iterations_MCMC = int(1e6)
    output_folder = os.path.join(os.getcwd(), 'WorkshopOutput')
    dataset_name = 'WorkshopOutput'
    # Initialize SuStaIn model using baseline data
    sustain_input = pySuStaIn.ZscoreSustain(
        zdata[biomarkers].values,
        Z_vals,
        Z_max,
        SuStaInLabels,
        N_startpoints,
        N_S_max,
        N_iterations_MCMC,
        output_folder,
        dataset_name,
        True)

    # Load follow-up dataset (new data to be staged)
    data = pandas.read_excel('cnandfollowmci.xlsx')
    # print(data.head())
    print(data.diagnosis.value_counts())
    # Inspect diagnosis distribution and biomarkers.

    leftfrontal = ['lh_superiorfrontal_volume', 'lh_rostralmiddlefrontal_volume', 'lh_caudalmiddlefrontal_volume',
                   'lh_parsopercularis_volume', 'lh_parstriangularis_volume',
                   'lh_parsorbitalis_volume', 'lh_lateralorbitofrontal_volume', 'lh_medialorbitofrontal_volume',
                   'lh_precentral_volume', 'lh_paracentral_volume', 'lh_frontalpole_volume',
                   'lh_caudalanteriorcingulate_volume', 'lh_rostralanteriorcingulate_volume']

    rightfrontal = ['rh_superiorfrontal_volume', 'rh_rostralmiddlefrontal_volume', 'rh_caudalmiddlefrontal_volume',
                    'rh_parsopercularis_volume', 'rh_parstriangularis_volume',
                    'rh_parsorbitalis_volume', 'rh_lateralorbitofrontal_volume', 'rh_medialorbitofrontal_volume',
                    'rh_precentral_volume', 'rh_paracentral_volume', 'rh_frontalpole_volume',
                    'rh_caudalanteriorcingulate_volume', 'rh_rostralanteriorcingulate_volume']

    leftparietal = ['lh_superiorparietal_volume', 'lh_inferiorparietal_volume', 'lh_supramarginal_volume',
                    'lh_postcentral_volume', 'lh_precuneus_volume', 'lh_posteriorcingulate_volume',
                    'lh_isthmuscingulate_volume']

    rightparietal = ['rh_superiorparietal_volume', 'rh_inferiorparietal_volume', 'rh_supramarginal_volume',
                     'rh_postcentral_volume', 'rh_precuneus_volume', 'rh_posteriorcingulate_volume',
                     'rh_isthmuscingulate_volume']

    lefttemporal = ['lh_superiortemporal_volume', 'lh_middletemporal_volume', 'lh_inferiortemporal_volume',
                    'lh_bankssts_volume', 'lh_fusiform_volume', 'lh_transversetemporal_volume',
                    'lh_temporalpole_volume']

    righttemporal = ['rh_superiortemporal_volume', 'rh_middletemporal_volume', 'rh_inferiortemporal_volume',
                     'rh_bankssts_volume', 'rh_fusiform_volume', 'rh_transversetemporal_volume',
                     'rh_temporalpole_volume']

    leftoccipital = ['lh_lateraloccipital_volume', 'lh_lingual_volume', 'lh_cuneus_volume', 'lh_pericalcarine_volume']

    rightoccipital = ['rh_lateraloccipital_volume', 'rh_lingual_volume', 'rh_cuneus_volume', 'rh_pericalcarine_volume']

    data['leftfrontal'] = data[leftfrontal].sum(axis=1)
    data['rightfrontal'] = data[rightfrontal].sum(axis=1)
    data['leftparietal'] = data[leftparietal].sum(axis=1)
    data['rightparietal'] = data[rightparietal].sum(axis=1)
    data['lefttemporal'] = data[lefttemporal].sum(axis=1)
    data['righttemporal'] = data[righttemporal].sum(axis=1)
    data['leftoccipital'] = data[leftoccipital].sum(axis=1)
    data['rightoccipital'] = data[rightoccipital].sum(axis=1)

    biomarkers = data.columns[
        [209, 213, 214, 216, 220, 221, 227, 237, 261, 271, 292, 293, 294, 295, 296, 297, 298, 299]]
    print(biomarkers)

    newdata = pandas.DataFrame(data, copy=True)
    for biomarker in biomarkers:
        mod = smf.ols('%s ~ Age + Gender + EDUTotal + TIV' % biomarker,
                      # Fit regression model to adjust for covariates.
                      data=data[data.diagnosis == 0]  # Fit model using control group only.
                      ).fit()  # Fit model.
        # print(mod.summary())
        predicted = mod.predict(data[['Age', 'Gender', 'EDUTotal', 'TIV']])  # , biomarker
        w_score = (data.loc[:, biomarker] - predicted) / mod.resid.std()
        newdata.loc[:, biomarker] = -1 * w_score
    newdata = newdata[newdata.diagnosis == 1]

    s = 2
    M = len(newdata)
    output_folder = os.path.join(os.getcwd(), 'WorkshopOutput')
    dataset_name = 'WorkshopOutput'
    # Load trained SuStaIn model outputs.
    pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    pk = pandas.read_pickle(pickle_filename_s)
    samples_sequence = pk["samples_sequence"]
    samples_f = pk["samples_f"]

    a= newdata[biomarkers].values
    # Apply trained SuStaIn model to new data
    ml_subtype, \
        prob_# Apply trained SuStaIn model to new data
    ml_subtype, \
        ml_stage, \
        prob_ml_stage, \
        prob_subtype, \
        prob_stage, \
        prob_subtype_stage = pySuStaIn.ZscoreSustain.subtype_and_stage_individuals_newData(sustain_input,
                                                                                           newdata[biomarkers].values,
                                                                                           samples_sequence=samples_sequence,
                                                                                           samples_f=samples_f,
                                                                                           N_samples=M)



    newdata.loc[:, 'ml_subtype'] = ml_subtype
    newdata.loc[:, 'prob_ml_subtype'] = prob_ml_subtype
    newdata.loc[:, 'ml_stage'] = ml_stage
    newdata.loc[:, 'prob_ml_stage'] = prob_ml_stage

    newdata.loc[:, 'ml_subtype'] = newdata.ml_subtype.values + 1
    # Assign stage 0 to subtype 0.
    newdata.loc[newdata.ml_stage == 0, 'ml_subtype'] = 0


    # newdata.to_excel('newdataandstage.xlsx')
