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
Validation SuStaIn analysis (version 2).

Workflow:
1. Load FreeSurfer-derived MRI features.
2. Aggregate regional measures into composite biomarkers.
3. Adjust biomarkers using covariate regression (W-scores).
4. Run SuStaIn to infer subtypes and stages.
5. Perform cross-validation and visualize subtype trajectories.

Reference:
pySuStaIn:
https://github.com/ucl-pond/pySuStaIn
"""

if __name__ == "__main__":
    data = pandas.read_excel('baselinefreesurfer.xlsx')
    # print(data.head())
    print(data.diagnosis.value_counts())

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

    righrparietal = ['rh_superiorparietal_volume', 'rh_inferiorparietal_volume', 'rh_supramarginal_volume',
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
    data['righrparietal'] = data[righrparietal].sum(axis=1)
    data['lefttemporal'] = data[lefttemporal].sum(axis=1)
    data['righttemporal'] = data[righttemporal].sum(axis=1)
    data['leftoccipital'] = data[leftoccipital].sum(axis=1)
    data['rightoccipital'] = data[rightoccipital].sum(axis=1)

    data['Thalamus'] = data['Left_Thalamus'] + data['Right_Thalamus']
    data['Hippocampus'] = data['Left_Hippocampus'] + data['Right_Hippocampus']
    data['Amygdala'] = data['Left_Amygdala'] + data['Right_Amygdala']
    data['entorhinal'] = data['lh_entorhinal_volume'] + data['rh_entorhinal_volume']
    data['parahippocampal'] = data['lh_parahippocampal_volume'] + data['lh_parahippocampal_volume']
    data['frontal'] = data['leftfrontal'] + data['rightfrontal']
    data['parietal'] = data['leftparietal'] + data['righrparietal']
    data['temporal'] = data['lefttemporal'] + data['righttemporal']
    data['occipital'] = data['leftoccipital'] + data['rightoccipital']
    data['cortical'] = data['frontal'] + data['parietal'] + data['temporal'] + data['occipital']

    biomarkers1 = list(data.columns[209:223])
    biomarkers1.remove('Left_Accumbens_area')
    biomarkers1.remove('Right_Accumbens_area')
    biomarkers2 = list(data.columns[[227, 237, 261, 271, 309]])
    biomarkers = biomarkers1 + biomarkers2
    # biomarkers = data.columns[300:310]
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

    print(biomarkers)
    N = len(biomarkers)
    SuStaInLabels = biomarkers
    Z_vals = np.array([[1, 2, 3]] * N)  # Z-scores for each biomarker
    Z_max = np.array([5] * N)  # maximum z-score
    # print(Z_vals)

    N_startpoints = 25
    N_S_max = 5
    N_iterations_MCMC = int(1e6)
    output_folder = os.path.join(os.getcwd(), 'WorkshopOutputval2')
    dataset_name = 'WorkshopOutputval2'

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

    # Create output directory if needed.
    if not os.path.isdir(output_folder):
        os.mkdir(output_folder)

    samples_sequence, \
        samples_f, \
        ml_subtype, \
        prob_ml_subtype, \
        ml_stage, \
        prob_ml_stage, \
        prob_subtype_stage = sustain_input.run_sustain_algorithm()

    # Loop through subtype models.
    # for s in range(N_S_max):
    #     # load pickle file (SuStaIn output) and get the sample log likelihood values
    #     pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    #     pk = pandas.read_pickle(pickle_filename_s)
    #     samples_likelihood = pk["samples_likelihood"]
    #
    #     # Plot MCMC trace.
    #     plt.figure(0)
    #     plt.plot(range(N_iterations_MCMC), samples_likelihood, label="subtype" + str(s))
    #     plt.legend(loc='upper right')
    #     plt.xlabel('MCMC samples')
    #     plt.ylabel('Log likelihood')
    #     plt.title('MCMC trace')
    #
    #     # Plot histogram of likelihoods.
    #     plt.figure(1)
    #     plt.hist(samples_likelihood, label="subtype" + str(s))
    #     plt.legend(loc='upper right')
    #     plt.xlabel('Log likelihood')
    #     plt.ylabel('Number of samples')
    #     plt.title('Histograms of model likelihood')
    # plt.show()

    # Cross-validation
    N_folds = 5
    labels = zdata.diagnosis.values
    cv = sklearn.model_selection.StratifiedKFold(n_splits=N_folds, shuffle=True)
    cv_it = cv.split(zdata, labels)
    test_idxs = []
    for train, test in cv_it:
        test_idxs.append(test)
    test_idxs = np.array(test_idxs, dtype='object')
    CVIC, loglike_matrix = sustain_input.cross_validate_sustain_model(test_idxs)

    # go through each subtypes model and plot the log-likelihood on the test set and the CVIC
    # print("CVIC for each subtype model: " + str(CVIC))
    # print("Average test set log-likelihood for each subtype model: " + str(np.mean(loglike_matrix, 0)))
    # plt.figure(0)
    # plt.plot(np.arange(N_S_max, dtype=int) + 1, CVIC)
    # plt.xticks(np.arange(N_S_max, dtype=int) + 1)
    # plt.ylabel('CVIC')
    # plt.xlabel('Subtypes model')
    # plt.title('CVIC')
    #
    # plt.figure(1)
    # df_loglike = pandas.DataFrame(data=loglike_matrix,
    #                               columns=["s_" + str(i + 1) for i in range(sustain_input.N_S_max)])
    # df_loglike.boxplot(grid=False)
    # plt.ylabel('Log likelihood')
    # plt.xlabel('Subtypes model')
    # plt.title('Test set log-likelihood across folds')
    # plt.show()

    # 1 split = 2 subtypes
    s = 2
    M = len(zdata)

    # Load SuStaIn results.
    pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    pk = pandas.read_pickle(pickle_filename_s)
    samples_sequence = pk["samples_sequence"]
    samples_f = pk["samples_f"]
    roi_labels = [f'roi{i:02d}' for i in range(1, 19)]

    # use this information to plot the positional variance diagrams
    pySuStaIn.ZscoreSustain._plot_sustain_model(sustain_input, samples_sequence, samples_f, M, subtype_order=(0, 1, 2),
                                                 separate_subtypes=True)

    # plt.yticks(roi_labels)
    plt.show()

    print(pk.keys())
    pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    pk = pandas.read_pickle(pickle_filename_s)

    for variable in ['ml_subtype',  # the assigned subtype
                     'prob_ml_subtype',  # the probability of the assigned subtype
                     'ml_stage',  # the assigned stage
                     'prob_ml_stage', ]:  # the probability of the assigned stage

        # Add SuStaIn outputs to dataframe.
        zdata.loc[:, variable] = pk[variable]

    # Add subtype probabilities.
    for i in range(s + 1):
        zdata.loc[:, 'prob_S%s' % i] = pk['prob_subtype'][:, i]
    zdata.head()

    zdata.loc[:, 'ml_subtype'] = zdata.ml_subtype.values + 1
    # Assign stage 0 to subtype 0.
    zdata.loc[zdata.ml_stage == 0, 'ml_subtype'] = 0
    zdata.to_excel('val2zdataandstage.xlsx')

    print(zdata.ml_subtype.value_counts())
    sns.displot(x='ml_stage', hue='diagnosis', data=zdata, col='ml_subtype')  #
    plt.show()

    sns.pointplot(x='ml_stage', y='prob_ml_subtype',  # input variables
                  hue='ml_subtype',  # "grouping" variable
                  data=zdata[zdata.ml_subtype > 0])  # only plot for Subtypes 1 and 2 (not 0)
    plt.ylim(0, 1)
    plt.axhline(0.5, ls='--', color='k')  # plot a line representing change (0.5 in the case of 2 subtypes)
    plt.show()
