import os
import pandas
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
import pySuStaIn
import statsmodels.formula.api as smf
import sklearn.model_selection
import random
from matplotlib import font_manager


"""
Run Z-score SuStaIn analysis for structural MRI-derived biomarkers.

This script performs the following steps:
1. Loads FreeSurfer-derived regional brain measures.
2. Aggregates selected cortical regions into lobar-level measures.
3. Computes covariate-adjusted W-scores using the cognitively normal/control group.
4. Runs the Z-score SuStaIn model to identify disease subtypes and stages.
5. Performs cross-validation and exports diagnostic plots and positional variance diagrams.

Reference:
The SuStaIn implementation used in this script is based on pySuStaIn:
https://github.com/ucl-pond/pySuStaIn
"""

if __name__ == "__main__":
    # Path to the Arial font file used for figure export.
    font_path = './arial.ttf'
    # Add the font file to Matplotlib.
    font_manager.fontManager.addfont(font_path)
    # Set the selected font as the global default.
    prop = font_manager.FontProperties(fname=font_path)
    plt.rcParams['font.family'] = prop.get_name()
    print(f"Current font: {prop.get_name()}")

    np.random.seed(42)
    random.seed(42)
    # Load input data. The file should contain FreeSurfer-derived measures and covariates.
    data = pandas.read_excel('baselinefreesurfer.xlsx')
    # print(data.head())
    print(data.diagnosis.value_counts())
    # Inspect diagnosis counts and available biomarker columns.
    # print(data.columns)

    # Define cortical regions used to create lobar-level volume measures.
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

    # Create lobar-level summary measures by summing corresponding regional volumes.
    data['leftfrontal'] = data[leftfrontal].sum(axis=1)
    data['rightfrontal'] = data[rightfrontal].sum(axis=1)
    data['leftparietal'] = data[leftparietal].sum(axis=1)
    data['rightparietal'] = data[rightparietal].sum(axis=1)
    data['lefttemporal'] = data[lefttemporal].sum(axis=1)
    data['righttemporal'] = data[righttemporal].sum(axis=1)
    data['leftoccipital'] = data[leftoccipital].sum(axis=1)
    data['rightoccipital'] = data[rightoccipital].sum(axis=1)


    biomarkers1 = list(data.columns[139:291])
    biomarkers2 = list(data.columns[292:300])
    biomarkers = biomarkers1 + biomarkers2
    # biomarkers.extend(data.columns[292:300])
    print(biomarkers)

    # Compute W-scores/Z-scores after adjusting for age, sex, education, and total intracranial volume.
    zdata = pandas.DataFrame(data, copy=True)
    for biomarker in biomarkers:
        mod = smf.ols('%s ~ Age + Gender + EDUTotal + TIV' % biomarker,
                      # Fit a covariate-adjustment model for each biomarker.
                      data=data[data.diagnosis == 0]  # Fit the model only in the control group.
                      ).fit()  # Fit the linear model.
        # print(mod.summary())
        predicted = mod.predict(data[['Age', 'Gender', 'EDUTotal', 'TIV']])  # , biomarker
        w_score = (data.loc[:, biomarker] - predicted) / mod.resid.std()
        zdata.loc[:, biomarker] = -1 * w_score

    # zdata.to_excel('cnandzdataandstage.xlsx')

    zdata = zdata[zdata.diagnosis == 1]

    biomarkers = data.columns[
        [209, 213, 214, 216, 220, 221, 227, 237, 261, 271, 292, 293, 294, 295, 296, 297, 298, 299]]
    print(biomarkers)
    N = len(biomarkers)
    SuStaInLabels = biomarkers
    Z_vals = np.array([[1, 2, 3]] * N)  # Z-scores for each biomarker
    Z_max = np.array([5] * N)  # maximum z-score
    # print(Z_vals)

    N_startpoints = 25
    N_S_max = 5
    N_iterations_MCMC = int(1e6)
    output_folder = os.path.join(os.getcwd(), 'WorkshopOutput')
    dataset_name = 'WorkshopOutput'

    # Initialize the Z-score SuStaIn model.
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

    # Create the output directory if it does not already exist.
    if not os.path.isdir(output_folder):
        os.mkdir(output_folder)

    # Run the SuStaIn algorithm.
    samples_sequence, \
        samples_f, \
        ml_subtype, \
        prob_ml_subtype, \
        ml_stage, \
        prob_ml_stage, \
        prob_subtype_stage = sustain_input.run_sustain_algorithm()

    # Inspect MCMC convergence for each subtype model.
    for s in range(N_S_max):
        # load pickle file (SuStaIn output) and get the sample log likelihood values
        pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
        pk = pandas.read_pickle(pickle_filename_s)
        samples_likelihood = pk["samples_likelihood"]

        # Plot MCMC log-likelihood trace.
        plt.figure(0)
        plt.plot(range(N_iterations_MCMC), samples_likelihood, label="subtype" + str(s))
        plt.legend(loc='upper right')
        plt.xlabel('MCMC samples')
        plt.ylabel('Log likelihood')
        plt.title('MCMC trace')

        # Plot histogram of sampled log-likelihood values.
        plt.figure(1)
        plt.hist(samples_likelihood, label="subtype" + str(s))
        plt.legend(loc='upper right')
        plt.xlabel('Log likelihood')
        plt.ylabel('Number of samples')
        plt.title('Histograms of model likelihood')
    plt.show()

    # Perform cross-validation to compare subtype-model complexity.
    N_folds = 5
    labels = zdata.diagnosis.values
    cv = sklearn.model_selection.StratifiedKFold(n_splits=N_folds, shuffle=True)
    cv_it = cv.split(zdata, labels)
    test_idxs = []
    for train, test in cv_it:
        test_idxs.append(test)
    test_idxs = np.array(test_idxs, dtype='object')
    CVIC, loglike_matrix = sustain_input.cross_validate_sustain_model(test_idxs)

    plt.rcParams['pdf.fonttype'] = 42
    plt.rcParams['ps.fonttype'] = 42
    from matplotlib import font_manager
    #
    # # Check whether Arial is available in Matplotlib.
    fonts = [f.name for f in font_manager.fontManager.ttflist]
    if 'Arial' in fonts:
        print("Arial font is available.")
    else:
        print("Warning: Arial was not found. You may need to specify the font file path manually.")
    # Define font sizes for publication-quality figures.
    TITLE_SIZE = 19  # Title font size
    LABEL_SIZE = 19  # Axis label font size
    TICK_SIZE = 17  # Tick label font size
    #


    # # go through each subtypes model and plot the log-likelihood on the test set and the CVIC
    print("CVIC for each subtype model: " + str(CVIC))
    print("Average test set log-likelihood for each subtype model: " + str(np.mean(loglike_matrix, 0)))

    # plt.figure(0)
    # plt.plot(np.arange(N_S_max, dtype=int) + 1, CVIC)
    # plt.xticks(np.arange(N_S_max, dtype=int) + 1)
    # plt.ylabel('CVIC')
    # plt.xlabel('Subtypes model')
    # plt.title('CVIC')
    #
    # plt.figure(1)
    # df_loglike = pandas.DataFrame(data=loglike_matrix,
    #                               columns=[i for i in range(sustain_input.N_S_max)])
    # df_loglike.boxplot(grid=False)
    # plt.ylabel('Log likelihood')
    # plt.xlabel('Subtypes model')
    # plt.title('Test set log-likelihood across folds')
    #
    plt.rcParams['pdf.fonttype'] = 42
    plt.rcParams['ps.fonttype'] = 42
    plt.rcParams['font.family'] = 'sans-serif'
    plt.rcParams['font.sans-serif'] = ['Arial']

    #####
    plt.figure(0, figsize=(8, 6))  # Use an explicit figure size.
    plt.plot(np.arange(N_S_max, dtype=int) + 1, CVIC, marker='o')  # Add markers to improve readability.
    plt.xticks(np.arange(N_S_max, dtype=int) + 1, fontsize=TICK_SIZE)
    plt.yticks(fontsize=TICK_SIZE)
    plt.ylabel('CVIC', fontsize=LABEL_SIZE)
    plt.xlabel('Subtypes model', fontsize=LABEL_SIZE)
    plt.title('CVIC', fontsize=TITLE_SIZE)

    # Plot cross-validated test-set log-likelihood across subtype models.
    plt.figure(1, figsize=(8, 6))
    df_loglike = pandas.DataFrame(data=loglike_matrix,
                                  columns=[i + 1 for i in range(sustain_input.N_S_max)])  # Start column labels from 1.
    df_loglike.boxplot(grid=False)

    # Adjust tick label sizes for the boxplot.
    plt.xticks(fontsize=TICK_SIZE)
    plt.yticks(fontsize=TICK_SIZE)
    plt.ylabel('Log likelihood', fontsize=LABEL_SIZE)
    plt.xlabel('Subtypes model', fontsize=LABEL_SIZE)
    plt.title('Test set log-likelihood across folds', fontsize=TITLE_SIZE)
    # #####
    #
    plt.figure(0)
    plt.savefig(os.path.join(output_folder, 'p0.pdf'), bbox_inches='tight', format='pdf')
    plt.figure(1)
    plt.savefig(os.path.join(output_folder, 'p1.pdf'), bbox_inches='tight', format='pdf')

    plt.show()

    # Select the three-subtype solution for visualization and downstream assignment.
    s = 2
    M = len(zdata)

    # Load SuStaIn posterior samples for the selected subtype solution.
    pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    pk = pandas.read_pickle(pickle_filename_s)
    samples_sequence = pk["samples_sequence"]
    samples_f = pk["samples_f"]
    roi_labels = [f'roi{i:02d}' for i in range(1, 19)]
    roi_labels = ['Left thalamus', 'Left hippocampus', 'Left amygdala', 'Right thalamus', 'Right hippocampus',
                  'Right amygdala', 'Left entorhinal', 'Left parahippocampal', 'Right entorhinal',
                  'Right parahippocampal',
                  'Left frontal', 'Right frontal', 'Left parietal', 'Right parietal', 'Left temporal', 'Right temporal',
                  'Left occipital', 'Right occipital']
    # Plot positional variance diagrams for the selected subtype solution.
    pySuStaIn.ZscoreSustain._plot_sustain_model(sustain_input, samples_sequence, samples_f, M, subtype_order=(0, 2, 1),
                                                biomarker_labels=roi_labels, separate_subtypes=True)
    #
    # # plt.yticks(roi_labels)
    output_dir = output_folder
    os.makedirs(output_dir, exist_ok=True)
    fig_nums = plt.get_fignums()
    titlename = ['S1 MTL', 'S2 Thalamus', 'S3 Cortical']

    for num in fig_nums:
        fig = plt.figure(num)
        fig.set_size_inches(15, 10)

        # Set figure title.
        # fig.suptitle(f"Subtype {num}", fontsize=16, fontweight='bold', y=0.98)

        for ax in fig.get_axes():
            ax.set_xticklabels([])
            ax.set_title(f"Subtype {num}")

            ax.set_title(titlename[num - 1], fontsize=TITLE_SIZE)
            # Set axis label font sizes.
            ax.set_xlabel(ax.get_xlabel(), fontsize=LABEL_SIZE)
            ax.set_ylabel(ax.get_ylabel(), fontsize=LABEL_SIZE)
            # Set tick label font sizes.
            ax.tick_params(axis='both', labelsize=TICK_SIZE)
            # Hide x-axis tick labels for SuStaIn trajectory plots.
            ax.set_xticklabels([])

        # Save the figure as a vector PDF.
        save_name = os.path.join(output_dir, f"sustain_subtype_{num}.pdf")

        # Vector PDF export does not require dpi; transparent=True helps downstream figure editing.
        fig.savefig(save_name,
                    format='pdf',
                    bbox_inches='tight',
                    transparent=True)

        print(f"Saved vector PDF: {save_name}")

    plt.show()

    print(pk.keys())
    pickle_filename_s = output_folder + '/pickle_files/' + dataset_name + '_subtype' + str(s) + '.pickle'
    pk = pandas.read_pickle(pickle_filename_s)

    for variable in ['ml_subtype',  # the assigned subtype
                     'prob_ml_subtype',  # the probability of the assigned subtype
                     'ml_stage',  # the assigned stage
                     'prob_ml_stage', ]:  # the probability of the assigned stage

        # Add SuStaIn subtype and stage assignments to the dataframe.
        zdata.loc[:, variable] = pk[variable]

    # Add posterior probabilities for each subject belonging to each subtype.
    for i in range(s + 1):
        zdata.loc[:, 'prob_S%s' % i] = pk['prob_subtype'][:, i]
    zdata.head()

    zdata.loc[:, 'ml_subtype'] = zdata.ml_subtype.values + 1
    # Assign stage-0 subjects to subtype 0.
    zdata.loc[zdata.ml_stage == 0, 'ml_subtype'] = 0
    # zdata.to_excel('zdataandstage.xlsx')

    print(zdata.ml_subtype.value_counts())
    sns.displot(x='ml_stage', hue='diagnosis', data=zdata, col='ml_subtype')  #
    # plt.show()

    sns.pointplot(x='ml_stage', y='prob_ml_subtype',  # input variables
                  hue='ml_subtype',  # "grouping" variable
                  data=zdata[zdata.ml_subtype > 0])  # only plot for Subtypes 1 and 2 (not 0)
    plt.ylim(0, 1)
    plt.axhline(0.5, ls='--', color='k')  # plot a line representing change (0.5 in the case of 2 subtypes)
    plt.show()


    N_S_selected = 3
    roi_labels = ['Left thalamus', 'Left hippocampus', 'Left amygdala', 'Right thalamus', 'Right hippocampus',
                  'Right amygdala', 'Left entorhinal', 'Left parahippocampal', 'Right entorhinal',
                  'Right parahippocampal',
                  'Left frontal', 'Right frontal', 'Left parietal', 'Right parietal', 'Left temporal', 'Right temporal',
                  'Left occipital', 'Right occipital']

    sustain_input.combine_cross_validated_sequences(N_S_selected, N_folds=5, separate_subtypes=True)
    # _ = plt.suptitle('Cross-validated SuStaIn output')
    fig_nums = plt.get_fignums()
    output_dir = output_folder
    titlename = ['S1 MTL cross-validated', 'S2 Thalamus cross-validated', 'S3 Cortical cross-validated']
    titlename = ['S3 Cortical cross-validated','S1 MTL cross-validated', 'S2 Thalamus cross-validated']
    for num in fig_nums:
        fig = plt.figure(num)
        fig.set_size_inches(15, 10)
        # Set figure title.
        # fig.suptitle(f"Subtype {num}", fontsize=16, fontweight='bold', y=0.98)
        for ax in fig.get_axes():
            ax.set_xticklabels([])
            ax.set_yticklabels(roi_labels)

            # ax.set_title(f"Subtype {num}")
            ax.set_title(titlename[num - 1], fontsize=TITLE_SIZE)
            # Set axis label font sizes.
            ax.set_xlabel(ax.get_xlabel(), fontsize=LABEL_SIZE)
            ax.set_ylabel(ax.get_ylabel(), fontsize=LABEL_SIZE)
            # Set tick label font sizes.
            ax.tick_params(axis='both', labelsize=TICK_SIZE)
            # Hide x-axis tick labels for SuStaIn trajectory plots.
            ax.set_xticklabels([])
        # Save the figure as a vector PDF.
        save_name = os.path.join(output_dir, f"sustain_subtypevali_{num}.pdf")
        # Vector PDF export does not require dpi; transparent=True helps downstream figure editing.
        fig.savefig(save_name,
                    format='pdf',
                    bbox_inches='tight',
                    transparent=True)

        print(f"Saved vector PDF: {save_name}")

    plt.show()

