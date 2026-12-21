# SPINE-TRACT six-class candidate

Development-informed research build. The app at the repository root remains the previous release. This folder requires the newly fitted eight-model bundle. Do not substitute the old deployment files.

## Local workflow

Set SPINE_TRACT_PROJECT_DIR to the licensed study root and work from this folder. Use R with the same xgboost version as training (3.2.1.1 recommended), Matrix, data.table, digest, shiny, bslib and zip. Figure generation also needs ggplot2, patchwork and scales.

1. Source SPINE_TRACT_figures.R in a fresh R session. It reads saved 2022–24 predictions, the primary cohort, predictor specification, Wright private mechanism linkage, Gate 1 cohort flow, and the spine6_v1_summary, spine6_validation_v1 and spine6_secondary_v1 folders. Review the nine plots under outputs/spine6_figures. Only aggregate plot data should leave the licensed workspace.
2. Source prepare_release.R. It checks all eight all-years checkpoints and stages only the model JSONs and matching encoder RDSs plus a SHA-256 manifest, app source and optional logo. It runs test_app_contract.R on synthetic inputs. The project outputs folder receives a dated candidate folder and, with zip installed, a ZIP. Never publish the study folder or upload private prediction files.
3. Test the candidate folder with shiny::runApp. Verify complete and quick mode. Five destinations are displayed using the full six-class denominator. Other institutional care stays in the model. Confirm the narrow-cohort restriction, missing-value handling, and duration units before publishing.
4. Deploy only the tested folder to staging. Regenerate the Posit manifest from that folder with rsconnect::writeManifest in the matching R environment. All endpoints use R XGBoost. Check package provisioning and smoke-test before switching production. Keep the prior release available for rollback.

Figures derive from the GitHub Stage 31 symmetric Figure 2 source at commit 9106016. The combined institutional outcome is retained for longitudinal comparisons. eFigure 3 includes the individual destinations. eFigure 4 uses a 1e-6 day tolerance and eFigure 5 reverses the saved coarse-minus-granular contrast to display granular minus coarse. Internal temporal evaluation does not establish external validity.
