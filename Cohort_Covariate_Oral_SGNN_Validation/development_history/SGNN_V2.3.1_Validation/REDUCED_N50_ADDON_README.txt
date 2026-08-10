SGNN V2.3.1 Reduced-N50 add-on
================================
Adds:
  notebooks/06_Reduced_N50_Oracle_SGNN_V231_Validation.ipynb
Updates:
  main.py (adds --scenarios reduced_n50)

Scientific method is unchanged from V2.3.1 Reference/XOR.
Required frozen baseline:
  Results/Reduced_N50_Oracle_V22/Tables/
  reduced_n50_oracle_v22_v22_two_level_selection_diagnostic.csv

Run smoke:
  python SGNN_V2.3.1_Validation/main.py --scenarios reduced_n50 --run-mode smoke --threads-per-job 4

Run full:
  python SGNN_V2.3.1_Validation/main.py --scenarios reduced_n50 --run-mode full --threads-per-job 4
