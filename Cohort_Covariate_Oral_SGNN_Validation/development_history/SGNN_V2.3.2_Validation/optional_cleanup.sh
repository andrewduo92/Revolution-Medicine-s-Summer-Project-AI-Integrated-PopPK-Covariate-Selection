#!/usr/bin/env bash
set -e
rm -rf Results/Nonlinear_XOR_Oracle_V232 Results/Reduced_N50_Oracle_V232
rm -rf SGNN_V2.3.2_Validation/executed/* SGNN_V2.3.2_Validation/logs/* SGNN_V2.3.2_Validation/run_summaries/*
echo "Removed V2.3.2 outputs only. V2.2/V2.3/V2.3.1 results were not touched."
