  # NWES Atmospheric CO2 Runtime Bundle

  This bundle preserves the working version_2 CO2 runtime layout.

  Install into an active `nwes` directory:

  ```bash
  cp -p deployment/nwes_atmospheric_co2/nwes/CO2.nml .
  cp -p deployment/nwes_atmospheric_co2/nwes/co2_data_find.sh .
  mkdir -p co2_input
  cp -p deployment/nwes_atmospheric_co2/nwes/co2_input/* co2_input/
  chmod +x co2_data_find.sh co2_input/pre_process_co2

  run_all should call ./co2_data_find.sh before each monthly run.getm call, with:

  export YEAR_START="$yy"
  export MONTHS="$mm"
  ./co2_data_find.sh || exit 1
  grep pCO2_air CO2.nml

