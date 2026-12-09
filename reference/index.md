# Package index

## Surveys and inventories

- [`load_dlw_data()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`find_dlw_data()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`check_dlw_id_name()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`load_dlw_gmd_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`load_dlw_gmd_log()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`load_gmd_valid_inv()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`load_gmd_valid_log()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  [`load_gmd_valid_report()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  : Load and find data from dlw repository
- [`pip_find_data()`](https://pip-technical-team.github.io/pipload/reference/pip_find_data.md)
  : Find surveys available in PIP drive
- [`pip_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_inventory.md)
  : Load or Update PIP microdata inventory. Wrapper of function
  pip_load_inventory and pip_update_inventory
- [`pip_load_cache_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_load_cache_inventory.md)
  : Load cache inventory
- [`pip_load_dlw_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_load_dlw_inventory.md)
  : Prepare DatalibWeb inventory
- [`pip_load_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_load_inventory.md)
  : Load inventory of welfare aggregate datasets
- [`pip_update_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_update_inventory.md)
  : Update PIP microdata inventory

## Auxiliary tables

- [`aux_ids()`](https://pip-technical-team.github.io/pipload/reference/aux_ids.md)
  : list of ID variables in auxiliary tables
- [`load_aux_data()`](https://pip-technical-team.github.io/pipload/reference/load_aux_data.md)
  : Load auxiliary data from PIP aux_data folder
- [`pip_add_aux_labels()`](https://pip-technical-team.github.io/pipload/reference/pip_add_aux_labels.md)
  : Title
- [`pip_load_all_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_all_aux.md)
  : Load all auxiliary files in memory
- [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)
  : Load any auxiliary data
- [`pip_merge_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_merge_aux.md)
  : Merge auxiliary PIP tables

## Cache and files

- [`pip_find_cache()`](https://pip-technical-team.github.io/pipload/reference/pip_find_cache.md)
  : Find cache data based on patterns
- [`pip_load_cache()`](https://pip-technical-team.github.io/pipload/reference/pip_load_cache.md)
  : Load cache data
- [`pip_read()`](https://pip-technical-team.github.io/pipload/reference/pip_read.md)
  : Read a versioned artifact (wrapper around stamp)
- [`pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.md)
  : Save an R object as a versioned artifact (wrapper around stamp)
- [`read_by_format()`](https://pip-technical-team.github.io/pipload/reference/read_by_format.md)
  : read file dependin on format and convert to data.table

## Other functions and data

- [`as_pip()`](https://pip-technical-team.github.io/pipload/reference/as_pip.md)
  : Assign PIP class to object

- [`as_pipgd()`](https://pip-technical-team.github.io/pipload/reference/as_pipgd.md)
  : Add pipgd class for group data

- [`as_pipid()`](https://pip-technical-team.github.io/pipload/reference/as_pipid.md)
  : Add pipid class for imputed data

- [`as_pipmd()`](https://pip-technical-team.github.io/pipload/reference/as_pipmd.md)
  : Add pipmd class for microdata

- [`assign_pipclass()`](https://pip-technical-team.github.io/pipload/reference/assign_pipclass.md)
  : assign correct class to DLW data

- [`create_cond()`](https://pip-technical-team.github.io/pipload/reference/create_cond.md)
  : CReate conditions for filtering

- [`data_to_df()`](https://pip-technical-team.github.io/pipload/reference/data_to_df.md)
  : Convert origianl dta files to data frame format suitable for PIP

- [`data_to_dt()`](https://pip-technical-team.github.io/pipload/reference/data_to_dt.md)
  : Convert origianl dta files to data frame format suitable for PIP

- [`find_path()`](https://pip-technical-team.github.io/pipload/reference/find_path.md)
  : Find path of file to be loaded depending on extension hierarchy

- [`load_pip_deflated_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_deflated_data.md)
  : Load and deflate a PIP survey in a single call

- [`pip_create_vintage()`](https://pip-technical-team.github.io/pipload/reference/pip_create_vintage.md)
  : Create output directory name

- [`pip_find_dlw()`](https://pip-technical-team.github.io/pipload/reference/pip_find_dlw.md)
  : Find surveys available for DatalibWeb

- [`pip_inv_enrich()`](https://pip-technical-team.github.io/pipload/reference/pip_inv_enrich.md)
  : Enrich a PIP inventory with fields from per-survey metadata

- [`pip_keep_pc_module()`](https://pip-technical-team.github.io/pipload/reference/pip_keep_pc_module.md)
  : Make sure we keep only one module per survey ID when loading.

- [`pip_keep_pc_source()`](https://pip-technical-team.github.io/pipload/reference/pip_keep_pc_source.md)
  : Make sure we keep only one module per survey ID when loading.

- [`pip_load_data()`](https://pip-technical-team.github.io/pipload/reference/pip_load_data.md)
  : Load PIP microdata in different way

- [`pip_load_dlw()`](https://pip-technical-team.github.io/pipload/reference/pip_load_dlw.md)
  : Loads datalibweb data

- [`pip_load_results()`](https://pip-technical-team.github.io/pipload/reference/pip_load_results.md)
  : Load PIP pre-calculated data sets

- [`get_piploadenv()`](https://pip-technical-team.github.io/pipload/reference/piploadenv.md)
  [`get_from_piploadenv()`](https://pip-technical-team.github.io/pipload/reference/piploadenv.md)
  [`set_in_piploadenv()`](https://pip-technical-team.github.io/pipload/reference/piploadenv.md)
  : .piploadenv environment

- [`survey_id_to_vars()`](https://pip-technical-team.github.io/pipload/reference/survey_id_to_vars.md)
  :

  take variable `survey_id` and split it into different vars
