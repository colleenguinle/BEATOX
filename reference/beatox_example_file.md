# Paths to the example data files

Gives the path of the files of the example dataset (fictitious
microplate reader exports, plate layouts and statistical data table),
e.g., to import them into the application or to read them in R.

## Usage

``` r
beatox_example_file(file = NULL)
```

## Arguments

- file:

  Name of an example file. If `NULL` (default), the names of all the
  example files are returned.

## Value

The full path to the example file, or a character vector with the names
of all the example files.

## Examples

``` r
beatox_example_file()
#>  [1] "AChE_kinetics_plate1.xlsx"           
#>  [2] "AChE_kinetics_plate2.xlsx"           
#>  [3] "AChE_kinetics_plate3.xlsx"           
#>  [4] "Catalase_kinetics_all_samples.xlsx"  
#>  [5] "GST_kinetics_plate1.xlsx"            
#>  [6] "GST_kinetics_plate2.xlsx"            
#>  [7] "GST_kinetics_plate3.xlsx"            
#>  [8] "LOOH_calibration_after_FeII.xlsx"    
#>  [9] "LOOH_calibration_before_FeII.xlsx"   
#> [10] "LOOH_samples_after_FeII_plate1.xlsx" 
#> [11] "LOOH_samples_after_FeII_plate2.xlsx" 
#> [12] "LOOH_samples_after_FeII_plate3.xlsx" 
#> [13] "LOOH_samples_before_FeII_plate1.xlsx"
#> [14] "LOOH_samples_before_FeII_plate2.xlsx"
#> [15] "LOOH_samples_before_FeII_plate3.xlsx"
#> [16] "Plate_layouts_example.xlsx"          
#> [17] "Proteins_calibration.xlsx"           
#> [18] "Proteins_samples_plate1.xlsx"        
#> [19] "Proteins_samples_plate2.xlsx"        
#> [20] "Proteins_samples_plate3.xlsx"        
#> [21] "README_example_data.txt"             
#> [22] "SOD_calibration_kinetics.xlsx"       
#> [23] "SOD_samples_kinetics_plate1.xlsx"    
#> [24] "SOD_samples_kinetics_plate2.xlsx"    
#> [25] "SOD_samples_kinetics_plate3.xlsx"    
#> [26] "Statistics_example.csv"              
beatox_example_file("Statistics_example.csv")
#> [1] "/home/runner/work/_temp/Library/BEATOX/extdata/Statistics_example.csv"
```
