# Description

This project takes a 1D array of data and determines the mode (Gaussian KDE for continous values), median, mean, variance, standard deviation, skewness, and kurtosis of that data (the mode, median, standard deviation, and the first through fourth moments). These functions do not manipulate the input array.  For the impure usage, the values DO NOT recalcualte the data on multiple calls but just pull the answer that was calculated the first time.  For the pure usage, each value is calculated when used; no data is saved as necessary for the pure usage.

A sample or population sense of the results is set when the data is set for the impure results.  A sample or population flag is sent with the Pure usage along with the data.

A running average routine exists that can be reset if necessary.

# Objects Created

Objects created
- Statistical_Data

Public pure functions
- get_data ( d )
   * d      - ikind: the index into the data wanted
   * Result - rkind: the scalar data at index d
- get_data ( )
   * Result - rkind, alloc, dimen(:): all of the data
- get_N ( )
   * Result - ikind: the number of values used in the running average
- get_Mode ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical mode
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the mode of the data
- get_Median ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical median
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the median of the data
- get_Mean ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical mean (first moment)
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the mean of the data (first moment)
- get_Variance ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical variance (second moment)
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the variance of the data (second moment)
- get_Std_Dev ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical standard deviation
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the standard deviation of the data
- get_Skewness ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical skewness (third moment)
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the skewness of the data (third moment)
- get_Kurtosis ( data, sample )
   * data   - rkind,dimen(:): the data to use for the statistical kurtosis (fourth moment)
   * sample - logical: either Sample or Population statistics are triggered
   * Result - rkind: the kurtosis of the data (fourth moment)

Public functions
- set_data ( data, sample )
   * data   - rkind, dimen(:): the data to perform the analyses on
   * sample - logical,Optional: either Sample or Population statistics are triggered, default is Sample statistics
   * Result - logical: .true. if successful, .false. if an error
- clear_data ( )
   * Result - logical: .true. if successful, .false. if an error
- get_Sample_set ()
   * Result - logical: returns the flag that signals sample statisticas are used
- get_Population_set ()
   * Result - logical: returns the flag that signals population statistics are used
- Reset_Running_Average ( )
   * Result - logical: .true. if successful, .false. if an error
- get_Mode ( )
   * Result   - rkind: the mode of the data
- get_Median ( )
   * Result - rkind: the median of the data
- get_Mean ( )
   * Result - rkind: the mean of the data (first moment)
- get_Variance ( mean= )
   * mean   - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * Result - rkind: the variance of the data (second moment)
- get_Std_Dev ( mean= )
   * mean   - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * Result - rkind: the standard deviation of the data
- get_Skewness ( mean=, std_dev= )
   * mean    - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * std_dev - rkind, Optional: the standard deviation of the data.  If present, the standard deviation is not calculated, but this value is used
   * Result  - rkind: the skewness of the data (third moment)
- get_Kurtosis ( mean=, std_dev= )
   * mean    - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * std_dev - rkind, Optional: the standard deviation of the data.  If present, the standard deviation is not calculated, but this value is used
   * Result  - rkind: the kurtosis of the data (fourth moment)
- get_runave ( scalar )
   * scalar - rkind: a single value that is the next to average
   * Result - rkind: the new average
- get_runave ( array )
   * array  - rkind, dimen(:): an array of values that are the next to average
   * Result - rkind: the new average

Public subroutines
- none

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use statistical_data_mod
!
Integer(KIND=ikind)                         :: ians
Real(KIND=rkind)                            :: data_element, ans
Real(KIND=rkind), Allocatable, Dimension(:) :: data_array, array
Type ( Statistical_Data )                   :: SD
!
! allocate and fill data_array and use Sample statistics
!
If ( .not. SD%set_data ( data_array, SD%get_Sample_set() ) ) Error Stop "set_data failed"
ans   = SD%get_mode     ()
ans   = SD%get_median   ()
ans   = SD%get_mean     ()
ans   = SD%get_std_dev  ()
ans   = SD%get_variance ()
ans   = SD%get_skewness ()
ans   = SD%get_kurtosis ()
array = SD%get_data     ()
If ( .not. SD%clear_data () ) Error Stop "clear_data failed"
!
! use the pure versions for Population statistics (no set_Data/clear_Data is needed)
!
ans   = SD%get_mode     ( data_array, SD%get_Population_set() )
ans   = SD%get_median   ( data_array, SD%get_Population_set() )
ans   = SD%get_mean     ( data_array, SD%get_Population_set() )
ans   = SD%get_std_dev  ( data_array, SD%get_Population_set() )
ans   = SD%get_variance ( data_array, SD%get_Population_set() )
ans   = SD%get_skewness ( data_array, SD%get_Population_set() )
ans   = SD%get_kurtosis ( data_array, SD%get_Population_set() )
!
! allocate and fill data_array and data_element
!
ans = SD%get_runave ( data_array   )
ans = SD%get_runave ( data_element )
ians = SD%get_N ()
If ( .not. Reset_Running_Average () ) Error Stop "Reset_Running_Average failed"
```

# Called Objects

- kind_parmeters_mod
- sort_data_mod

# Testing

Tested against all that MathCAD has.

# Left to do

1. calcualte all values from the data in the test.f90 program
2. make work with gfortran 16 as do concurrent cannot have a default clause
3. make work with ifx/lfortran/gfortran coarrays (OpenMP/OpenMPI)
4. make mode and all other functions work for integers
