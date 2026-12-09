# Description

This project takes a 1D array of data and determines the mode (not implemented yet), median, mean, variance, standard deviation, skewness, and kurtosis of that data (the mode, median, standard deviation, and the first through fourth moments). These data do not manipulate the input array.  Calling the values multiple times DO NOT recalcualte the data but just pull the answer that was calculated the first time.

A running average routine exists that can be reset if necessary.

# Objects Created

Objects created
- Statistical_Data

Public functions
- set_data ( array )
   * data   - rkind, dimen(:): the data to perform the analyses on
   * Result - logical: .true. if successful, .false. if an error
- clear_data ( )
   * Result - logical: .true. if successful, .false. if an error
- Reset_Running_Average ( )
   * Result - logical: .true. if successful, .false. if an error
- get_data ( d )
   * d      - ikind: the index into the data wanted
   * Result - rkind: the scalar data at index d
- get_data ( )
   * Result - rkind, alloc, dimen(:): all of the data
- get_mode ( pct_freq= )
   * pct_freq - rkind, Optional: Currently not implemented yet
   * Result   - rkind: the mode of the data
- get_median ( )
   * Result - rkind: the median of the data
- get_mean ( )
   * Result - rkind: the mean of the data (first moment)
- get_variance ( mean= )
   * mean   - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * Result - rkind: the variance of the data (second moment)
- get_std_dev ( mean= )
   * mean   - rkind, Optional: the mean of the data.  If present, the mean is not calculated, but this value is used
   * Result - rkind: the standard deviation of the data
- get_skewness ( mean=, std_dev= )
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
- get_N ()
   * Result - ikind: the number of values used in the running average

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
! allocate and fill data_array
!
If ( .not. SD%set_data ( data_array ) ) Error Stop
ans = SD%get_mode ()
ans = SD%get_median ()
ans = SD%get_mean ()
ans = SD%get_std_dev ()
ans = SD%get_variance ()
ans = SD%get_skewness ()
ans = SD%get_kurtosis ()
array = SD%get_data ()
If ( .not. SD%clear_data () ) Error Stop
!
! allocate and fill data_array and data_element
!
ans = SD%get_runave ( data_array )
ans = SD%get_runave ( data_element )
ians = SD%get_N ()
If ( .not. Reset_Running_Average () ) Error Stop
```

# Called Objects

- kind_parmeters_mod
- sort_data_mod

# Testing

Extra testing needed.  Only testing the outcome of the algorithms against what it produces.  Need to put the algorithms in the test.f90 program.

# Left to do

1. calcualte all values from the data in the test.f90 program
2. implement the mode for no frequency % and for a frequency %
