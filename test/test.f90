Program test
!
  Use kind_parameters_mod
  Use box_muller_data_mod
  Use statistical_data_mod
!
  Implicit None
!
  Real(KIND=rkind), Parameter :: tolerance = 1.0E-14_rkind
  Real(KIND=rkind), Parameter :: mstol     = 1.0E-03_rkind
!                                     1000000000
  Integer(KIND=ikind), Parameter :: n=  10000000_ikind, seed=1234567890_ikind
  Real(KIND=srkind),   Parameter :: pi = 4.0_srkind * atan( 1.0_srkind )
!
  Integer(KIND=ikind)            :: i, j
  Real(KIND=rkind)               :: mean, std_dev, rave, ave_ele
  Real(KIND=rkind), Dimension(2) :: temp
  Real(KIND=rkind), Dimension(5) :: sample = [ 2.0_rkind, 4.0_rkind, 6.0_rkind, 6.0_rkind, 12.0_rkind ]
  Real(KIND=rkind), Dimension(n) :: data, rn, ave_ary
  Type ( Box_Muller_Data )       :: BMD
  Type ( Statistical_Data )      :: a
!
  Real(KIND=rkind), Parameter :: pexpt0_variance =  11.2000000000000_rkind
  Real(KIND=rkind), Parameter :: pexpt0_std_dev  =  3.34664010613630_rkind
  Real(KIND=rkind), Parameter :: pexpt0_skewness =  0.76836124885782_rkind
  Real(KIND=rkind), Parameter :: pexpt0_kurtosis = -0.50000000000000_rkind
!
  Real(KIND=rkind), Parameter :: sexpt0_mode     =  5.41760737587863_rkind
  Real(KIND=rkind), Parameter :: sexpt0_median   =  6.00000000000000_rkind
  Real(KIND=rkind), Parameter :: sexpt0_mean     =  6.00000000000000_rkind
  Real(KIND=rkind), Parameter :: sexpt0_variance =  14.0000000000000_rkind
  Real(KIND=rkind), Parameter :: sexpt0_std_dev  =  3.74165738677394_rkind
  Real(KIND=rkind), Parameter :: sexpt0_skewness =  1.14540532248182_rkind
  Real(KIND=rkind), Parameter :: sexpt0_kurtosis =  2.00000000000000_rkind
!
  Real(KIND=rkind), Parameter :: expt1_mode     =  5.001054743982114e+00_rkind
  Real(KIND=rkind), Parameter :: expt1_median   =  5.000024354242150e+00_rkind
  Real(KIND=rkind), Parameter :: expt1_mean     =  4.999989622373421e+00_rkind
  Real(KIND=rkind), Parameter :: expt1_variance =  1.600327952399647e-01_rkind
  Real(KIND=rkind), Parameter :: expt1_std_dev  =  4.000409919495310e-01_rkind
  Real(KIND=rkind), Parameter :: expt1_skewness = -3.184919518849427e-04_rkind
  Real(KIND=rkind), Parameter :: expt1_kurtosis =  9.805135275095754e-04_rkind
!
  Real(KIND=rkind), Parameter :: expt2_mode     =  1.318648252675564e+01_rkind
  Real(KIND=rkind), Parameter :: expt2_median   =  1.400030442802687e+01_rkind
  Real(KIND=rkind), Parameter :: expt2_mean     =  1.399987027966776e+01_rkind
  Real(KIND=rkind), Parameter :: expt2_variance =  2.500512425624449e+01_rkind
  Real(KIND=rkind), Parameter :: expt2_std_dev  =  5.000512399369137e+00_rkind
  Real(KIND=rkind), Parameter :: expt2_skewness = -3.184919518857415e-04_rkind
  Real(KIND=rkind), Parameter :: expt2_kurtosis =  9.805135275098398e-04_rkind
!
!====================================================================================================
! Test 0 (verified against MathCAD)
!====================================================================================================
!
  Write ( *, '(a)' ) 'Performing the MathCAD verified results for Impure/Sample'
  If ( .not. a%set_data ( sample )                                                                      ) Error Stop "0: set_data failed impure/sample"
  If ( absolute_error ( sexpt0_mode,     a%get_mode    (                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Mode impure/sample"
  If ( absolute_error ( sexpt0_median,   a%get_median  (                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Median impure/sample"
  If ( absolute_error ( sexpt0_mean,     a%get_mean    (                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Mean impure/sample"
  If ( absolute_error ( sexpt0_variance, a%get_variance(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Variance impure/sample"
  If ( absolute_error ( sexpt0_std_dev,  a%get_std_dev (                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Std_Dev impure/sample"
  If ( absolute_error ( sexpt0_skewness, a%get_skewness(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Skewness impure/sample"
  If ( absolute_error ( sexpt0_kurtosis, a%get_kurtosis(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Kurtosis impure/sample"
  If ( .not. a%clear_data()                                                                             ) Error Stop "0: clear_data failed impure/sample"
!
  Write ( *, '(a)' ) 'Performing the MathCAD verified results for Impure/Population'
  If ( .not. a%set_data ( sample, a%get_Population_set() )                                              ) Error Stop "0: set_data failed impure/population"
  If ( absolute_error ( pexpt0_variance, a%get_variance(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Variance impure/population"
  If ( absolute_error ( pexpt0_std_dev,  a%get_std_dev (                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Std_Dev impure/population"
  If ( absolute_error ( pexpt0_skewness, a%get_skewness(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Skewness impure/population"
  If ( absolute_error ( pexpt0_kurtosis, a%get_kurtosis(                             ) ) .gt. tolerance ) Error Stop "0: Incorrect Kurtosis impure/population"
  If ( .not. a%clear_data()                                                                             ) Error Stop "0: clear_data failed impure/population"
!
  Write ( *, '(a)' ) 'Performing the MathCAD verified results for Pure/Sample'
  If ( absolute_error ( sexpt0_mode,     a%get_mode    (sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Mode pure/sample"
  If ( absolute_error ( sexpt0_median,   a%get_median  (sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Median pure/sample"
  If ( absolute_error ( sexpt0_mean,     a%get_mean    (sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Mean pure/sample"
  If ( absolute_error ( sexpt0_variance, a%get_variance(sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Variance pure/sample"
  If ( absolute_error ( sexpt0_std_dev,  a%get_std_dev (sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Std_Dev pure/sample"
  If ( absolute_error ( sexpt0_skewness, a%get_skewness(sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Skewness pure/sample"
  If ( absolute_error ( sexpt0_kurtosis, a%get_kurtosis(sample,a%get_Sample_set()    ) ) .gt. tolerance ) Error Stop "0: Incorrect Kurtosis pure/sample"
!
  Write ( *, '(a)' ) 'Performing the MathCAD verified results for Pure/Population'
  If ( absolute_error ( pexpt0_variance, a%get_variance(sample,a%get_Population_set()) ) .gt. tolerance ) Error Stop "0: Incorrect Variance pure/population"
  If ( absolute_error ( pexpt0_std_dev,  a%get_std_dev (sample,a%get_Population_set()) ) .gt. tolerance ) Error Stop "0: Incorrect Std_Dev pure/population"
  If ( absolute_error ( pexpt0_skewness, a%get_skewness(sample,a%get_Population_set()) ) .gt. tolerance ) Error Stop "0: Incorrect Skewness pure/population"
  If ( absolute_error ( pexpt0_kurtosis, a%get_kurtosis(sample,a%get_Population_set()) ) .gt. tolerance ) Error Stop "0: Incorrect Kurtosis pure/population"
!
!====================================================================================================
! Test 1
!====================================================================================================
!
  Write ( *, '(a)' ) 'Performing the Gaussian distribution with mean= 5.0 and sd=0.4 (Sample only)'
!
  mean = 5.0_rkind
  std_dev = 0.4_rkind
!
  If ( .not. BMD%Box_Muller_seed ( seed ) ) Error Stop "setting box-muller seed failed"
  Do Concurrent ( i = 1:N:2 ) Default ( none ) &
       Local ( temp )                          &
       Shared ( mean, std_dev, data )
     temp = BMD%Box_Muller ( mean, std_dev, i )
     data(i)   = temp(1)
     data(i+1) = temp(2)
  End Do
!
  If ( .not. a%set_data ( data )                                          ) Error Stop "1: set_data failed"
  If ( absolute_error ( expt1_mode,     a%get_mode    () ) .gt. tolerance ) Error Stop "1: Incorrect Mode"
  If ( absolute_error ( expt1_median,   a%get_median  () ) .gt. tolerance ) Error Stop "1: Incorrect Median"
  If ( absolute_error ( expt1_mean,     a%get_mean    () ) .gt. tolerance ) Error Stop "1: Incorrect Mean"
  If ( absolute_error ( expt1_variance, a%get_variance() ) .gt. tolerance ) Error Stop "1: Incorrect Variance"
  If ( absolute_error ( expt1_std_dev,  a%get_std_dev () ) .gt. tolerance ) Error Stop "1: Incorrect Std_Dev"
  If ( absolute_error ( expt1_skewness, a%get_skewness() ) .gt. tolerance ) Error Stop "1: Incorrect Skewness"
  If ( absolute_error ( expt1_kurtosis, a%get_kurtosis() ) .gt. tolerance ) Error Stop "1: Incorrect Kurtosis"
  If ( absolute_error ( mean,           a%get_mean    () ) .gt. mstol     ) Error Stop "1: Mean does not match input"
  If ( absolute_error ( std_dev,        a%get_std_dev () ) .gt. mstol     ) Error Stop "1: Std Dev does not match input"
  If ( .not. a%clear_data()                                               ) Error Stop "1: clear_data failed"
!
!====================================================================================================
! Test 2
!====================================================================================================
!
  Write ( *, '(a)' ) 'Performing the Gaussian distribution with mean=14.0 and sd=5.0 (Sample only)'
!
  mean = 14.0_rkind
  std_dev = 5.0_rkind
!
  If ( .not. BMD%Box_Muller_seed ( seed ) ) Error Stop "setting box-muller seed failed"
  Do Concurrent ( i = 1:N:2 ) Default ( none ) &
       Local ( temp )                          &
       Shared ( mean, std_dev, data )
     temp = BMD%Box_Muller ( mean, std_dev, i )
     data(i)   = temp(1)
     data(i+1) = temp(2)
  End Do
!
  If ( .not. a%set_data ( data )                                          ) Error Stop "2: set_data failed"
  If ( absolute_error ( expt2_mode,     a%get_mode    () ) .gt. tolerance ) Error Stop "2: Incorrect Mode"
  If ( absolute_error ( expt2_median,   a%get_median  () ) .gt. tolerance ) Error Stop "2: Incorrect Median"
  If ( absolute_error ( expt2_mean,     a%get_mean    () ) .gt. tolerance ) Error Stop "2: Incorrect Mean"
  If ( absolute_error ( expt2_variance, a%get_variance() ) .gt. tolerance ) Error Stop "2: Incorrect Variance"
  If ( absolute_error ( expt2_std_dev,  a%get_std_dev () ) .gt. tolerance ) Error Stop "2: Incorrect Std_Dev"
  If ( absolute_error ( expt2_skewness, a%get_skewness() ) .gt. tolerance ) Error Stop "2: Incorrect Skewness"
  If ( absolute_error ( expt2_kurtosis, a%get_kurtosis() ) .gt. tolerance ) Error Stop "2: Incorrect Kurtosis"
  If ( absolute_error ( mean,           a%get_mean    () ) .gt. mstol     ) Error Stop "2: Mean does not match input"
  If ( absolute_error ( std_dev,        a%get_std_dev () ) .gt. mstol     ) Error Stop "2: Std Dev does not match input"
  If ( .not. a%clear_data()                                               ) Error Stop "2: clear_data failed"
!
!====================================================================================================
! Running average test
!====================================================================================================
!
  Write ( *, '(a)' ) 'Performing the running average'
!
  ave_ele = 5.0_rkind
  ave_ary = 5.0_rkind
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ary ) ) .gt. tolerance ) Error Stop "Running average array failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( a%get_N()                                              .ne. n+3       ) Error Stop "Running average get_N failed"
  If ( .not. a%Reset_Running_Average()                                       ) Error Stop "Running Average Reset failed"
  ave_ele = 4.0_rkind
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( a%get_N()                                              .ne. 3         ) Error Stop "Reset running average get_N failed"
!
!====================================================================================================
! Test Passed
!====================================================================================================
!
  print *,"Test passed."
!
Contains

   Elemental Function absolute_error(expected, actual) Result(abs_err)
     Real(rkind), Intent(In) :: expected, actual
     Real(rkind) :: abs_err
     abs_err = Abs( ( actual - expected )/ expected )
   End Function

End Program test
