Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
  Use statistical_data_mod
!
  Implicit None
!
  Integer(KIND=ikind), Parameter :: n=100000
  Integer(KIND=ikind)            :: i, j, LU
  Real(KIND=rkind), Parameter    :: pi = 4.0_rkind * atan( 1.0_rkind )
  Real(KIND=rkind)               :: mean, std_dev, temp, rave, ave_ele
  Real(KIND=rkind), Dimension(n) :: data, ave_ary
  Type ( Random_Number_Data )    :: RND
  Type ( Statistical_Data )      :: a
!
  Real(KIND=rkind), Parameter :: expt1_mode     = Huge ( 1.0_rkind )
  Real(KIND=rkind), Parameter :: expt1_median   = 5.00151825725491_rkind
  Real(KIND=rkind), Parameter :: expt1_mean     = 5.00085931432316_rkind
  Real(KIND=rkind), Parameter :: expt1_variance = 0.160612739503194_rkind
  Real(KIND=rkind), Parameter :: expt1_std_dev  = 0.400765192479579_rkind
  Real(KIND=rkind), Parameter :: expt1_skewness = -9.385420471024569E-004_rkind
  Real(KIND=rkind), Parameter :: expt1_kurtosis = -1.118058336968986E-002_rkind
!
  Real(KIND=rkind), Parameter :: expt2_mode     = Huge ( 1.0_rkind )
  Real(KIND=rkind), Parameter :: expt2_median   = 13.9750564800267_rkind
  Real(KIND=rkind), Parameter :: expt2_mean     = 13.9773690470426_rkind
  Real(KIND=rkind), Parameter :: expt2_variance = 24.8303048030747_rkind
  Real(KIND=rkind), Parameter :: expt2_std_dev  = 4.98300158569860_rkind
  Real(KIND=rkind), Parameter :: expt2_skewness = -5.398012462101264E-003_rkind
  Real(KIND=rkind), Parameter :: expt2_kurtosis = -7.728137769809074E-004_rkind
!
  Real(KIND=rkind), Parameter :: tolerance = 1.0E-08_rkind
!
! Test 1
!
  mean = 5.0_rkind
  std_dev = 0.4_rkind
  Do i = 1, n
     data(i) = RND%RN()
  End Do
  DO i = 1, n-1, 2
     temp = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * COS(2_rkind*pi*data(i+1)) + mean
     data(i+1) = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * SIN(2_rkind*pi*data(i+1)) + mean
     data(i) = temp
  END DO
!
  Open ( newunit=LU, file='data01.out', status='replace' )
  Do i = 1, n, 10
     Write ( unit=LU, fmt=1 ) (data(i+j),j=0,9)
  End Do
  Close ( unit=LU )
!
  Call a%set_data ( data )
!
  Open ( newunit=LU, file='data01.stat', status='replace' )
  Write ( unit=LU, fmt=2 ) 'Mode  : ', a%get_mode()
  Write ( unit=LU, fmt=2 ) 'Median: ', a%get_median()
  Write ( unit=LU, fmt=2 ) 'Mean  : ', a%get_mean()
  Write ( unit=LU, fmt=2 ) 'Var   : ', a%get_variance()
  Write ( unit=LU, fmt=2 ) 'STD   : ', a%get_std_dev()
  Write ( unit=LU, fmt=2 ) 'Skew  : ', a%get_skewness()
  Write ( unit=LU, fmt=2 ) 'Kurt  : ', a%get_kurtosis()
  Close ( unit=LU )
!
  If ( absolute_error ( expt1_mode,     a%get_mode()     ) .gt. tolerance ) Error Stop "Incorrect Mode"
  If ( absolute_error ( expt1_median,   a%get_median()   ) .gt. tolerance ) Error Stop "Incorrect Median"
  If ( absolute_error ( expt1_mean,     a%get_mean()     ) .gt. tolerance ) Error Stop "Incorrect Mean"
  If ( absolute_error ( expt1_variance, a%get_variance() ) .gt. tolerance ) Error Stop "Incorrect Variance"
  If ( absolute_error ( expt1_std_dev,  a%get_std_dev()  ) .gt. tolerance ) Error Stop "Incorrect Std_Dev"
  If ( absolute_error ( expt1_skewness, a%get_skewness() ) .gt. tolerance ) Error Stop "Incorrect Skewness"
  If ( absolute_error ( expt1_kurtosis, a%get_kurtosis() ) .gt. tolerance ) Error Stop "Incorrect Kurtosis"
!
  Call a%clear_data()
!
! Test 2
!
  mean = 14.0_rkind
  std_dev = 5.0_rkind
  Do i = 1, n
     data(i) = RND%RN()
  End Do
  DO i = 1, n-1, 2
     temp = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * COS(2_rkind*pi*data(i+1)) + mean
     data(i+1) = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * SIN(2_rkind*pi*data(i+1)) + mean
     data(i) = temp
  END DO
!
  Open ( newunit=LU, file='data02.out', status='replace' )
  Do i = 1, n, 10
     Write ( unit=LU, fmt=1 ) (data(i+j),j=0,9)
  End Do
  Close ( unit=LU )
!
  Call a%set_data ( data )
!
  Open ( newunit=LU, file='data02.stat', status='replace' )
  Write ( unit=LU, fmt=2 ) 'Mode  : ', a%get_mode()
  Write ( unit=LU, fmt=2 ) 'Median: ', a%get_median()
  Write ( unit=LU, fmt=2 ) 'Mean  : ', a%get_mean()
  Write ( unit=LU, fmt=2 ) 'Var   : ', a%get_variance()
  Write ( unit=LU, fmt=2 ) 'STD   : ', a%get_std_dev()
  Write ( unit=LU, fmt=2 ) 'Skew  : ', a%get_skewness()
  Write ( unit=LU, fmt=2 ) 'Kurt  : ', a%get_kurtosis()
  Close ( unit=LU )
!
  If ( absolute_error ( expt2_mode,     a%get_mode()     ) .gt. tolerance ) Error Stop "Incorrect Mode"
  If ( absolute_error ( expt2_median,   a%get_median()   ) .gt. tolerance ) Error Stop "Incorrect Median"
  If ( absolute_error ( expt2_mean,     a%get_mean()     ) .gt. tolerance ) Error Stop "Incorrect Mean"
  If ( absolute_error ( expt2_variance, a%get_variance() ) .gt. tolerance ) Error Stop "Incorrect Variance"
  If ( absolute_error ( expt2_std_dev,  a%get_std_dev()  ) .gt. tolerance ) Error Stop "Incorrect Std_Dev"
  If ( absolute_error ( expt2_skewness, a%get_skewness() ) .gt. tolerance ) Error Stop "Incorrect Skewness"
  If ( absolute_error ( expt2_kurtosis, a%get_kurtosis() ) .gt. tolerance ) Error Stop "Incorrect Kurtosis"
!
  Call a%clear_data()
!
! Running average test
!
  ave_ele = 5.0_rkind
  ave_ary = 5.0_rkind
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ary ) ) .gt. tolerance ) Error Stop "Running average array failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( absolute_error ( 5.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Running average element failed"
  If ( a%get_N()                                              .ne. n+3       ) Error Stop "Running average get_N failed"
  Call a%Reset_Running_Average ()
  ave_ele = 4.0_rkind
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( a%get_N()                                              .ne. 3         ) Error Stop "Reset running average get_N failed"
!
  print *,"Test passed."
!
1 Format ( :, 1000(1pe23.14,','),1pe23.14 )
2 Format ( a, 1pe23.14 )
!
Contains

   Elemental Function absolute_error(expected, actual) Result(abs_err)
     Real(rkind), Intent(In) :: expected, actual
     Real(rkind) :: abs_err
     abs_err = Abs( ( actual - expected )/ expected )
   End Function

End Program test
