Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
  Use statistical_data_mod
!
  Implicit None
!
  Integer(KIND=ikind), Parameter :: n=100000
  Integer(KIND=ikind)            :: i, j
  Real(KIND=rkind), Parameter    :: pi = 4.0_rkind * atan( 1.0_rkind )
  Real(KIND=rkind)               :: mean, std_dev, temp, rave, ave_ele
  Real(KIND=rkind), Dimension(n) :: data, ave_ary
  Type ( Random_Number_Data )    :: RND
  Type ( Statistical_Data )      :: a
!
  Real(KIND=rkind), Parameter :: expt1_mode     =  Huge ( 1.0_rkind )
  Real(KIND=rkind), Parameter :: expt1_median   =  4.998822534346504E+00_rkind
  Real(KIND=rkind), Parameter :: expt1_mean     =  5.000137218923193E+00_rkind
  Real(KIND=rkind), Parameter :: expt1_variance =  1.602150923613327E-01_rkind
  Real(KIND=rkind), Parameter :: expt1_std_dev  =  4.002687751515632E-01_rkind
  Real(KIND=rkind), Parameter :: expt1_skewness =  6.804674967637684E-03_rkind
  Real(KIND=rkind), Parameter :: expt1_kurtosis =  2.189289697054786E-03_rkind
!
  Real(KIND=rkind), Parameter :: expt2_mode     = Huge ( 1.0_rkind )
  Real(KIND=rkind), Parameter :: expt2_median   = 1.398528167933130E+01_rkind
  Real(KIND=rkind), Parameter :: expt2_mean     = 1.400171523653979E+01_rkind
  Real(KIND=rkind), Parameter :: expt2_variance = 2.503360818145789E+01_rkind
  Real(KIND=rkind), Parameter :: expt2_std_dev  = 5.003359689394506E+00_rkind
  Real(KIND=rkind), Parameter :: expt2_skewness = 6.804674967710262E-03_rkind
  Real(KIND=rkind), Parameter :: expt2_kurtosis = 2.189289697143160E-03_rkind
!
 Real(KIND=rkind), Parameter :: tolerance = 1.0E-08_rkind
!
! Test 1
!
  mean = 5.0_rkind
  std_dev = 0.4_rkind
  data(1) = RND%RN ( seed=1234567890_ikind )
  Do i = 2, n
     data(i) = RND%RN()
  End Do
  Do i = 1, n-1, 2
     temp      = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * COS(2_rkind*pi*data(i+1)) + mean
     data(i+1) = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * SIN(2_rkind*pi*data(i+1)) + mean
     data(i)   = temp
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
  If ( .not. a%clear_data()                                               ) Error Stop "1: clear_data failed"
  If ( .not. RND%RN_Reset()                                               ) Error Stop "1: RN_Reset failed"
!
! Test 2
!
  mean = 14.0_rkind
  std_dev = 5.0_rkind
  data(1) = RND%RN ( seed=1234567890_ikind )
  Do i = 2, n
     data(i) = RND%RN()
  End Do
  Do i = 1, n-1, 2
     temp = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * COS(2_rkind*pi*data(i+1)) + mean
     data(i+1) = std_dev * SQRT(-2.0_rkind*LOG(data(i))) * SIN(2_rkind*pi*data(i+1)) + mean
     data(i) = temp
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
  If ( .not. a%clear_data()                                               ) Error Stop "2: clear_data failed"
  If ( .not. RND%RN_Reset()                                               ) Error Stop "2: RN_Reset failed"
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
  If ( .not. a%Reset_Running_Average()                                       ) Error Stop "Running Average Reset failed"
  ave_ele = 4.0_rkind
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( absolute_error ( 4.0_rkind, a%get_runave ( ave_ele ) ) .gt. tolerance ) Error Stop "Reset running average element failed"
  If ( a%get_N()                                              .ne. 3         ) Error Stop "Reset running average get_N failed"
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
