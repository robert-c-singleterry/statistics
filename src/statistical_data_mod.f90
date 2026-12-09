Module statistical_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public Statistical_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type Statistical_Data
!
     Private
     Integer(KIND=ikind)                         :: N=0_ikind
     Real(KIND=rkind)                            :: Ave_N=0.0_rkind
!
     Real(KIND=rkind), Allocatable, Dimension(:) :: data
     Real(KIND=rkind)                            ::  mode,          median,          mean,          variance,          std_dev,          skewness,          kurtosis
     Logical                                     :: Dmode=.false., Dmedian=.false., Dmean=.false., Dvariance=.false., Dstd_dev=.false., Dskewness=.false., Dkurtosis=.false.
!
  Contains
!
     Procedure, Public  :: set_data
     Procedure, Public  :: clear_data
!
     Procedure, Public  :: Reset_Running_Average
     Procedure, Private ::                  Running_Average_Element, Running_Average_Array
     Generic,   Public  :: get_runave    => Running_Average_Element, Running_Average_Array
     Procedure, Public  :: get_N
!
     Procedure, Private ::                 get_elemental_data, get_array_data
     Generic,   Public  :: get_data     => get_elemental_data, get_array_data
!
     Procedure, Private ::                 Statistical_Mode
     Generic,   Public  :: get_mode     => Statistical_Mode
!
     Procedure, Private ::                 Statistical_Median
     Generic,   Public  :: get_median   => Statistical_Median
!
     Procedure, Private ::                 Statistical_Mean
     Generic,   Public  :: get_mean     => Statistical_Mean
!
     Procedure, Private ::                 Statistical_Variance
     Generic,   Public  :: get_variance => Statistical_Variance
!
     Procedure, Private ::                 Statistical_Std_Dev
     Generic,   Public  :: get_std_dev  => Statistical_Std_Dev
!
     Procedure, Private ::                 Statistical_Skewness
     Generic,   Public  :: get_skewness => Statistical_Skewness
!
     Procedure, Private ::                 Statistical_Kurtosis
     Generic,   Public  :: get_kurtosis => Statistical_Kurtosis
!
  End Type Statistical_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Reset_Running_Average ( this ) Result ( Success )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Logical                                   :: Success
     End Function Reset_Running_Average
!
     Module Function Running_Average_Element ( this, XN ) Result ( ave )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind),           Intent(in)    :: XN
       Real(KIND=rkind)                          :: ave
     End Function Running_Average_Element
!
     Module Function Running_Average_Array ( this, XN ) Result ( ave )
       Implicit None
       Class ( Statistical_Data ),     Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(in)    :: XN
       Real(KIND=rkind)                              :: ave
     End Function Running_Average_Array
!
     Module Pure Function get_N ( this ) Result ( N )
       Implicit None
       Class ( Statistical_Data ), Intent(in) :: this
       Integer(KIND=ikind)                    :: N
     End Function get_N
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Statistical_Mode ( this, pct_freq ) Result ( mode )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: pct_freq
       Real(KIND=rkind)                          :: mode
     End Function Statistical_Mode
!
     Module Function Statistical_Median ( this ) Result ( median )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind)                          :: median
     End Function Statistical_Median
!
     Module Function Statistical_Mean ( this ) Result ( mean )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind)                          :: mean
     End Function Statistical_Mean
!
     Module Function Statistical_Variance ( this, mean ) Result ( variance )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind)                          :: variance
     End Function Statistical_Variance
!
     Module Function Statistical_Std_Dev ( this, mean ) Result ( std_dev )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind)                          :: std_dev
     End Function Statistical_Std_Dev
!
     Module Function Statistical_Skewness ( this, mean, std_dev ) Result ( skewness )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind), Optional, Intent(in)    :: std_dev
       Real(KIND=rkind)                          :: skewness
     End Function Statistical_Skewness
!
     Module Function Statistical_Kurtosis ( this, mean, std_dev ) Result ( kurtosis )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind), Optional, Intent(in)    :: std_dev
       Real(KIND=rkind)                          :: kurtosis
     End Function Statistical_Kurtosis
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_data ( this, array ) Result ( Success )
       Implicit None
       Class ( Statistical_Data ),     Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(in)    :: array
       Logical                                       :: Success
     End Function  set_data
!
     Module Function clear_data ( this ) Result ( Success )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Logical                                   :: Success
     End Function clear_data
!
     Module Pure Function get_elemental_data ( this, d ) Result ( data )
       Implicit None
       Class ( Statistical_Data ), Intent(in) :: this
       Integer(KIND=ikind),        Intent(in) :: d
       Real   (KIND=rkind)                    :: data
     End Function get_elemental_data
!
     Module Pure Function get_array_data ( this ) Result ( data )
       Implicit None
       Class ( Statistical_Data ),      Intent(in) :: this
       Real(KIND=rkind), Allocatable, Dimension(:) :: data
     End Function get_array_data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module statistical_data_mod
