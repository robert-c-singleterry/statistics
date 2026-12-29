Module statistical_data_mod
!
  Use kind_parameters_mod
  Use sort_data_mod
!
  Implicit None
!
  Private
  Public Statistical_Data
!
!====================================================================================================
!
  Type Statistical_Data
!
     Private
!
! Running Average
!
     Integer(KIND=ikind)                         :: N     = 0_ikind
     Real(KIND=rkind)                            :: Ave_N = 0.0_rkind
!
! Sample and Population statistics
!
     Real(KIND=rkind), Allocatable, Dimension(:) :: data
     Real(KIND=rkind)                            ::  mode,          median,          mean,          variance,          std_dev,          skewness,          kurtosis
     Logical                                     :: Dmode=.false., Dmedian=.false., Dmean=.false., Dvariance=.false., Dstd_dev=.false., Dskewness=.false., Dkurtosis=.false.
     Logical                                     :: Sample, set_Sample = .true., set_Population = .false.
!
! Sort used for median
!
     Type ( Sort_Data )                          :: SD
!
  Contains
!
     Procedure, Public  :: set_data
     Procedure, Public  :: clear_data
!
     Procedure, Public  :: get_Sample_set
     Procedure, Public  :: get_Population_set
!
     Procedure, Public  :: Reset_Running_Average
     Procedure, Private ::                  Running_Average_Element,    Running_Average_Array
     Generic,   Public  :: get_runave    => Running_Average_Element,    Running_Average_Array
     Procedure, Public  :: get_N
!
     Procedure, Private ::                 get_elemental_data,          get_array_data
     Generic,   Public  :: get_data     => get_elemental_data,          get_array_data
!
     Procedure, Private ::                 Statistical_Mode_impure,     Statistical_Mode_pure
     Generic,   Public  :: get_mode     => Statistical_Mode_impure,     Statistical_Mode_pure
!
     Procedure, Private ::                 Statistical_Median_impure,   Statistical_Median_pure
     Generic,   Public  :: get_median   => Statistical_Median_impure,   Statistical_Median_pure
!
     Procedure, Private ::                 Statistical_Mean_impure,     Statistical_Mean_pure
     Generic,   Public  :: get_mean     => Statistical_Mean_impure,     Statistical_Mean_pure
!
     Procedure, Private ::                 Statistical_Variance_impure, Statistical_Variance_pure
     Generic,   Public  :: get_variance => Statistical_Variance_impure, Statistical_Variance_pure
!
     Procedure, Private ::                 Statistical_Std_Dev_impure,  Statistical_Std_Dev_pure
     Generic,   Public  :: get_std_dev  => Statistical_Std_Dev_impure,  Statistical_Std_Dev_pure
!
     Procedure, Private ::                 Statistical_Skewness_impure, Statistical_Skewness_pure
     Generic,   Public  :: get_skewness => Statistical_Skewness_impure, Statistical_Skewness_pure
!
     Procedure, Private ::                 Statistical_Kurtosis_impure, Statistical_Kurtosis_pure
     Generic,   Public  :: get_kurtosis => Statistical_Kurtosis_impure, Statistical_Kurtosis_pure
!
  End Type Statistical_Data
!
!====================================================================================================
!
  Interface
!
!====================================================================================================
!
     Module Function set_data ( this, array, sample ) Result ( Success )
       Implicit None
       Class ( Statistical_Data ),     Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(in)    :: array
       Logical, Optional,              Intent(in)    :: sample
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
     Module Function get_Sample_set ( this ) Result ( sample )
       Implicit None
       Class ( Statistical_Data ), Intent(in) :: this
       Logical                                :: sample
     End Function get_Sample_set
!
     Module Function get_Population_set ( this ) Result ( sample )
       Implicit None
       Class ( Statistical_Data ), Intent(in) :: this
       Logical                                :: sample
     End Function get_Population_set
!
!====================================================================================================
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
!====================================================================================================
!
     Module Function Statistical_Mode_impure ( this ) Result ( mode )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind)                          :: mode
     End Function Statistical_Mode_impure
!
     Module Pure Function Statistical_Mode_pure ( this, data, sample ) Result ( mode )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: mode
     End Function Statistical_Mode_pure
!
     Module Function Statistical_Median_impure ( this ) Result ( median )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind)                          :: median
     End Function Statistical_Median_impure
!
     Module Pure Function Statistical_Median_pure ( this, data, sample ) Result ( median )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: median
     End Function Statistical_Median_pure
!
     Module Function Statistical_Mean_impure ( this ) Result ( mean )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind)                          :: mean
     End Function Statistical_Mean_impure
!
     Module Function Statistical_Mean_pure ( this, data, sample ) Result ( mean )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: mean
     End Function Statistical_Mean_pure
!
     Module Function Statistical_Variance_impure ( this, mean ) Result ( variance )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind)                          :: variance
     End Function Statistical_Variance_impure
!
     Module Function Statistical_Variance_pure ( this, data, sample ) Result ( variance )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: variance
     End Function Statistical_Variance_pure
!
     Module Function Statistical_Std_Dev_impure ( this, mean ) Result ( std_dev )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind)                          :: std_dev
     End Function Statistical_Std_Dev_impure
!
     Module Function Statistical_Std_Dev_pure ( this, data, sample ) Result ( std_dev )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: std_dev
     End Function Statistical_Std_Dev_pure
!
     Module Function Statistical_Skewness_impure ( this, mean, std_dev ) Result ( skewness )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind), Optional, Intent(in)    :: std_dev
       Real(KIND=rkind)                          :: skewness
     End Function Statistical_Skewness_impure
!
     Module Function Statistical_Skewness_pure ( this, data, sample ) Result ( skewness )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: skewness
     End Function Statistical_Skewness_pure
!
     Module Function Statistical_Kurtosis_impure ( this, mean, std_dev ) Result ( kurtosis )
       Implicit None
       Class ( Statistical_Data ), Intent(inout) :: this
       Real(KIND=rkind), Optional, Intent(in)    :: mean
       Real(KIND=rkind), Optional, Intent(in)    :: std_dev
       Real(KIND=rkind)                          :: kurtosis
     End Function Statistical_Kurtosis_impure
!
     Module Function Statistical_Kurtosis_pure ( this, data, sample ) Result ( kurtosis )
       Implicit None
       Class ( Statistical_Data ),     Intent(in) :: this
       Real(KIND=rkind), Dimension(:), Intent(in) :: data
       Logical,                        Intent(in) :: sample
       Real(KIND=rkind)                           :: kurtosis
     End Function Statistical_Kurtosis_pure
!
!====================================================================================================
!
  End Interface
!
!====================================================================================================
!
End Module statistical_data_mod
