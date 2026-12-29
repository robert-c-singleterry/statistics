Submodule (statistical_data_mod) statistical_accessors_smod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure set_data
!
     Success = .false.
!
     If ( Allocated ( this%data ) ) Then
        Write ( *, '(a)' ) 'set_data: Data Vector already allocated - execute clear_data first'
        Return
     End If
     this%data = array
!
     If ( .not. this%SD%set_Method ( this%SD%get_Binary_Sort() ) ) Then
        Write ( *, '(a)' ) 'set_data: setting the mode sorting method to Quick Sort failed'
        Return
     End If
!
     If ( Present(sample) ) Then
        this%Sample = sample
     Else
        this%Sample = .true.
     End If
!
     Success = .true.
!
  End Procedure set_data
!
!====================================================================================================
!
  Module Procedure clear_data
!
     Success = .false.
!
     If ( Allocated ( this%data ) ) Then
        Deallocate ( this%data )
     Else
        Write ( *, '(a)' ) 'clear_data: Data Vector was not allocated - execute set_data first'
        Return
     End If
!
     this%mode      = 0.0_rkind
     this%median    = 0.0_rkind
     this%mean      = 0.0_rkind
     this%variance  = 0.0_rkind
     this%std_dev   = 0.0_rkind
     this%skewness  = 0.0_rkind
     this%kurtosis  = 0.0_rkind
!
     this%Dmode     = .false.
     this%Dmedian   = .false.
     this%Dmean     = .false.
     this%Dvariance = .false.
     this%Dstd_dev  = .false.
     this%Dskewness = .false.
     this%Dkurtosis = .false.
!
     this%Sample    = .true.
!
     Success = .true.
!
  End Procedure clear_data
!
!====================================================================================================
!
  Module Procedure get_elemental_data
     If ( ( d .ge. 1 )  .or.  ( d .le. Size(this%data) ) ) Then
        data = this%data(d)
     Else
        Error Stop "get_elemental_data: index is not between 1 or the size of the array"
     End If
  End Procedure get_elemental_data
!
!====================================================================================================
!
  Module Procedure get_array_data
     data = this%data
  End Procedure get_array_data
!
!====================================================================================================
!
  Module Procedure get_Sample_set
     sample = this%set_Sample
  End Procedure get_Sample_set
!
!====================================================================================================
!
  Module Procedure get_Population_set
     sample = this%set_Population
  End Procedure get_Population_set
!
!====================================================================================================
!
End Submodule statistical_accessors_smod
