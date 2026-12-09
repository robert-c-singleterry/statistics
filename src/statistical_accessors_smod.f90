Submodule (statistical_data_mod) statistical_accessors_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_data
     Success = .false.
     If ( Allocated ( this%data ) ) Then
        Write ( *, '(a)' ) 'set_data: Data Vector already allocated - execute clear_data first'
        Return
     End If
     Allocate ( this%data(Size(array)), source = array )
     Success = .true.
  End Procedure set_data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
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
     this%median    = 0.0_rkind
     this%mean      = 0.0_rkind
     this%variance  = 0.0_rkind
     this%std_dev   = 0.0_rkind
     this%skewness  = 0.0_rkind
     this%kurtosis  = 0.0_rkind
!
     this%Dmedian   = .false.
     this%Dmean     = .false.
     this%Dvariance = .false.
     this%Dstd_dev  = .false.
     this%Dskewness = .false.
     this%Dkurtosis = .false.
!
     Success = .true.
!
  End Procedure clear_data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_data
     data = this%data(d)
  End Procedure get_elemental_data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_data
     data = this%data
  End Procedure get_array_data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule statistical_accessors_smod
