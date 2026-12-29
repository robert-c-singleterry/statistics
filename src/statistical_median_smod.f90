Submodule ( statistical_data_mod ) statistical_median_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Median_impure
!
     Integer(KIND=ikind)                         :: N
     Real(KIND=rkind), Allocatable, Dimension(:) :: xcopy
!
     If ( this%Dmedian ) Then
!
        median = this%median
!
     Else
!
        N = Size ( this%data )
        If ( N .ne. 0 ) Then
           xcopy = this%SD%Sort_Data ( this%data )
           If ( mod(N,2) .eq. 0 ) Then
              median = ( xcopy(N/2) + xcopy(N/2+1) ) / 2.0_rkind
           Else
              median = xcopy(N/2+1)
           End If
           Deallocate ( xcopy )
        Else
           median = Huge ( median )
        End If
        this%median = median
        this%Dmedian = .true.
!
     End If
!
  End Procedure Statistical_Median_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Median_pure
!
     Integer(KIND=ikind)                         :: N
     Real(KIND=rkind), Allocatable, Dimension(:) :: xcopy
!
     N = Size ( data )
     If ( N .ne. 0_ikind ) Then
        xcopy = this%SD%Sort_Data ( data )
        If ( mod(N,2) .eq. 0 ) Then
           median = ( xcopy(N/2) + xcopy(N/2+1) ) / 2.0_rkind
        Else
           median = xcopy(N/2+1)
        End If
        Deallocate ( xcopy )
     Else
        median = HUGE ( median )
     End If
!
  End Procedure Statistical_Median_pure
!
!====================================================================================================
!
End Submodule statistical_median_smod
