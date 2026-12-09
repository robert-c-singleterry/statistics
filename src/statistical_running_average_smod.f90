Submodule ( statistical_data_mod ) statistical_running_average_smod
!
  Implicit None
!
Contains
!
  Module Procedure get_N
     N = this%N
  End Procedure get_N
!
  Module Procedure Reset_Running_Average
     Success = .false.
     this%N = 0_ikind
     this%Ave_N = 0.0_rkind
     Success = .true.
  End Procedure Reset_Running_Average
!
  Module Procedure Running_Average_Element
!
     ave = ( ( this%N * this%Ave_N ) + XN ) / Real ( this%N + 1_ikind, rkind )
     this%Ave_N = ave
     this%N = this%N + 1_ikind
!
  End Procedure Running_Average_Element
!
  Module Procedure Running_Average_Array
!
     Integer(KIND=ikind) :: i
!
     Do i = 1, Size(XN)
        ave = ( ( this%N * this%Ave_N ) + XN(i) ) / Real ( this%N + 1_ikind, rkind )
        this%Ave_N = ave
        this%N = this%N + 1_ikind
     End Do
!
  End Procedure Running_Average_Array
!
End Submodule statistical_running_average_smod
