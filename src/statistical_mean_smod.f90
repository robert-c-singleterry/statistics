Submodule ( statistical_data_mod ) statistical_mean_smod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Mean_impure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: temp
!
     If ( this%Dmean ) Then
!
        mean = this%mean
!
     Else
!
        N = Size(this%data)
        If ( N .ne. 0 ) Then
           temp = 0.0_srkind
           Associate ( D => this%data )
             Do Concurrent ( i = 1:N ) Default ( none ) &
                  Shared ( D )                          &
                  Reduce ( + : temp )
                temp = temp + Real(D(i),srkind)
             End Do
           End Associate
           temp = temp / Real(N,srkind)
           mean = Real(temp,rkind)
        Else
           mean = Huge ( mean )
        End If
        this%mean = mean
        this%Dmean = .true.
!
     End If
!
  End Procedure Statistical_Mean_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Mean_pure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: temp
!
     N = Size(data)
     If ( N .ne. 0_ikind ) Then
        temp = 0.0_srkind
        Associate ( D => data )
          Do Concurrent ( i = 1:N ) Default ( none ) &
               Shared ( D )                          &
               Reduce ( + : temp )
             temp = temp + Real(D(i),srkind)
          End Do
        End Associate
        temp = temp / Real(N,srkind)
        mean = Real(temp,rkind)
     Else
        mean = Huge ( mean )
     End If
!
  End Procedure Statistical_Mean_pure
!
!====================================================================================================
!
End Submodule statistical_mean_smod
