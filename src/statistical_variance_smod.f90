Submodule ( statistical_data_mod ) statistical_variance_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Variance_impure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: mn, temp
!
     If ( this%Dvariance ) Then
        variance = this%variance
     Else
!
        N = Size ( this%data )
        If ( N .ne. 0 ) Then
!
           If ( Present ( mean ) ) Then
              mn = Real(mean,srkind)
           Else
              If ( this%Dmean ) Then
                 mn = Real(this%mean,srkind)
              Else
                 mn = Real(this%Statistical_Mean_impure(),srkind)
              End If
           End If
!
           temp = 0.0_srkind
           Associate ( D => this%data )
             Do Concurrent ( i = 1:N ) Default ( none ) &
                  Shared ( mn, D )                      &
                  Reduce ( + : temp )
                temp = temp + (Real(D(i),srkind)-mn)**2
             End Do
           End Associate
           If ( this%Sample ) Then
              temp = temp / Real(N-1_ikind,srkind)
           Else
              temp = temp / Real(N,srkind)
           End If
           variance = Real(temp,rkind)
!
        Else
!
           variance = Huge ( variance )
!
        End If
!
        this%variance = variance
        this%Dvariance = .true.
!
     End If
!
  End Procedure Statistical_Variance_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Variance_pure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: temp, mean
!
     N = Size ( data )
     If ( N .ne. 0_ikind ) Then
!
        mean = 0.0_srkind
        Associate ( D => data )
          Do Concurrent ( i = 1:N ) Default ( none ) &
               Shared ( D )                          &
               Reduce ( + : mean )
             mean = mean + Real(D(i),srkind)
          End Do
        End Associate
        mean = mean / Real(N,srkind)
!
        temp = 0.0_srkind
        Associate ( D => data )
          Do Concurrent ( i = 1:N ) Default ( none ) &
               Shared ( D, mean )                    &
               Reduce ( + : temp )
             temp = temp + ( Real(D(i),srkind) - mean ) ** 2
          End Do
        End Associate
        If ( Sample ) Then
           temp = temp / Real(N-1_ikind,srkind)
        Else
           temp = temp / Real(N,srkind)
        End If
        variance = Real(temp,rkind)
!
     Else
!
        variance = HUGE ( variance )
!
     End If
!
  End Procedure Statistical_Variance_pure
!
!====================================================================================================
!
End Submodule statistical_variance_smod
