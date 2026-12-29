Submodule ( statistical_data_mod ) statistical_kurtosis_smod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Kurtosis_impure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: mn, sd, temp
!
     If ( this%Dkurtosis ) Then
        kurtosis = this%kurtosis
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
           If ( Present ( std_dev ) ) Then
              sd = Real(std_dev,srkind)
           Else
              If ( this%Dstd_dev ) Then
                 sd = Real(this%std_dev,srkind)
              Else
                 sd = Real(this%Statistical_Std_Dev_impure(Real(mn,rkind)),srkind)
              End If
           End If
!
           If ( sd .ne. 0.0_srkind ) Then
              temp = 0.0_srkind
              Associate ( D => this%data )
                Do Concurrent ( i = 1:N ) Default ( none ) &
                     Shared ( D, mn )                      &
                     Reduce ( + : temp )
                   temp = temp + (Real(D(i),srkind)-mn)**4
                End Do
              End Associate
              If ( this%Sample ) Then
                 temp = temp * ( Real(N,srkind)*Real(N+1_ikind,srkind) ) / ( Real(N-1_ikind,srkind)*Real(N-2_ikind,srkind)*Real(N-3_ikind,srkind)*(sd**4) )
                 temp = temp - ( 3.0_srkind*(Real(N-1_ikind,srkind)**2) ) / ( Real(N-2_ikind,srkind)*Real(N-3_ikind,srkind) )
              Else
                 temp = temp / ( Real(N,srkind) * (sd**4) )
                 temp = temp - 3.0_srkind
              End If
              kurtosis = Real(temp,rkind)
           Else
              kurtosis = Huge ( kurtosis )
           End If
!
        Else
!
           kurtosis = Huge ( kurtosis )
!
        End If
!
        this%kurtosis = kurtosis
        this%Dkurtosis = .true.
!
     End If
!
  End Procedure Statistical_Kurtosis_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Kurtosis_pure
!
     Integer(KIND=ikind) :: i, N
     Real(KIND=srkind)   :: temp, mean, sd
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
        sd = 0.0_srkind
        Associate ( D => data )
          Do Concurrent ( i = 1:N ) Default ( none ) &
               Shared ( D, mean )                    &
               Reduce ( + : sd )
             sd = sd +  ( Real(D(i),srkind) - mean ) ** 2
          End Do
        End Associate
        If ( Sample ) Then
           sd = sd / Real(N-1_ikind,srkind)
        Else
           sd = sd / Real(N,srkind)
        End If
        sd = sqrt(sd)
!
        temp = 0.0_srkind
        Associate ( D => data )
          Do Concurrent ( i = 1:N ) Default ( none ) &
               Shared ( D, mean, sd )                &
               Reduce ( + : temp )
             temp = temp + ( Real(D(i),srkind) - mean ) ** 4
          End Do
        End Associate
        If ( Sample ) Then
           temp = temp * ( Real(N,srkind)*Real(N+1_ikind,srkind) ) / ( Real(N-1_ikind,srkind)*Real(N-2_ikind,srkind)*Real(N-3_ikind,srkind)*(sd**4) )
           temp = temp - ( 3.0_srkind*(Real(N-1_ikind,srkind)**2) ) / ( Real(N-2_ikind,srkind)*Real(N-3_ikind,srkind) )
        Else
           temp = temp / ( Real(N,srkind) * (sd**4) )
           temp = temp - 3.0_srkind
        End If
        kurtosis = Real(temp,rkind)
!
     Else
!
        kurtosis = HUGE ( kurtosis )
!
     End If
!
  End Procedure Statistical_Kurtosis_pure
!
!====================================================================================================
!
End Submodule statistical_kurtosis_smod
