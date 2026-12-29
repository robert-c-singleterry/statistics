Submodule ( statistical_data_mod ) statistical_std_dev_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Std_Dev_impure
!
     Integer(KIND=ikind) :: N
     Real(KIND=rkind)    :: mn
!
     If ( this%Dstd_dev ) Then
        std_dev = this%std_dev
     Else
!
        N = Size ( this%data )
        If ( N .ne. 0 ) Then
!
           If ( this%Dvariance ) Then
              std_dev = sqrt ( this%variance )
           Else
!
              If ( Present ( mean ) ) Then
                 mn = mean
              Else
                 If ( this%Dmean ) Then
                    mn = this%mean
                 Else
                    mn = this%Statistical_Mean_impure()
                 End If
              End If
!
              std_dev = sqrt ( this%Statistical_Variance_impure(mn) )
!
           End If
!
        Else
!
           std_dev = Huge ( std_dev )
!
        End If
!
        this%std_dev = std_dev
        this%Dstd_dev = .true.
!
     End If
!
  End Procedure Statistical_Std_Dev_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Std_Dev_pure
!
     Integer(KIND=ikind) :: N
!
     N = Size ( data )
     If ( N .ne. 0_ikind ) Then
!
        std_dev = sqrt ( this%Statistical_Variance_pure ( data, sample ) )
!
     Else
!
        std_dev = HUGE ( std_dev )
!
     End If
!
  End Procedure Statistical_Std_Dev_pure
!
!====================================================================================================
!
End Submodule statistical_std_dev_smod
