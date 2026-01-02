Submodule ( statistical_data_mod ) statistical_mode_smod
!
  Implicit None
!
Contains
!
  Module Procedure Statistical_Mode
!
     Use sort_data_mod
!
     Integer(KIND=ikind)                            :: N, Nf
     Real(KIND=rkind)                               :: freq
     Real(KIND=rkind),    Allocatable, Dimension(:) :: xcopy, freq_data
     Type ( Sort_Data )                             :: SD
!
    If ( Present(pct_freq) ) Then
       freq = pct_freq / 100.0_rkind
    Else
       freq = 0.1_rkind   ! 10%
    End If
    N = Size(this%data)
!
print '(a)', 'The mode has not been implemented yet'
N = 0
    If ( N .ne. 0 ) Then
       Allocate ( xcopy(N), source=this%data )
       Call SD%sort_data ( xcopy )
       
    Else
       mode = Huge ( mode )
    End If
    this%mode = mode
    this%Dmode = .true.
!
  End Procedure Statistical_Mode
!
End Submodule statistical_mode_smod
