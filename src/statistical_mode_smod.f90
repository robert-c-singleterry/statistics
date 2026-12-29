Submodule ( statistical_data_mod ) statistical_mode_smod
!
  Implicit None
  Real(KIND=srkind), Parameter :: PI = acos(-1.0_srkind)
  Real(KIND=srkind), Parameter :: INV_SQRT_2PI = 1.0_srkind / sqrt(2.0_srkind * PI)
!
Contains
!
!====================================================================================================
!
  Module Procedure Statistical_Mode_impure
!
     If ( this%Dmode ) Then
        mode = this%mode
     Else
        mode = Real ( estimate_mode_kde ( Real(this%data,srkind) ), rkind )
        this%mode = mode
        this%Dmode = .true.
     End If
!
  End Procedure Statistical_Mode_impure
!
!====================================================================================================
!
  Module Procedure Statistical_Mode_pure
     mode = Real ( estimate_mode_kde ( Real(data,srkind) ), rkind )
  End Procedure Statistical_Mode_pure
!
!====================================================================================================
!
  Pure Function estimate_mode_kde ( data, n_grid, bandwidth ) Result ( mode_val )
!
    Implicit None
!
    Real(KIND=srkind), Dimension(:),  Intent(in) :: data
    Integer(KIND=ikind), Optional,    Intent(in) :: n_grid
    Real(KIND=srkind),   Optional,    Intent(in) :: bandwidth
    Real(KIND=srkind)                            :: mode_val
!
    Integer(KIND=ikind)                          :: ng, i, max_idx, n
    Real(KIND=srkind)                            :: h, x_min, x_max, dx, sd, y_left, y_center, y_right, denom
    Real(KIND=srkind), Allocatable, Dimension(:) :: grid, pdf
!
    n = size(data)
    If ( n .eq. 0_ikind ) Then
       mode_val = 0.0_rkind
       Return
    Else If ( n .eq. 1_ikind ) Then
       mode_val = Real(data(1),rkind)
       Return
    End If
!
! 1. Bandwidth selection (Silverman's rule of thumb if not provided)
    If ( Present(bandwidth) ) Then
       h = bandwidth
    Else
       sd = std_dev(data)
       h = 1.06_srkind * sd * (Real(n,srkind)**(-0.2_srkind))
       If ( h .le. tiny(1.0_srkind) ) h = 1.0e-3_srkind
    End If
!
! 2. Set up evaluation grid
    ng = 1024
    If ( Present(n_grid) ) ng = max(16_ikind,n_grid)
!
    x_min = minval(data)
    x_max = maxval(data)
    dx = (x_max - x_min) / Real(ng-1_ikind,srkind)
!
    Allocate ( grid(ng), pdf(ng) )
    do i = 1, ng
       grid(i) = x_min + real(i - 1, srkind) * dx
       pdf(i) = gaussian_kde_point(grid(i), data, h)
    end do
!
! 3. Find peak
    max_idx = maxloc ( pdf, dim=1 )
    mode_val = Real(grid(max_idx),rkind)
!
! 4. Refine with 3-point parabolic interpolation
    If ( ( max_idx .gt. 1_ikind )  .and.  ( max_idx .lt. ng ) ) Then
       y_left   = pdf ( max_idx - 1_ikind )
       y_center = pdf ( max_idx           )
       y_right  = pdf ( max_idx + 1_ikind )
       denom = y_left - 2.0_srkind * y_center + y_right
       If ( abs(denom) .gt. tiny(1.0_srkind) ) Then
          mode_val = mode_val + 0.5_srkind * dx * ( y_left - y_right ) / denom
       End If
    End If
!
  End Function estimate_mode_kde
!
!====================================================================================================
!
  Pure Function std_dev ( x ) Result ( sd )
!
    Implicit None
!
    Real(KIND=srkind), Dimension(:), Intent(in) :: x
    Real(KIND=srkind)                           :: sd
!
    Real(KIND=srkind)                           :: mean_val
    Integer(KIND=ikind)                         :: n, j
!
    n = size(x)
!
    If ( n .le. 1_ikind ) Then
       sd = 0.0_srkind
       Return
    End If
!
    Do Concurrent ( j = 1:n ) Default ( none ) &
         Shared ( x )                          &
         Reduce ( + : mean_val )
       mean_val = x(j)
    End Do
    mean_val = mean_val / Real(n,srkind)
!
    Do Concurrent ( j = 1:n ) Default ( none ) &
         Shared ( x, mean_val )                &
         Reduce ( + : sd )
       sd = ( x(j) - mean_val ) ** 2
    End Do
    sd = sqrt ( sd ) / Real(n-1_ikind,srkind)
!
  End Function std_dev
!
!====================================================================================================
!
  Pure Function gaussian_kde_point ( x_eval, data, h ) Result ( density )
!
    Implicit None
!
    Real(KIND=srkind),               Intent(in) :: x_eval, h
    Real(KIND=srkind), Dimension(:), Intent(in) :: data
    Real(KIND=srkind)                           :: density
!
    Integer(KIND=ikind)                         :: n, j
!
    n = size(data)
!
    Do Concurrent ( j = 1:n ) Default ( none ) &
         Shared ( x_eval, data, n, h )         &
         Reduce ( + : density )
       density = density + ( exp ( -0.5_srkind * ( ( x_eval - data(j) ) / h ) **2 ) )
    End Do
!
    density = density  * INV_SQRT_2PI / (real(n, srkind) * h)
!
  End Function gaussian_kde_point
!
!====================================================================================================
!
End Submodule statistical_mode_smod
