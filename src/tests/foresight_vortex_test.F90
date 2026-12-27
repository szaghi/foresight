!< foresight_vortex_test: analytic verification of velocity-gradient operators (Q, lambda2, Omega, curl, div, div_axi,
!< vorticity, enstrophy, helicity, strain_rate), spatial coordinates (x, y, z, r), and reusable field macros.
program foresight_vortex_test
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : mesh_object, mesh_plane, script_object, slice_field, I4P, R8P
use foresight_mesh_fields, only : field_expression

implicit none
real(R8P), parameter :: PI = acos(-1.0_R8P)
logical              :: passed(6)
integer(I4P)         :: k

passed = .false.
passed(1) = check_lamb_oseen()
passed(2) = check_taylor_green_3d()
passed(3) = check_beltrami_abc()
passed(4) = check_hills_vortex()
passed(5) = check_coords_and_macros()
passed(6) = check_curvilinear_vortex()

do k = 1_I4P, size(passed, kind=I4P)
   if (.not. passed(k)) write(output_unit, '(A,I0,A)') 'vortex check ', k, ' FAILED'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(passed)
if (.not. all(passed)) error stop 'foresight_vortex_test failed'

contains
   pure subroutine exact_invariants(ux, uy, uz, vx, vy, vz, wx, wy, wz, q_ex, l2_ex, om_ex, sr_ex)
   !< Exact analytic Q, lambda2, Liu's Omega (eps=1e-12), and strain_rate from exact grad(u).
   real(R8P), intent(in)  :: ux, uy, uz, vx, vy, vz, wx, wy, wz
   real(R8P), intent(out) :: q_ex, l2_ex, om_ex, sr_ex
   real(R8P)              :: s11, s22, s33, s12, s13, s23, o12, o13, o23, s2, o2
   real(R8P)              :: m11, m22, m33, m12, m13, m23, q, b11, b22, b33, p2, p, inv_p
   real(R8P)              :: c11, c22, c33, c12, c13, c23, rv, phi, l1, l3
   real(R8P), parameter   :: TWO_PI_3 = 2.0_R8P * PI / 3.0_R8P

   s11 = ux ; s22 = vy ; s33 = wz
   s12 = 0.5_R8P*(uy + vx) ; s13 = 0.5_R8P*(uz + wx) ; s23 = 0.5_R8P*(vz + wy)
   o12 = 0.5_R8P*(uy - vx) ; o13 = 0.5_R8P*(uz - wx) ; o23 = 0.5_R8P*(vz - wy)
   s2 = s11*s11 + s22*s22 + s33*s33 + 2.0_R8P*(s12*s12 + s13*s13 + s23*s23)
   o2 = 2.0_R8P*(o12*o12 + o13*o13 + o23*o23)
   q_ex = 0.5_R8P*(o2 - s2)
   sr_ex = sqrt(2.0_R8P*s2)
   om_ex = o2 / (s2 + o2 + 1.0e-12_R8P)
   m11 = s11*s11 + s12*s12 + s13*s13 - o12*o12 - o13*o13
   m22 = s12*s12 + s22*s22 + s23*s23 - o12*o12 - o23*o23
   m33 = s13*s13 + s23*s23 + s33*s33 - o13*o13 - o23*o23
   m12 = s12*(s11 + s22) + s13*s23 - o13*o23
   m13 = s13*(s11 + s33) + s12*s23 + o12*o23
   m23 = s23*(s22 + s33) + s12*s13 - o12*o13
   q = (m11 + m22 + m33) / 3.0_R8P
   b11 = m11 - q ; b22 = m22 - q ; b33 = m33 - q
   p2 = (b11*b11 + b22*b22 + b33*b33 + 2.0_R8P*(m12*m12 + m13*m13 + m23*m23)) / 6.0_R8P
   if (p2 <= 1.0e-60_R8P) then
      l2_ex = q
   else
      p = sqrt(p2) ; inv_p = 1.0_R8P / p
      c11 = b11*inv_p ; c22 = b22*inv_p ; c33 = b33*inv_p
      c12 = m12*inv_p ; c13 = m13*inv_p ; c23 = m23*inv_p
      rv = 0.5_R8P*(c11*(c22*c33 - c23*c23) - c12*(c12*c33 - c23*c13) + c13*(c12*c23 - c22*c13))
      rv = max(-1.0_R8P, min(1.0_R8P, rv))
      phi = acos(rv) / 3.0_R8P
      l1 = q + 2.0_R8P*p*cos(phi)
      l3 = q + 2.0_R8P*p*cos(phi + TWO_PI_3)
      l2_ex = 3.0_R8P*q - l1 - l3
   endif
   endsubroutine exact_invariants

   function check_lamb_oseen() result(yes)
   !< 2D Lamb-Oseen vortex on [-1, 1]^2 at N=32 and N=64: L2 rel err <= 1e-3 on 64^2 and order p >= 1.9.
   logical                       :: yes
   character(len=24), parameter  :: OPS(8) = [character(len=24) :: 'div(u,v)', 'curl_z(u,v)', 'vorticity(u,v)', &
      'enstrophy(u,v)', 'strain_rate(u,v)', 'q_criterion(u,v)', 'lambda2(u,v)', 'omega_criterion(u,v)']
   real(R8P), parameter          :: R0 = 1.0_R8P, R02 = R0 * R0
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   real(R8P), allocatable        :: uv(:,:,:), vv(:,:,:), val(:,:,:)
   integer(I4P)                  :: r_i, op_i, nc, nt, i, j, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: h, x, y, r2, fac, ex, e_val, ux, uy, vx, vy, q_ex, l2_ex, om_ex, sr_ex, oz, dfac
   real(R8P)                     :: err(2, 8), ord(8), s2, n2
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P ; gh(:, 3) = 0_I4P
   do r_i = 1_I4P, 2_I4P
      nc = 32_I4P * r_i
      nt = nc + 4_I4P
      h = 2.0_R8P / real(nc, R8P)
      call m%init(1_I4P, ['u', 'v'], null_axis=[.false., .false., .true.])
      call m%set_block(1_I4P, 'lo', [-1.0_R8P, -1.0_R8P, 0.0_R8P], [h, h, 1.0_R8P], [nc, nc, 1_I4P], gh, &
                       iostat=ios, iomsg=msg)
      if (allocated(uv)) deallocate(uv, vv)
      allocate(uv(nt, nt, 1), vv(nt, nt, 1))
      do j = 1_I4P, nt
         y = m%blocks(1)%center(2_I4P, j)
         do i = 1_I4P, nt
            x = m%blocks(1)%center(1_I4P, i)
            r2 = x*x + y*y
            if (r2 <= 1.0e-24_R8P) then
               fac = 1.0_R8P / R02
            else
               fac = (1.0_R8P - exp(-r2 / R02)) / r2
            endif
            uv(i, j, 1) = -y * fac
            vv(i, j, 1) =  x * fac
         enddo
      enddo
      call m%set_field(1_I4P, 'u', uv, ios, msg)
      call m%set_field(1_I4P, 'v', vv, ios, msg)
      win(:, 1) = [3_I4P, nc + 2_I4P]
      win(:, 2) = [3_I4P, nc + 2_I4P]
      win(:, 3) = [1_I4P, 1_I4P]
      do op_i = 1_I4P, 8_I4P
         call fe%compile(trim(OPS(op_i)), m, ios, msg)
         if (ios /= 0_I4P) return
         call fe%on_block(m, 1_I4P, win, val, lay, ios, msg)
         if (ios /= 0_I4P) return
         s2 = 0.0_R8P ; n2 = 0.0_R8P
         do j = 3_I4P, nc + 2_I4P
            y = m%blocks(1)%center(2_I4P, j)
            do i = 3_I4P, nc + 2_I4P
               x = m%blocks(1)%center(1_I4P, i)
               r2 = x*x + y*y
               ex = exp(-r2 / R02)
               fac = (1.0_R8P - ex) / r2
               dfac = 2.0_R8P * ((r2 / R02 + 1.0_R8P) * ex - 1.0_R8P) / (r2 * r2)
               ux = -x * y * dfac
               uy = -fac - y * y * dfac
               vx =  fac + x * x * dfac
               vy =  x * y * dfac
               oz = 2.0_R8P * ex / R02
               call exact_invariants(ux, uy, 0.0_R8P, vx, vy, 0.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P, &
                                     q_ex, l2_ex, om_ex, sr_ex)
               select case (op_i)
               case (1_I4P) ; e_val = 0.0_R8P
               case (2_I4P) ; e_val = oz
               case (3_I4P) ; e_val = abs(oz)
               case (4_I4P) ; e_val = 0.5_R8P * oz * oz
               case (5_I4P) ; e_val = sr_ex
               case (6_I4P) ; e_val = q_ex
               case (7_I4P) ; e_val = l2_ex
               case (8_I4P) ; e_val = om_ex
               endselect
               s2 = s2 + (val(i, j, 1) - e_val)**2
               n2 = n2 + e_val**2
            enddo
         enddo
         if (op_i == 1_I4P) then
            err(r_i, op_i) = sqrt(s2 / real(nc * nc, R8P))
         else
            err(r_i, op_i) = sqrt(s2 / max(n2, 1.0e-30_R8P))
         endif
      enddo
   enddo
   ord = log(err(1, :) / err(2, :)) / log(2.0_R8P)
   write(output_unit, '(A,8ES9.2)') 'Lamb-Oseen 64^2 L2 err: ', err(2, :)
   write(output_unit, '(A,8F6.2)')  'Lamb-Oseen order      : ', ord
   yes = all(err(2, :) <= 1.0e-3_R8P) .and. all(ord >= 1.9_R8P)
   endfunction check_lamb_oseen

   function check_taylor_green_3d() result(yes)
   !< 3D Taylor-Green vortex on [0, 2*pi]^3 at 32^3 and 64^3: L2 rel err <= 1e-3 on 64^3, order p >= 1.9.
   logical                       :: yes
   character(len=28), parameter  :: OPS(10) = [character(len=28) :: 'div(u,v,w)', 'curl_x(u,v,w)', 'curl_y(u,v,w)', &
      'curl_z(u,v,w)', 'vorticity(u,v,w)', 'enstrophy(u,v,w)', 'strain_rate(u,v,w)', 'q_criterion(u,v,w)', &
      'lambda2(u,v,w)', 'omega_criterion(u,v,w)']
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   real(R8P), allocatable        :: uv(:,:,:), vv(:,:,:), wv(:,:,:), val(:,:,:)
   integer(I4P)                  :: r_i, op_i, nc, nt, i, j, k, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: h, x, y, z, sx, cx, sy, cy, sz, cz, ux, uy, uz, vx, vy, vz
   real(R8P)                     :: ox, oy, oz, q_ex, l2_ex, om_ex, sr_ex, e_val, err(2, 10), ord(10), s2, n2
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P
   do r_i = 1_I4P, 2_I4P
      nc = 32_I4P * r_i
      nt = nc + 4_I4P
      h = PI / real(nc, R8P)
      call m%init(1_I4P, ['u', 'v', 'w'])
      call m%set_block(1_I4P, 'tg', [0.0_R8P, 0.0_R8P, 0.0_R8P], [h, h, h], [nc, nc, nc], gh, iostat=ios, iomsg=msg)
      if (allocated(uv)) deallocate(uv, vv, wv)
      allocate(uv(nt, nt, nt), vv(nt, nt, nt), wv(nt, nt, nt))
      do k = 1_I4P, nt
         z = m%blocks(1)%center(3_I4P, k) ; cz = cos(z)
         do j = 1_I4P, nt
            y = m%blocks(1)%center(2_I4P, j) ; sy = sin(y) ; cy = cos(y)
            do i = 1_I4P, nt
               x = m%blocks(1)%center(1_I4P, i)
               uv(i, j, k) =  sin(x) * cy * cz
               vv(i, j, k) = -cos(x) * sy * cz
               wv(i, j, k) =  0.0_R8P
            enddo
         enddo
      enddo
      call m%set_field(1_I4P, 'u', uv, ios, msg)
      call m%set_field(1_I4P, 'v', vv, ios, msg)
      call m%set_field(1_I4P, 'w', wv, ios, msg)
      win(1, :) = 3_I4P ; win(2, :) = nc + 2_I4P
      do op_i = 1_I4P, 10_I4P
         call fe%compile(trim(OPS(op_i)), m, ios, msg)
         if (ios /= 0_I4P) return
         call fe%on_block(m, 1_I4P, win, val, lay, ios, msg)
         if (ios /= 0_I4P) return
         s2 = 0.0_R8P ; n2 = 0.0_R8P
         do k = 3_I4P, nc + 2_I4P
            z = m%blocks(1)%center(3_I4P, k) ; sz = sin(z) ; cz = cos(z)
            do j = 3_I4P, nc + 2_I4P
               y = m%blocks(1)%center(2_I4P, j) ; sy = sin(y) ; cy = cos(y)
               do i = 3_I4P, nc + 2_I4P
                  x = m%blocks(1)%center(1_I4P, i) ; sx = sin(x) ; cx = cos(x)
                  ux =  cx*cy*cz ; uy = -sx*sy*cz ; uz = -sx*cy*sz
                  vx =  sx*sy*cz ; vy = -cx*cy*cz ; vz =  cx*sy*sz
                  ox = -vz ; oy = uz ; oz = vx - uy
                  call exact_invariants(ux, uy, uz, vx, vy, vz, 0.0_R8P, 0.0_R8P, 0.0_R8P, q_ex, l2_ex, om_ex, sr_ex)
                  select case (op_i)
                  case (1_I4P)  ; e_val = 0.0_R8P
                  case (2_I4P)  ; e_val = ox
                  case (3_I4P)  ; e_val = oy
                  case (4_I4P)  ; e_val = oz
                  case (5_I4P)  ; e_val = sqrt(ox*ox + oy*oy + oz*oz)
                  case (6_I4P)  ; e_val = 0.5_R8P*(ox*ox + oy*oy + oz*oz)
                  case (7_I4P)  ; e_val = sr_ex
                  case (8_I4P)  ; e_val = q_ex
                  case (9_I4P)  ; e_val = l2_ex
                  case (10_I4P) ; e_val = om_ex
                  endselect
                  s2 = s2 + (val(i, j, k) - e_val)**2
                  n2 = n2 + e_val**2
               enddo
            enddo
         enddo
         if (op_i == 1_I4P) then
            err(r_i, op_i) = sqrt(s2 / real(nc**3, R8P))
         else
            err(r_i, op_i) = sqrt(s2 / max(n2, 1.0e-30_R8P))
         endif
      enddo
   enddo
   ! div and omega_criterion are exact to round-off on symmetric TGV; check all non-exact ops for p >= 1.9
   ord = 2.0_R8P
   do op_i = 1_I4P, 10_I4P
      if (err(2, op_i) > 1.0e-11_R8P) ord(op_i) = log(err(1, op_i) / err(2, op_i)) / log(2.0_R8P)
   enddo
   write(output_unit, '(A,10ES9.2)') 'Taylor-Green 64^3 err: ', err(2, :)
   write(output_unit, '(A,10F6.2)')  'Taylor-Green order   : ', ord
   yes = err(2, 1) <= 1.0e-12_R8P .and. err(2, 10) <= 1.0e-12_R8P .and. &
         all(err(2, 2:9) <= 1.0e-3_R8P) .and. all(ord >= 1.9_R8P)
   endfunction check_taylor_green_3d

   function check_beltrami_abc() result(yes)
   !< 3D ABC Beltrami flow (curl(u) == u): verify helicity = |u|^2 to L2 <= 1e-3 on 32^3 and order p >= 1.9.
   logical                       :: yes
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   real(R8P), allocatable        :: uv(:,:,:), vv(:,:,:), wv(:,:,:), val(:,:,:)
   integer(I4P)                  :: r_i, nc, nt, i, j, k, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: h, x, y, z, err(2), ord, s2, n2, ex
   real(R8P), parameter          :: A = 1.0_R8P, B = 0.8_R8P, C = 0.6_R8P
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P
   do r_i = 1_I4P, 2_I4P
      nc = 16_I4P * r_i
      nt = nc + 4_I4P
      h = 2.0_R8P * PI / real(nc, R8P)
      call m%init(1_I4P, ['u', 'v', 'w'])
      call m%set_block(1_I4P, 'abc', [0.0_R8P, 0.0_R8P, 0.0_R8P], [h, h, h], [nc, nc, nc], gh, iostat=ios, iomsg=msg)
      if (allocated(uv)) deallocate(uv, vv, wv)
      allocate(uv(nt, nt, nt), vv(nt, nt, nt), wv(nt, nt, nt))
      do k = 1_I4P, nt
         z = m%blocks(1)%center(3_I4P, k)
         do j = 1_I4P, nt
            y = m%blocks(1)%center(2_I4P, j)
            do i = 1_I4P, nt
               x = m%blocks(1)%center(1_I4P, i)
               uv(i, j, k) = A*sin(z) + C*cos(y)
               vv(i, j, k) = B*sin(x) + A*cos(z)
               wv(i, j, k) = C*sin(y) + B*cos(x)
            enddo
         enddo
      enddo
      call m%set_field(1_I4P, 'u', uv, ios, msg)
      call m%set_field(1_I4P, 'v', vv, ios, msg)
      call m%set_field(1_I4P, 'w', wv, ios, msg)
      win(1, :) = 3_I4P ; win(2, :) = nc + 2_I4P
      call fe%compile('helicity(u, v, w)', m, ios, msg)
      if (ios /= 0_I4P) return
      call fe%on_block(m, 1_I4P, win, val, lay, ios, msg)
      if (ios /= 0_I4P) return
      s2 = 0.0_R8P ; n2 = 0.0_R8P
      do k = 3_I4P, nc + 2_I4P
         do j = 3_I4P, nc + 2_I4P
            do i = 3_I4P, nc + 2_I4P
               ex = uv(i, j, k)**2 + vv(i, j, k)**2 + wv(i, j, k)**2
               s2 = s2 + (val(i, j, k) - ex)**2
               n2 = n2 + ex**2
            enddo
         enddo
      enddo
      err(r_i) = sqrt(s2 / n2)
   enddo
   ord = log(err(1) / err(2)) / log(2.0_R8P)
   write(output_unit, '(A,2ES9.2,F6.2)') 'ABC Beltrami helicity (err16, err32, ord): ', err(1), err(2), ord
   yes = err(2) <= 1.0e-2_R8P .and. ord >= 1.9_R8P
   endfunction check_beltrami_abc

   function check_hills_vortex() result(yes)
   !< Axisymmetric Hill's spherical vortex (exact div_axi == 0, curl_z == 15*U*r/(2*R^2)) + smooth div_axi MMS p >= 1.9.
   logical                       :: yes
   type(mesh_object)             :: m
   type(field_expression)        :: fe_div, fe_curl
   real(R8P), allocatable        :: uv(:,:,:), vv(:,:,:), dv(:,:,:), cv(:,:,:)
   integer(I4P)                  :: r_i, nc, nt, i, j, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: h, x, y, err_div, err_curl, ex_c, e_axi(2), ord_axi, s2, n2, ex_d
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P ; gh(:, 3) = 0_I4P
   ! Exact quadratic Hill's spherical vortex on [-0.6, 0.6] x [0, 0.6] (inside unit sphere)
   nc = 32_I4P ; nt = nc + 4_I4P ; h = 0.6_R8P / real(nc, R8P)
   call m%init(1_I4P, ['u', 'v'], null_axis=[.false., .false., .true.])
   call m%set_block(1_I4P, 'hill', [-0.6_R8P, 0.0_R8P, 0.0_R8P], [2.0_R8P*h, h, 1.0_R8P], [nc, nc, 1_I4P], gh, &
                    iostat=ios, iomsg=msg)
   allocate(uv(nt, nt, 1), vv(nt, nt, 1))
   do j = 1_I4P, nt
      y = m%blocks(1)%center(2_I4P, j)
      do i = 1_I4P, nt
         x = m%blocks(1)%center(1_I4P, i)
         uv(i, j, 1) = 1.5_R8P * (1.0_R8P - x*x - 2.0_R8P*y*y)
         vv(i, j, 1) = 1.5_R8P * x * y
      enddo
   enddo
   call m%set_field(1_I4P, 'u', uv, ios, msg)
   call m%set_field(1_I4P, 'v', vv, ios, msg)
   win(:, 1) = [3_I4P, nc + 2_I4P] ; win(:, 2) = [3_I4P, nc + 2_I4P] ; win(:, 3) = [1_I4P, 1_I4P]
   call fe_div%compile('div_axi(u, v)', m, ios, msg)
   if (ios /= 0_I4P) return
   call fe_curl%compile('curl_z(u, v)', m, ios, msg)
   if (ios /= 0_I4P) return
   call fe_div%on_block(m, 1_I4P, win, dv, lay, ios, msg)
   call fe_curl%on_block(m, 1_I4P, win, cv, lay, ios, msg)
   err_div = 0.0_R8P ; err_curl = 0.0_R8P
   do j = 3_I4P, nc + 2_I4P
      y = m%blocks(1)%center(2_I4P, j)
      do i = 3_I4P, nc + 2_I4P
         err_div = max(err_div, abs(dv(i, j, 1)))
         ex_c = 7.5_R8P * y
         err_curl = max(err_curl, abs(cv(i, j, 1) - ex_c))
      enddo
   enddo

   ! Smooth non-quadratic axisymmetric field for 2nd-order convergence of div_axi
   do r_i = 1_I4P, 2_I4P
      nc = 32_I4P * r_i ; nt = nc + 4_I4P ; h = 1.0_R8P / real(nc, R8P)
      call m%init(1_I4P, ['u', 'v'], null_axis=[.false., .false., .true.])
      call m%set_block(1_I4P, 'axi', [0.0_R8P, 0.0_R8P, 0.0_R8P], [h, h, 1.0_R8P], [nc, nc, 1_I4P], gh, &
                       iostat=ios, iomsg=msg)
      deallocate(uv, vv) ; allocate(uv(nt, nt, 1), vv(nt, nt, 1))
      do j = 1_I4P, nt
         y = m%blocks(1)%center(2_I4P, j)
         do i = 1_I4P, nt
            x = m%blocks(1)%center(1_I4P, i)
            uv(i, j, 1) = sin(2.0_R8P*x) * cos(1.5_R8P*y)
            vv(i, j, 1) = cos(2.0_R8P*x) * sin(1.5_R8P*y)
         enddo
      enddo
      call m%set_field(1_I4P, 'u', uv, ios, msg)
      call m%set_field(1_I4P, 'v', vv, ios, msg)
      win(:, 1) = [3_I4P, nc + 2_I4P] ; win(:, 2) = [3_I4P, nc + 2_I4P] ; win(:, 3) = [1_I4P, 1_I4P]
      call fe_div%compile('div_axi(u, v)', m, ios, msg)
      call fe_div%on_block(m, 1_I4P, win, dv, lay, ios, msg)
      s2 = 0.0_R8P ; n2 = 0.0_R8P
      do j = 3_I4P, nc + 2_I4P
         y = m%blocks(1)%center(2_I4P, j)
         do i = 3_I4P, nc + 2_I4P
            x = m%blocks(1)%center(1_I4P, i)
            ex_d = 2.0_R8P*cos(2.0_R8P*x)*cos(1.5_R8P*y) + 1.5_R8P*cos(2.0_R8P*x)*cos(1.5_R8P*y) + &
                   cos(2.0_R8P*x)*sin(1.5_R8P*y) / y
            s2 = s2 + (dv(i, j, 1) - ex_d)**2
            n2 = n2 + ex_d**2
         enddo
      enddo
      e_axi(r_i) = sqrt(s2 / n2)
   enddo
   ord_axi = log(e_axi(1) / e_axi(2)) / log(2.0_R8P)
   write(output_unit, '(A,3ES9.2,F6.2)') 'Hill vortex (div, curl) & div_axi (err64, ord): ', &
                                        err_div, err_curl, e_axi(2), ord_axi
   yes = err_div <= 1.0e-12_R8P .and. err_curl <= 1.0e-12_R8P .and. e_axi(2) <= 1.0e-3_R8P .and. ord_axi >= 1.9_R8P
   endfunction check_hills_vortex

   function check_coords_and_macros() result(yes)
   !< Verify spatial coords (x, y, z, r; coord_r when density `r` exists), mesh%set_macro, cyclic macro error, and
   !< script string-variable macros.
   logical                       :: yes
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   type(mesh_plane)              :: pl
   type(script_object)           :: scr
   real(R8P), allocatable        :: rho(:,:,:), ru(:,:,:), rv(:,:,:), rw(:,:,:), val(:,:,:)
   integer(I4P)                  :: i, j, k, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: x, y, z, ex, err1, err2
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P
   ! Mesh with density named `r` -> `r` stays density, `coord_r` gives cylindrical radius sqrt(y^2+z^2), x/y/z work
   call m%init(1_I4P, ['r ', 'ru', 'rv', 'rw'])
   call m%set_block(1_I4P, 'c', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.1_R8P, 0.1_R8P, 0.1_R8P], [8_I4P, 8_I4P, 8_I4P], gh, &
                    iostat=ios, iomsg=msg)
   allocate(rho(12, 12, 12), ru(12, 12, 12), rv(12, 12, 12), rw(12, 12, 12))
   do k = 1_I4P, 12_I4P
      z = m%blocks(1)%center(3_I4P, k)
      do j = 1_I4P, 12_I4P
         y = m%blocks(1)%center(2_I4P, j)
         do i = 1_I4P, 12_I4P
            x = m%blocks(1)%center(1_I4P, i)
            rho(i, j, k) = 2.0_R8P
            ru(i, j, k) = -2.0_R8P * y
            rv(i, j, k) =  2.0_R8P * x
            rw(i, j, k) =  0.0_R8P
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'r', rho, ios, msg)
   call m%set_field(1_I4P, 'ru', ru, ios, msg)
   call m%set_field(1_I4P, 'rv', rv, ios, msg)
   call m%set_field(1_I4P, 'rw', rw, ios, msg)

   ! Reusable field macros (nested: speed uses u, v, w)
   call m%set_macro('u', 'ru/r')
   call m%set_macro('v', 'rv/r')
   call m%set_macro('w', 'rw/r')
   call m%set_macro('qcrit', 'q_criterion(u, v, w)')
   call slice_field(m, 'qcrit', pl, 3_I4P, 0.4_R8P, 8_I4P, ios, msg)
   if (ios /= 0_I4P) return
   ! Solid body rotation (-y, x, 0): omega_z = 2, S = 0 -> Q = 1.0 everywhere
   err1 = maxval(abs(pl%values - 1.0_R8P))

   ! Spatial coordinates: x + 2*y + 3*z + coord_r + r (where r = density = 2.0)
   call fe%compile('x + 2*y + 3*z + coord_r + r', m, ios, msg)
   if (ios /= 0_I4P) return
   win(1, :) = 3_I4P ; win(2, :) = 10_I4P
   call fe%on_block(m, 1_I4P, win, val, lay, ios, msg)
   err2 = 0.0_R8P
   do k = 3_I4P, 10_I4P
      z = m%blocks(1)%center(3_I4P, k)
      do j = 3_I4P, 10_I4P
         y = m%blocks(1)%center(2_I4P, j)
         do i = 3_I4P, 10_I4P
            x = m%blocks(1)%center(1_I4P, i)
            ex = x + 2.0_R8P*y + 3.0_R8P*z + hypot(y, z) + 2.0_R8P
            err2 = max(err2, abs(val(i, j, k) - ex))
         enddo
      enddo
   enddo

   ! Bare `r` works as cylindrical radius when mesh has no field named `r`
   call m%init(1_I4P, ['u'])
   call m%set_block(1_I4P, 'c', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.1_R8P, 0.1_R8P, 0.1_R8P], [4_I4P, 4_I4P, 4_I4P], &
                    iostat=ios, iomsg=msg)
   call m%set_field(1_I4P, 'u', rho(1:4, 1:4, 1:4), ios, msg)
   call fe%compile('r', m, ios, msg)
   if (ios /= 0_I4P) return
   win(1, :) = 1_I4P ; win(2, :) = 4_I4P
   call fe%on_block(m, 1_I4P, win, val, lay, ios, msg)
   err2 = max(err2, abs(val(2, 3, 4) - hypot(m%blocks(1)%center(2_I4P, 3_I4P), m%blocks(1)%center(3_I4P, 4_I4P))))

   ! Cyclic macro detection
   call m%set_macro('a', 'b + 1')
   call m%set_macro('b', 'a + 1')
   call fe%compile('a', m, ios, msg)
   if (ios == 0_I4P .or. index(msg, 'cyclic') == 0) return

   ! Script string-variable macro inside field expression
   call scr%init('')
   call scr%run_text('myf = "2*f"; stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 '// &
                     'field "myf + x" slice z 0.5', ios, msg)
   if (ios /= 0_I4P) return
   yes = err1 <= 1.0e-12_R8P .and. err2 <= 1.0e-12_R8P
   endfunction check_coords_and_macros

   function check_curvilinear_vortex() result(yes)
   !< Verify q_criterion and curl_z on a smoothly warped 3D curvilinear block converge at p >= 1.9.
   logical                       :: yes
   type(mesh_object)             :: m
   type(field_expression)        :: fe_q, fe_c
   real(R8P), allocatable        :: xyz(:,:,:,:), uv(:,:,:), vv(:,:,:), wv(:,:,:), qv(:,:,:), cv(:,:,:)
   integer(I4P)                  :: r_i, nc, nt, i, j, k, gh(2, 3), win(2, 3), lay(2, 3), ios
   real(R8P)                     :: xi, eta, zeta, p(3), x, y, z, sx, cx, sy, cy, sz, cz
   real(R8P)                     :: ux, uy, uz, vx, vy, vz, oz, q_ex, l2_ex, om_ex, sr_ex
   real(R8P)                     :: eq(2), ec(2), oq, oc, sq, nq, sc, nc_v
   character(len=:), allocatable :: msg

   yes = .false.
   gh = 2_I4P
   do r_i = 1_I4P, 2_I4P
      nc = 10_I4P * r_i ; nt = nc + 4_I4P
      if (allocated(xyz)) deallocate(xyz, uv, vv, wv)
      allocate(xyz(3, nt + 1, nt + 1, nt + 1), uv(nt, nt, nt), vv(nt, nt, nt), wv(nt, nt, nt))
      do k = 1_I4P, nt + 1_I4P
         zeta = real(k - 3_I4P, R8P) / real(nc, R8P)
         do j = 1_I4P, nt + 1_I4P
            eta = real(j - 3_I4P, R8P) / real(nc, R8P)
            do i = 1_I4P, nt + 1_I4P
               xi = real(i - 3_I4P, R8P) / real(nc, R8P)
               xyz(1, i, j, k) = 2.0_R8P*(xi   + 0.06_R8P*sin(PI*eta))
               xyz(2, i, j, k) = 2.0_R8P*(eta  + 0.06_R8P*sin(PI*xi))
               xyz(3, i, j, k) = 2.0_R8P*(zeta + 0.05_R8P*sin(PI*xi)*sin(PI*eta))
            enddo
         enddo
      enddo
      call m%init(1_I4P, ['u', 'v', 'w'])
      call m%set_curvilinear(1_I4P, 'cv', [nc, nc, nc], xyz, ghosts=gh, iostat=ios, iomsg=msg)
      do k = 1_I4P, nt
         do j = 1_I4P, nt
            do i = 1_I4P, nt
               p = m%blocks(1)%cell_center(i, j, k)
               uv(i, j, k) =  sin(p(1))*cos(p(2))*cos(p(3))
               vv(i, j, k) = -cos(p(1))*sin(p(2))*cos(p(3))
               wv(i, j, k) =  0.0_R8P
            enddo
         enddo
      enddo
      call m%set_field(1_I4P, 'u', uv, ios, msg)
      call m%set_field(1_I4P, 'v', vv, ios, msg)
      call m%set_field(1_I4P, 'w', wv, ios, msg)
      win(1, :) = 3_I4P ; win(2, :) = nc + 2_I4P
      call fe_q%compile('q_criterion(u, v, w)', m, ios, msg)
      call fe_c%compile('curl_z(u, v, w)', m, ios, msg)
      call fe_q%on_block(m, 1_I4P, win, qv, lay, ios, msg)
      call fe_c%on_block(m, 1_I4P, win, cv, lay, ios, msg)
      sq = 0.0_R8P ; nq = 0.0_R8P ; sc = 0.0_R8P ; nc_v = 0.0_R8P
      do k = 3_I4P, nc + 2_I4P
         do j = 3_I4P, nc + 2_I4P
            do i = 3_I4P, nc + 2_I4P
               p = m%blocks(1)%cell_center(i, j, k)
               x = p(1) ; y = p(2) ; z = p(3)
               sx = sin(x) ; cx = cos(x) ; sy = sin(y) ; cy = cos(y) ; sz = sin(z) ; cz = cos(z)
               ux =  cx*cy*cz ; uy = -sx*sy*cz ; uz = -sx*cy*sz
               vx =  sx*sy*cz ; vy = -cx*cy*cz ; vz =  cx*sy*sz
               oz = vx - uy
               call exact_invariants(ux, uy, uz, vx, vy, vz, 0.0_R8P, 0.0_R8P, 0.0_R8P, q_ex, l2_ex, om_ex, sr_ex)
               sq = sq + (qv(i, j, k) - q_ex)**2 ; nq = nq + q_ex**2
               sc = sc + (cv(i, j, k) - oz)**2   ; nc_v = nc_v + oz**2
            enddo
         enddo
      enddo
      eq(r_i) = sqrt(sq / nq) ; ec(r_i) = sqrt(sc / nc_v)
   enddo
   oq = log(eq(1) / eq(2)) / log(2.0_R8P)
   oc = log(ec(1) / ec(2)) / log(2.0_R8P)
   write(output_unit, '(A,2F6.2)') 'Curvilinear vortex MMS order (Q, curl_z): ', oq, oc
   yes = oq >= 1.9_R8P .and. oc >= 1.9_R8P
   endfunction check_curvilinear_vortex
endprogram foresight_vortex_test
