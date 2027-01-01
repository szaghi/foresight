!< foresight_glyphs, 3D vector glyph geometry generators (arrows, cones, spheres) for headless 3D CFD rendering.
module foresight_glyphs
!< foresight_glyphs, 3D vector glyph geometry generators (arrows, cones, spheres) for headless 3D CFD rendering.
!<
!< Builds indexed `isosurface_object` triangle meshes (positions, smooth unit outward normals, per-vertex scalars) for
!< 3D vector glyphs (`'arrow'`, `'cone'`, `'sphere'`) from explicit `(pts, vecs)` arrays or stride-sampled
!< `mesh_object` velocity/vector expressions. Compatible with `scene3d_object` lighting, SSAO, shadows, clip planes,
!< surface edges, and WebGL HTML3D export.
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : field_expression
use penf, only : I4P, R8P

implicit none
private
public :: glyphs_to_mesh
public :: mesh_sample_glyphs

real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)

contains
   subroutine glyphs_to_mesh(pts, vecs, iso, kind, scale, radius, scalars, n_sides, min_mag)
   !< Sweep 3D vector points `(pts, vecs)` into an indexed `isosurface_object` of arrows, cones, or spheres.
   real(R8P),               intent(in)           :: pts(:,:)   !< Anchor coordinates `(3, n)`.
   real(R8P),               intent(in)           :: vecs(:,:)  !< Vector components `(3, n)`.
   type(isosurface_object), intent(out)          :: iso        !< Output indexed triangle mesh with normals & scalars.
   character(len=*),        intent(in), optional :: kind       !< `'arrow'` (default), `'cone'`, or `'sphere'`.
   real(R8P),               intent(in), optional :: scale      !< Length scale multiplier (`<=0`: auto from bbox/max|v|).
   real(R8P),               intent(in), optional :: radius     !< Shaft/base radius ratio to length (default `0.075`).
   real(R8P),               intent(in), optional :: scalars(:) !< Optional per-glyph scalar `(n)` (default: `|vecs|`).
   integer(I4P),            intent(in), optional :: n_sides    !< Circumferential facet count (`>= 4`, default `8`).
   real(R8P),               intent(in), optional :: min_mag    !< Skip vectors with `|v| < min_mag` (default `1e-12`).
   integer(I4P)                                  :: n, ns, i, n_keep, v_per, t_per, iv, it, k, k1
   integer(I4P)                                  :: b0, b1, b2, b3, tip_i, lat, nlat, r0, r1
   character(len=16)                             :: gkind
   real(R8P)                                     :: sc, rad_f, mmag, vmax, plo(3), phi(3), diag
   real(R8P)                                     :: mag, glen, dir(3), u(3), v(3), p0(3), p_neck(3), p_tip(3)
   real(R8P)                                     :: r_shaft, r_head, ang, ca, sa, nr(3), nh(3), sv
   real(R8P)                                     :: th, ct, st, ph, rad_s
   logical                                       :: has_sc

   call iso%free()
   n = min(size(pts, 2, kind=I4P), size(vecs, 2, kind=I4P))
   if (n < 1_I4P) return

   gkind = 'arrow'
   if (present(kind)) then
      if (len_trim(kind) > 0) gkind = adjustl(kind)
   endif
   ns = 8_I4P
   if (present(n_sides)) ns = max(n_sides, 4_I4P)
   rad_f = 0.075_R8P
   if (present(radius)) rad_f = max(radius, 0.01_R8P)
   mmag = 1.0e-12_R8P
   if (present(min_mag)) mmag = max(min_mag, 0.0_R8P)
   has_sc = .false.
   if (present(scalars)) has_sc = (size(scalars, kind=I4P) >= n)

   ! Auto-scale if scale <= 0
   vmax = 0.0_R8P
   plo = huge(1.0_R8P) ; phi = -huge(1.0_R8P)
   n_keep = 0_I4P
   do i = 1_I4P, n
      mag = sqrt(vecs(1, i)**2 + vecs(2, i)**2 + vecs(3, i)**2)
      vmax = max(vmax, mag)
      plo = min(plo, pts(:, i))
      phi = max(phi, pts(:, i))
      if (trim(gkind) == 'sphere' .or. mag >= mmag) n_keep = n_keep + 1_I4P
   enddo
   if (n_keep < 1_I4P) return

   diag = sqrt(sum((phi - plo)**2))
   if (diag <= 1.0e-12_R8P) diag = 1.0_R8P
   if (present(scale)) then
      if (scale > 0.0_R8P) then
         sc = scale
      else
         sc = 0.08_R8P * diag / max(vmax, 1.0e-12_R8P)
      endif
   else
      sc = 0.08_R8P * diag / max(vmax, 1.0e-12_R8P)
   endif

   nlat = max(ns / 2_I4P, 4_I4P)
   select case (trim(gkind))
   case ('cone')
      v_per = ns + 2_I4P           ! base center + base ring + apex
      t_per = 2_I4P * ns           ! base cap + cone sides
   case ('sphere')
      v_per = 2_I4P + (nlat - 1_I4P) * ns
      t_per = 2_I4P * ns + 2_I4P * (nlat - 2_I4P) * ns
   case default ! 'arrow'
      ! base center (1) + shaft bottom ring (ns) + shaft top ring (ns) + head base ring (ns) + tip (1)
      v_per = 3_I4P * ns + 2_I4P
      t_per = 5_I4P * ns           ! base cap (ns) + shaft quads (2*ns) + collar ring (ns) + head cone (ns)
   endselect

   iso%n_vertices  = n_keep * v_per
   iso%n_triangles = n_keep * t_per
   allocate(iso%vertices(3, iso%n_vertices), iso%normals(3, iso%n_vertices), &
            iso%triangles(3, iso%n_triangles), iso%scalars(iso%n_vertices))
   iso%scalar_name = 'magnitude'

   iv = 0_I4P ; it = 0_I4P
   do i = 1_I4P, n
      mag = sqrt(vecs(1, i)**2 + vecs(2, i)**2 + vecs(3, i)**2)
      if (trim(gkind) /= 'sphere' .and. mag < mmag) cycle
      sv = mag
      if (has_sc) sv = scalars(i)
      p0 = pts(:, i)

      if (trim(gkind) == 'sphere') then
         rad_s = max(0.5_R8P * sc * merge(mag, 1.0_R8P, mag >= mmag), 1.0e-6_R8P)
         b0 = iv + 1_I4P
         iv = iv + 1_I4P
         iso%vertices(:, iv) = p0 + [0.0_R8P, 0.0_R8P, -rad_s]
         iso%normals(:, iv)  = [0.0_R8P, 0.0_R8P, -1.0_R8P]
         iso%scalars(iv)     = sv
         do lat = 1_I4P, nlat - 1_I4P
            th = PI_R8 * real(lat, R8P) / real(nlat, R8P)
            ct = -cos(th) ; st = sin(th)
            do k = 0_I4P, ns - 1_I4P
               ph = 2.0_R8P * PI_R8 * real(k, R8P) / real(ns, R8P)
               nr = [st * cos(ph), st * sin(ph), ct]
               iv = iv + 1_I4P
               iso%vertices(:, iv) = p0 + rad_s * nr
               iso%normals(:, iv)  = nr
               iso%scalars(iv)     = sv
            enddo
         enddo
         iv = iv + 1_I4P
         tip_i = iv
         iso%vertices(:, iv) = p0 + [0.0_R8P, 0.0_R8P, rad_s]
         iso%normals(:, iv)  = [0.0_R8P, 0.0_R8P, 1.0_R8P]
         iso%scalars(iv)     = sv

         do k = 0_I4P, ns - 1_I4P
            k1 = mod(k + 1_I4P, ns)
            it = it + 1_I4P ; iso%triangles(:, it) = [b0, b0 + 1_I4P + k1, b0 + 1_I4P + k]
         enddo
         do lat = 1_I4P, nlat - 2_I4P
            r0 = b0 + 1_I4P + (lat - 1_I4P) * ns
            r1 = b0 + 1_I4P + lat * ns
            do k = 0_I4P, ns - 1_I4P
               k1 = mod(k + 1_I4P, ns)
               it = it + 1_I4P ; iso%triangles(:, it) = [r0 + k, r0 + k1, r1 + k1]
               it = it + 1_I4P ; iso%triangles(:, it) = [r0 + k, r1 + k1, r1 + k]
            enddo
         enddo
         r0 = b0 + 1_I4P + (nlat - 2_I4P) * ns
         do k = 0_I4P, ns - 1_I4P
            k1 = mod(k + 1_I4P, ns)
            it = it + 1_I4P ; iso%triangles(:, it) = [r0 + k, r0 + k1, tip_i]
         enddo
         cycle
      endif

      dir = vecs(:, i) / mag
      call ortho_frame(dir, u, v)
      glen = sc * mag
      p_tip = p0 + glen * dir

      if (trim(gkind) == 'cone') then
         r_head = 2.2_R8P * rad_f * glen
         b0 = iv + 1_I4P
         iv = iv + 1_I4P
         iso%vertices(:, iv) = p0
         iso%normals(:, iv)  = -dir
         iso%scalars(iv)     = sv
         b1 = iv + 1_I4P
         do k = 0_I4P, ns - 1_I4P
            ang = 2.0_R8P * PI_R8 * real(k, R8P) / real(ns, R8P)
            ca = cos(ang) ; sa = sin(ang)
            nr = ca * u + sa * v
            nh = nr + (r_head / max(glen, 1.0e-30_R8P)) * dir
            nh = nh / max(sqrt(sum(nh * nh)), 1.0e-30_R8P)
            iv = iv + 1_I4P
            iso%vertices(:, iv) = p0 + r_head * nr
            iso%normals(:, iv)  = nh
            iso%scalars(iv)     = sv
         enddo
         iv = iv + 1_I4P
         tip_i = iv
         iso%vertices(:, iv) = p_tip
         iso%normals(:, iv)  = dir
         iso%scalars(iv)     = sv
         do k = 0_I4P, ns - 1_I4P
            k1 = mod(k + 1_I4P, ns)
            it = it + 1_I4P ; iso%triangles(:, it) = [b0, b1 + k1, b1 + k]
            it = it + 1_I4P ; iso%triangles(:, it) = [b1 + k, b1 + k1, tip_i]
         enddo
      else ! 'arrow'
         r_shaft = rad_f * glen
         r_head  = 2.35_R8P * r_shaft
         p_neck  = p0 + 0.68_R8P * glen * dir

         b0 = iv + 1_I4P
         iv = iv + 1_I4P
         iso%vertices(:, iv) = p0
         iso%normals(:, iv)  = -dir
         iso%scalars(iv)     = sv

         b1 = iv + 1_I4P
         do k = 0_I4P, ns - 1_I4P
            ang = 2.0_R8P * PI_R8 * real(k, R8P) / real(ns, R8P)
            nr = cos(ang) * u + sin(ang) * v
            iv = iv + 1_I4P
            iso%vertices(:, iv) = p0 + r_shaft * nr
            iso%normals(:, iv)  = nr
            iso%scalars(iv)     = sv
         enddo

         b2 = iv + 1_I4P
         do k = 0_I4P, ns - 1_I4P
            ang = 2.0_R8P * PI_R8 * real(k, R8P) / real(ns, R8P)
            nr = cos(ang) * u + sin(ang) * v
            iv = iv + 1_I4P
            iso%vertices(:, iv) = p_neck + r_shaft * nr
            iso%normals(:, iv)  = nr
            iso%scalars(iv)     = sv
         enddo

         b3 = iv + 1_I4P
         do k = 0_I4P, ns - 1_I4P
            ang = 2.0_R8P * PI_R8 * real(k, R8P) / real(ns, R8P)
            nr = cos(ang) * u + sin(ang) * v
            nh = nr + (r_head / max(0.32_R8P * glen, 1.0e-30_R8P)) * dir
            nh = nh / max(sqrt(sum(nh * nh)), 1.0e-30_R8P)
            iv = iv + 1_I4P
            iso%vertices(:, iv) = p_neck + r_head * nr
            iso%normals(:, iv)  = nh
            iso%scalars(iv)     = sv
         enddo

         iv = iv + 1_I4P
         tip_i = iv
         iso%vertices(:, iv) = p_tip
         iso%normals(:, iv)  = dir
         iso%scalars(iv)     = sv

         do k = 0_I4P, ns - 1_I4P
            k1 = mod(k + 1_I4P, ns)
            ! Base cap
            it = it + 1_I4P ; iso%triangles(:, it) = [b0, b1 + k1, b1 + k]
            ! Shaft cylinder
            it = it + 1_I4P ; iso%triangles(:, it) = [b1 + k, b1 + k1, b2 + k1]
            it = it + 1_I4P ; iso%triangles(:, it) = [b1 + k, b2 + k1, b2 + k]
            ! Collar annulus (simplified single triangle strip per facet)
            it = it + 1_I4P ; iso%triangles(:, it) = [b2 + k, b3 + k1, b3 + k]
            ! Head cone
            it = it + 1_I4P ; iso%triangles(:, it) = [b3 + k, b3 + k1, tip_i]
         enddo
      endif
   enddo
   endsubroutine glyphs_to_mesh

   subroutine mesh_sample_glyphs(mesh, u_expr, v_expr, w_expr, stride, pts, vecs, iostat, iomsg, color_expr, scalars)
   !< Stride-sample 3D vector expressions `(u_expr, v_expr, w_expr)` across all blocks of `mesh`.
   type(mesh_object),             intent(in)            :: mesh
   character(len=*),              intent(in)            :: u_expr, v_expr, w_expr
   integer(I4P),                  intent(in)            :: stride
   real(R8P),        allocatable, intent(out)           :: pts(:,:), vecs(:,:)
   integer(I4P),                  intent(out)           :: iostat
   character(len=:), allocatable, intent(out)           :: iomsg
   character(len=*),              intent(in),  optional :: color_expr
   real(R8P),        allocatable, intent(out), optional :: scalars(:)
   type(field_expression)                               :: eu, ev, ew, ec
   real(R8P), allocatable                               :: bu(:,:,:), bv(:,:,:), bw(:,:,:), bc(:,:,:)
   integer(I4P)                                         :: nb, b, st, i, j, k, c(3), g1(3), win(2, 3), v_lo(3), layers(2, 3)
   integer(I4P)                                         :: ntot, idx
   logical                                              :: has_c

   iostat = 0_I4P ; iomsg = ''
   st = max(stride, 1_I4P)
   call eu%compile(u_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call ev%compile(v_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call ew%compile(w_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   has_c = .false.
   if (present(color_expr) .and. present(scalars)) then
      if (len_trim(color_expr) > 0) then
         call ec%compile(color_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
         has_c = .true.
      endif
   endif

   nb = 0_I4P
   if (allocated(mesh%blocks)) nb = size(mesh%blocks, kind=I4P)
   ntot = 0_I4P
   do b = 1_I4P, nb
      c = mesh%blocks(b)%cells
      if (any(c < 1_I4P)) cycle
      ntot = ntot + ((c(1) - 1_I4P) / st + 1_I4P) * ((c(2) - 1_I4P) / st + 1_I4P) * ((c(3) - 1_I4P) / st + 1_I4P)
   enddo
   allocate(pts(3, max(ntot, 1_I4P)), vecs(3, max(ntot, 1_I4P)))
   if (present(scalars)) allocate(scalars(max(ntot, 1_I4P)))
   if (ntot < 1_I4P) return

   idx = 0_I4P
   do b = 1_I4P, nb
      c = mesh%blocks(b)%cells
      g1 = mesh%blocks(b)%ghosts(1, :)
      if (any(c < 1_I4P)) cycle
      win(1, :) = g1 + 1_I4P ; win(2, :) = g1 + c
      call eu%on_block_window(mesh, b, win, bu, v_lo, layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call ev%on_block_window(mesh, b, win, bv, v_lo, layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call ew%on_block_window(mesh, b, win, bw, v_lo, layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      if (has_c) then
         call ec%on_block_window(mesh, b, win, bc, v_lo, layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      endif
      do k = 1_I4P, c(3), st
         do j = 1_I4P, c(2), st
            do i = 1_I4P, c(1), st
               idx = idx + 1_I4P
               pts(1, idx) = mesh%blocks(b)%lo(1) + (real(i, R8P) - 0.5_R8P) * mesh%blocks(b)%spacing(1)
               pts(2, idx) = mesh%blocks(b)%lo(2) + (real(j, R8P) - 0.5_R8P) * mesh%blocks(b)%spacing(2)
               pts(3, idx) = mesh%blocks(b)%lo(3) + (real(k, R8P) - 0.5_R8P) * mesh%blocks(b)%spacing(3)
               vecs(1, idx) = bu(i, j, k)
               vecs(2, idx) = bv(i, j, k)
               vecs(3, idx) = bw(i, j, k)
               if (has_c) then
                  scalars(idx) = bc(i, j, k)
               elseif (present(scalars)) then
                  scalars(idx) = sqrt(vecs(1, idx)**2 + vecs(2, idx)**2 + vecs(3, idx)**2)
               endif
            enddo
         enddo
      enddo
   enddo
   endsubroutine mesh_sample_glyphs

   pure subroutine ortho_frame(d, u, v)
   !< Construct an orthonormal basis `(u, v)` perpendicular to unit vector `d`.
   real(R8P), intent(in)  :: d(3)
   real(R8P), intent(out) :: u(3), v(3)
   real(R8P)              :: ref(3), nrm

   if (abs(d(3)) < 0.9_R8P) then
      ref = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   else
      ref = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   endif
   u = [d(2)*ref(3) - d(3)*ref(2), d(3)*ref(1) - d(1)*ref(3), d(1)*ref(2) - d(2)*ref(1)]
   nrm = sqrt(sum(u * u))
   u = u / max(nrm, 1.0e-30_R8P)
   v = [d(2)*u(3) - d(3)*u(2), d(3)*u(1) - d(1)*u(3), d(1)*u(2) - d(2)*u(1)]
   endsubroutine ortho_frame
endmodule foresight_glyphs
