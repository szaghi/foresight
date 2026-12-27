t = 0_I4P
do ip = 1, NPH
   ph0 = 2.0_R8P * PI * real(ip - 1, R8P) / real(NPH, R8P)
   ph1 = 2.0_R8P * PI * real(ip, R8P) / real(NPH, R8P)
   t = t + 1 ; v(:, 1, t) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
               v(:, 2, t) = [LC, R * cos(ph0), R * sin(ph0)]
               v(:, 3, t) = [LC, R * cos(ph1), R * sin(ph1)]
   t = t + 1 ; v(:, 1, t) = [LC, R * cos(ph0), R * sin(ph0)]
               v(:, 2, t) = [XE, R * cos(ph0), R * sin(ph0)]
               v(:, 3, t) = [XE, R * cos(ph1), R * sin(ph1)]
   t = t + 1 ; v(:, 1, t) = [LC, R * cos(ph0), R * sin(ph0)]
               v(:, 2, t) = [XE, R * cos(ph1), R * sin(ph1)]
               v(:, 3, t) = [LC, R * cos(ph1), R * sin(ph1)]
   t = t + 1 ; v(:, 1, t) = [XE, 0.0_R8P, 0.0_R8P]
               v(:, 2, t) = [XE, R * cos(ph1), R * sin(ph1)]
               v(:, 3, t) = [XE, R * cos(ph0), R * sin(ph0)]
enddo
call body%set_triangles(v, iostat, iomsg)
if (iostat /= 0_I4P) error stop 'cb_stl_silhouette: set_triangles failed'

do i = 1, NX
   x(i) = -0.6_R8P + 6.0_R8P * real(i - 1, R8P) / real(NX - 1, R8P)
enddo
do j = 1, NY
   y(j) = -1.5_R8P + 3.0_R8P * real(j - 1, R8P) / real(NY - 1, R8P)
enddo
do j = 1, NY
   do i = 1, NX
      sdf(i, j) = body%signed_distance([x(i), y(j), 0.0_R8P])
   enddo
enddo
call body%plane_cut(3_I4P, 0.0_R8P, segs)

call fig%init(width=640_I4P, height=340_I4P)
call fig%set_title('STL BVH signed distance and z = 0 meridian cut')
call fig%set_palette('viridis')
call fig%set_cbrange(-0.5_R8P, 1.0_R8P)
call fig%set_cblabel('signed distance')
call fig%set_xrange(-0.6_R8P, 5.4_R8P)
call fig%set_yrange(-1.5_R8P, 1.5_R8P)
call fig%image(sdf, x, y)
do k = 1, size(segs, 3)
   sx = segs(1, :, k)
   sy = segs(2, :, k)
   call fig%plot(sx, sy, with='lines', lc='#111111', lw=2.0_R8P)
enddo
call fig%save('cb_stl_silhouette.svg')
