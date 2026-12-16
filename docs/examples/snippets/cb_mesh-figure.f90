do k = 1, 91
   body(:, k) = A * [cos((k - 1) * PI / 45), sin((k - 1) * PI / 45)]
enddo
call fig%init(width=620_I4P, height=520_I4P)
call fig%set_title('flow past a cylinder, four levels of blocks')
call fig%set_palette('viridis')
call fig%set_cblabel('pressure coefficient')
call fig%set_cbrange(-3._R8P, 1._R8P)                     ! the cells inside the body would stretch it
call fig%set_cbtics(step=1._R8P)
call fig%set_xrange(-1.0_R8P, 1.0_R8P)
call fig%set_yrange(-1.0_R8P, 1.0_R8P)
call fig%mesh_slice(mesh, '1 - (u**2 + v**2)', levels=[-2._R8P, -1._R8P, -0.5_R8P, 0._R8P, 0.5_R8P], body=body, &
                    iostat=iostat, iomsg=iomsg)
call fig%save('cb_mesh.svg')
