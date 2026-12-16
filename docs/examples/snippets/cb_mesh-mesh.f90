! the blocks are counted, then given: here a quadtree, in a solver its own list
nb = 0_I4P
call tree([-1.0_R8P, -1.0_R8P], 2.0_R8P, 0_I4P, give=.false.)
call mesh%init(nb, ['u', 'v'], null_axis=[.false., .false., .true.])
nb = 0_I4P
call tree([-1.0_R8P, -1.0_R8P], 2.0_R8P, 0_I4P, give=.true.)
call mesh%check(iostat, iomsg)
if (iostat /= 0) error stop 'cb_mesh: the mesh is not sound'
