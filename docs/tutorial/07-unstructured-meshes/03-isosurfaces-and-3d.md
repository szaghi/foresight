---
title: Marching Tetrahedra, Boundaries, and 3D Streamtubes
---

# 3. Marching Tetrahedra, Boundaries, and 3D Streamtubes

**Goal:** Extract watertight 3D isosurfaces (`extract_unstructured`) and exterior boundary surfaces (`extract_boundary`)
from unstructured meshes, integrate 3D RK4 streamtubes (`trace_unstructured_streamlines_3d`), and render them
headlessly on the CPU via `scene3d_object` or the declarative `scene { ... }` DSL.

## Watertight Marching Tetrahedra + 3D Streamtubes

`isosurface_object%extract_unstructured` decomposes every 3D cell (`VTK_TETRA`, `VTK_PYRAMID`, `VTK_WEDGE`,
`VTK_HEXAHEDRON`) using deterministic minimum-global-vertex-ID diagonal tie-breaking so shared quad faces split
identically on both sides with zero cracks. Cut vertices are deduplicated via an open-addressing edge hash table, and
smooth unit normals $-\nabla f / \|\nabla f\|$ come from the 2nd-order WLS `nodal_gradient`.

<<< @/examples/snippets/cb_unstructured_3d-extract.f90{fortran}

<Plot name="cb_unstructured_3d" png :width="1000" :height="680" />

## Extracting Exterior Boundaries (`extract_boundary`)

To render the wetted wall or outer domain boundary of a 3D unstructured mesh (optionally colored by wall pressure
$C_p$ or skin friction), call `extract_boundary`:

```fortran
type(isosurface_object) :: wall
call wall%extract_boundary(um, ios, msg, expr='cp', color_name='cp')
call wall%write_vtp('wall_cp.vtp', ios, msg)          ! ParaView-compatible PolyData export
call sc%add_isosurface(wall, palette='vik', clim=[-1.5_R8P, 1.0_R8P])
```

`extract_boundary` identifies every exterior triangular face (those belonging to exactly one 3D cell), orients every
triangle outward from its parent cell centroid, and computes smooth area-weighted normals.

## Declarative `scene { ... }` DSL on Unstructured Files

Every 3D scene directive (`isosurface`, `slice`, `oblique`, and `boundary`) auto-dispatches `.vtu`, `.pvtu`, and
`.vtkhdf` UnstructuredGrid files with zero Fortran compilation:

```gnuplot
scene {
   size 1280 720
   background '#f8f9fb'
   ssao on
   ssaa on
   camera pos 10.5 -6.2 8.2 focal 3.14 3.14 3.14 up 0 0 1 fov 34
   boundary   mesh 'case.vtu' field 'cp' palette 'vik' clim -1.5 1.0
   isosurface mesh 'case.vtu' field 'q_criterion(u,v,w)' level 0.35 color_field 'sqrt(u**2+v**2+w**2)' palette 'viridis'
   slice      mesh 'case.vtu' field 'vorticity(u,v,w)' axis z pos 0.05 palette 'inferno'
   output 'unstructured_scene.png'
}
```

Run it directly from the shell:

```bash
foresight scene.gp
```

## Pitfalls

- **Isosurface level out of range:** If `level` lies outside `[min(f), max(f)]`, `extract_unstructured` succeeds with
  `iso%n_triangles == 0`; check `iso%n_triangles > 0` before calling `write_vtp`.
- **Streamline step size:** On highly stretched boundary-layer meshes, pass an explicit `step` proportional to the
  local cell thickness and `max_steps` large enough to cross the region of interest.

**Next:** [Tutorial 8: 3D CFD & Headless Rendering →](/tutorial/08-cfd-3d-rendering/01-isosurfaces-and-streamtubes)
