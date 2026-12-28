---
title: API Reference
---

# API Reference

The [API section](/api/) documents every module, type and procedure, generated from the source comments by
[formal](https://github.com/szaghi/formal):

```bash
cd docs
npm run docs:api      # formal generate --mirror-sources --diagrams --project ford.md --output api
```

`npm run docs:dev` and `npm run docs:build` regenerate it first.

## Public entry point (`use foresight`)

### Core plotting, scripting, statistics, and system

| Entity | Module | Purpose |
|---|---|---|
| `figure_object`, `figure_info` | `foresight_figure` | figure with the gnuplot-like API and document metadata (`save(info=...)`) — see [Fortran Library](library) |
| `backend_object`, `axes_view` | `foresight_backend` | abstract output device and panel geometry for custom devices (`fig%draw(device)`) — see [Your own device](output-formats#your-own-device) |
| `script_object` | `foresight_script` | gnuplot subset + CFD `mesh` + 3D `scene` interpreter — see [Scripts from Fortran](library#scripts-from-fortran) |
| `fit`, `fit_report`, `fit_result`, `fit_settings`, `model_function` | `foresight_fit` | gnuplot's Marquardt–Levenberg `fit` for Fortran models — see [Fitting a model](library#fitting-a-model) |
| `stats`, `stats_report`, `stats_result`, `stats_column` | `foresight_stats` | gnuplot's `stats` of arrays — see [Statistics](library#statistics) |
| `civil_time`, `strftime`, `strptime` | `foresight_time` | gnuplot's UTC time conversions — see [Times](library#times) |
| `rename_file`, `sleep_ms` | `foresight_sys` | atomic rename and sub-second sleep |
| `file_fingerprint` | `foresight_fingerprint` | content/size file fingerprint for live watching |
| `THEMES`, `FORESIGHT_VERSION` | `foresight_theme`, `foresight` | output theme names (`classic vfd lcd washi night paper`) and version string |
| `I4P`, `I8P`, `R4P`, `R8P` | `penf` | portable integer and real kind parameters |

### CFD meshes, HDF5/VTK I/O, and immersed bodies

| Entity | Module | Purpose |
|---|---|---|
| `mesh_object`, `mesh_block`, `mesh_field` | `foresight_mesh` | block-structured AMR, rectilinear, and curvilinear CFD meshes — see [CFD Fields](mesh) |
| `unstructured_mesh_object`, `unst_field`, `unst_bvh_node`, `VTK_TRIANGLE`, `VTK_QUAD`, `VTK_TETRA`, `VTK_HEXAHEDRON`, `VTK_WEDGE`, `VTK_PYRAMID` | `foresight_unstructured` | unstructured 2D/3D CFD/FEM mesh container, linear VTK cell types, flat AABB BVH point location, and watertight tetrahedral decomposition |
| `mesh_plane`, `mesh_oblique_plane`, `mesh_line`, `slice_field`, `slice_oblique_field`, `ortho_slices`, `line_field`, `los_field` | `foresight_mesh_slice`, `foresight_mesh_fields` | axis-aligned, oblique, and orthogonal slices, line probes, derived expressions, velocity-gradient operators, and 3D-to-2D line-of-sight integration |
| `xh5f_object`, `find_step`, `STEP_LAST`, `xh5f_swmr_watcher`, `xh5f_swmr_probe` | `foresight_mesh_xh5f` | pure-Fortran [HDFor](https://github.com/szaghi/HDFor) reader for MOTIOn XH5F v0/v1 checkpoints and SWMR live watching — see [Files of MOTIOn](mesh#files-of-motion) and [SWMR](monitoring#hdfor-swmr-live-watching) |
| `is_vtk_file`, `read_vtk`, `write_vtk`, `write_pvd` | `foresight_io_vtk` | pure-Fortran [VTKFortran](https://github.com/szaghi/VTKFortran) XML (`.vti`/`.vtr`/`.vts`/`.vtm`/`.pvd`) and VTKHDF (`.vtkhdf`) reader/writer — see [VTK XML and VTKHDF](mesh#vtk-xml-and-vtkhdf-files) |
| `surface_object` | `foresight_surface` | ASCII/binary STL and 2D `.loop` loader with flat AABB BVH distance, meridian cuts, silhouettes, and body masks — see [Immersed bodies](mesh#immersed-bodies-stl-and-loop-surfaces) |

### Optical flow visualization, streamlines, and publication plates

| Entity | Module | Purpose |
|---|---|---|
| `shadowgraph_filter`, `schlieren_filter`, `schlieren_directional`, `schlieren_rainbow`, `interferogram_filter`, `interferogram_finite`, `fringe_count`, `optical_percentile`, `percentile_clip`, `symmetric_range`, `tone_map`, `gaussian_blur`, `body_mask`, `crop_image`, `crop_plane`, `film_grain`, `vignette` | `foresight_optical` | wind-tunnel optical presets (knife-edge, dark-field, rainbow schlieren; linear/tanh/log1p shadowgraph; infinite/finite-fringe interferograms) and composable 2D image filters — see [Optical Flow Visualization](optical) |
| `streamline_set`, `streamline3d_set`, `seed_inflow_rake`, `trace_streamlines`, `trace_streamlines_even`, `mesh_streamlines`, `trace_streamlines_3d`, `mesh_streamlines_3d`, `trace_unstructured_streamlines`, `trace_unstructured_streamlines_3d`, `streamlines_to_tubes` | `foresight_streamlines` | 2D/3D RK4 streamline integration (structured, AMR & unstructured), inflow rakes, Jobard–Lefer even wake seeding, and Bishop-frame 3D streamtubes — see [Streamlines](mesh#streamlines-on-uniform-and-amr-slices) |
| `plate_begin`, `plate_split`, `plate_scalar_rgb`, `mesh_block_outlines`, `plate_amr_levels`, `plate_body_overlay`, `plate_colorbar_pill`, `plate_inset` | `foresight_plates` | full-bleed 2D CFD publication plate composition helpers — see [Publication CFD plates](mesh#publication-cfd-plates) |

### 3D CFD extraction, headless rendering, and batch animations

| Entity | Module | Purpose |
|---|---|---|
| `isosurface_object` | `foresight_isosurface` | slab-streaming Marching Cubes (structured/AMR) and watertight Marching Tetrahedra (`extract_unstructured`) 3D isosurfaces, exterior boundary extraction (`extract_boundary`), and `.vtp`/`.vtkhdf` PolyData I/O — see [Marching Cubes & Tetrahedra](cfd-3d#marching-cubes-and-marching-tetrahedra-3d-isosurfaces) |
| `volume_object`, `plane_to_mesh`, `oblique_to_mesh` | `foresight_volume` | 3D AMR max/avg volume pooling, body cleaning, 3D blur, log quantization, bow-shock band detection, axisymmetric slice revolution, and 3D slice sheets — see [AMR Volume Pooling](cfd-3d#amr-volume-pooling-and-axisymmetric-slice-revolution) |
| `scene3d_object`, `camera3d_object`, `material3d_object`, `transfer_function_object`, `build_scene_dsl`, `run_scene_dsl` | `foresight_render3d`, `foresight_volume_render` | OpenMP-tiled 3D Z-buffer mesh rasterizer, direct volume raycaster with wedge cutaways, and declarative `scene { ... }` DSL — see [3D CFD & Rendering](cfd-3d) |
| `orbit_spec_object`, `batch_manifest_object`, `batch_frame_entry`, `discover_checkpoints`, `render_orbit`, `render_transient_script`, `encode_animation`, `ensure_directory`, `frame_filename`, `parse_frame_range`, `parse_orbit_spec_str` | `foresight_batch` | checkpoint discovery, 360° orbits, transient rendering, `frames.txt` manifests, and optional `ffmpeg` encoding — see [Animations & Batch](animations) |

### Optional MPI batch module (`src/mpi/`, excluded from serial builds)

| Entity | Module | Purpose |
|---|---|---|
| `mpi_batch_orbit`, `mpi_batch_transient`, `mpi_load_xh5f_shared` | `foresight_mpi_batch` | rank-per-frame MPI orbits/transients and collective `HDFor` `mpi_store` XH5F v1 loading (`foresight-mpi-gnu`, `foresight-mpi-intel`) — see [MPI-parallel batch rendering](animations#mpi-parallel-batch-rendering-foresight-mpi) |

The other modules are internal: their interfaces may change without notice.
