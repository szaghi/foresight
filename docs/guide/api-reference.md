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
| `cell_to_point`, `eval_unstructured_field`, `line_unstructured`, `nodal_gradient`, `slice_unstructured`, `slice_oblique_unstructured` | `foresight_unstructured_ops` | unstructured slicing, oblique cuts, line probes, nodal gradients, and vortex criteria (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`) |
| `mesh_plane`, `mesh_oblique_plane`, `mesh_line`, `slice_field`, `slice_oblique_field`, `ortho_slices`, `line_field`, `los_field` | `foresight_mesh_slice`, `foresight_mesh_fields` | axis-aligned, oblique, and orthogonal slices, line probes, derived expressions, velocity-gradient operators, and 3D-to-2D line-of-sight integration |
| `xh5f_object`, `find_step`, `STEP_LAST`, `xh5f_swmr_watcher`, `xh5f_swmr_probe` | `foresight_mesh_xh5f` | pure-Fortran [HDFor](https://github.com/szaghi/HDFor) reader for MOTIOn XH5F v0/v1 checkpoints and SWMR live watching — see [Files of MOTIOn](mesh#files-of-motion) and [SWMR](monitoring#hdfor-swmr-live-watching) |
| `is_vtk_file`, `read_vtk`, `write_vtk`, `write_pvd` | `foresight_io_vtk` | pure-Fortran [VTKFortran](https://github.com/szaghi/VTKFortran) XML (`.vti`/`.vtr`/`.vts`/`.vtm`/`.pvd`) and VTKHDF (`.vtkhdf`) reader/writer — see [VTK XML and VTKHDF](mesh#vtk-xml-and-vtkhdf-files) |
| `surface_object` | `foresight_surface` | ASCII/binary STL and 2D `.loop` loader with flat AABB BVH distance, meridian cuts, silhouettes, and body masks — see [Immersed bodies](mesh#immersed-bodies-stl-and-loop-surfaces) |

### Optical flow visualization, LIC, wall loads, streamlines, and publication plates

| Entity | Module | Purpose |
|---|---|---|
| `shadowgraph_filter`, `schlieren_filter`, `schlieren_directional`, `schlieren_rainbow`, `interferogram_filter`, `interferogram_finite`, `fringe_count`, `bos_background_pattern`, `bos_render`, `bos_from_deflections`, `optical_percentile`, `percentile_clip`, `symmetric_range`, `tone_map`, `gaussian_blur`, `body_mask`, `crop_image`, `crop_plane`, `film_grain`, `vignette` | `foresight_optical` | wind-tunnel optical presets (knife-edge, dark-field, rainbow schlieren; linear/tanh/log1p shadowgraph; infinite/finite-fringe interferograms; synthetic BOS) and OpenMP-parallel 2D image filters — see [Optical Flow Visualization](optical) |
| `optical_ray_spec`, `optical_ray_result`, `optical_raytrace_volume` | `foresight_optical_ray` | nonlinear curved-ray Gladstone–Dale RK4 eikonal raytracing and arbitrary oblique paraxial LOS on CPU OpenMP & FUNDAL GPU — see [Curved-Ray Optics](optical#nonlinear-curved-ray-gladstone-dale-raytracing) |
| `lic_white_noise`, `lic_2d`, `lic_plane`, `color_lic`, `surface_aero_loads_t`, `surface_to_indexed`, `surface_cp_cf`, `integrate_surface_loads`, `trace_surface_streamlines` | `foresight_lic` | deterministic OpenMP 2D Fast-LIC & Color-LIC, 3D wall $C_p$/$C_f$ & Dunavant order 1–3 force/moment integration (FOSSIL convention), and manifold-constrained 3D surface oil-flow streamlines/ribbons — see [2D Fast-LIC](optical#_2d-fast-lic-and-color-lic) and [Wall Cp/Cf & Oil-Flow](cfd-3d#aerodynamic-wall-cp-cf-loads-and-surface-oil-flow) |
| `streamline_set`, `streamline3d_set`, `seed_inflow_rake`, `trace_streamlines`, `trace_streamlines_even`, `mesh_streamlines`, `trace_streamlines_3d`, `mesh_streamlines_3d`, `trace_unstructured_streamlines`, `trace_unstructured_streamlines_3d`, `streamlines_to_tubes` | `foresight_streamlines` | 2D/3D RK4 streamline integration (structured, AMR & unstructured), inflow rakes, Jobard–Lefer even wake seeding, and Bishop-frame 3D streamtubes — see [Streamlines](mesh#streamlines-on-uniform-and-amr-slices) |
| `plate_begin`, `plate_split`, `plate_scalar_rgb`, `mesh_block_outlines`, `plate_amr_levels`, `plate_body_overlay`, `plate_colorbar_pill`, `plate_inset` | `foresight_plates` | full-bleed 2D CFD publication plate composition helpers — see [Publication CFD plates](mesh#publication-cfd-plates) |

### 3D CFD extraction, GPU/headless rendering, temporal POD/PSD, and batch animations

| Entity | Module | Purpose |
|---|---|---|
| `isosurface_object` | `foresight_isosurface` | slab-streaming Marching Cubes (structured/AMR) and watertight Marching Tetrahedra (`extract_unstructured`) 3D isosurfaces, exterior boundary extraction (`extract_boundary`), and `.vtp`/`.vtkhdf` PolyData I/O — see [Marching Cubes & Tetrahedra](cfd-3d#marching-cubes-and-marching-tetrahedra-3d-isosurfaces) |
| `volume_object`, `plane_to_mesh`, `oblique_to_mesh` | `foresight_volume` | 3D AMR max/avg volume pooling, body cleaning, 3D blur, log quantization, bow-shock band detection, axisymmetric slice revolution, and 3D slice sheets — see [AMR Volume Pooling](cfd-3d#amr-volume-pooling-and-axisymmetric-slice-revolution) |
| `scene3d_object`, `scene3d_grid_object`, `camera3d_object`, `material3d_object`, `transfer_function_object`, `axes_box3d_object`, `triad3d_object`, `scalebar3d_object`, `title3d_object`, `colorbar3d_object`, `hg_phase`, `build_scene_dsl`, `run_scene_dsl`, `build_scene_grid_dsl`, `run_scene_grid_dsl` | `foresight_render3d`, `foresight_render3d_grid`, `foresight_scene_dsl`, `foresight_volume_render` | OpenMP/FUNDAL-GPU tiled 3D Z-buffer & K=8 translucent rasterizer, multi-view 3D plates & synchronized single-context WebGL HTML, direct FP32/`u8` multi-volume raycaster with volumetric shadows, Henyey–Greenstein scattering, wedge cutaways, and declarative `scene` / `scene_grid` DSL — see [3D CFD & Rendering](cfd-3d) |
| `gpu_init`, `gpu_is_available`, `gpu_set_enabled`, `gpu_backend_name`, `gpu_sync`, `slice_adam_device_blocks`, `INSITU_OP_*` | `foresight_gpu`, `foresight_insitu_device_kernels` | FUNDAL GPU runtime control (`DEV_OAC` / `DEV_OMP`, CPU fallback in serial builds) and GPU-resident ADAM `q_gpu` device slicing — see [FUNDAL GPU Offload](cfd-3d#fundal-gpu-offload-openacc-openmp-target) |
| `temporal_stats_object`, `temporal_stats_series`, `fft_1d`, `welch_psd`, `cross_psd`, `coherence_1d`, `pod_result_object`, `pod_snapshots`, `run_temporal_command` | `foresight_temporal` | zero-dependency streaming Chan–Welford mean/RMS/Reynolds/TKE, pure-Fortran radix-2/Bluestein FFT + Welch PSD/Cross-PSD/coherence, and weighted Sirovich snapshot POD — see [Temporal Statistics, Welch PSD and Snapshot POD](animations#temporal-statistics-welch-psd-and-snapshot-pod) |
| `spod_result_object`, `spod_snapshots`, `dmd_result_object`, `dmd_snapshots`, `run_modal_command` | `foresight_modal` | pure-Fortran Towne–Schmidt–Colonius Spectral POD (Hermitian cyclic Jacobi) and Tu et al. Exact/Projected DMD (thin SVD + Francis double-shift QR real-Schur eigensolver) — see [Spectral POD & Exact DMD](animations#temporal-statistics-welch-psd-and-snapshot-pod) |
| `orbit_spec_object`, `batch_manifest_object`, `batch_frame_entry`, `discover_checkpoints`, `render_orbit`, `render_transient_script`, `encode_animation`, `gif_write_animation`, `apng_write_animation`, `ensure_directory`, `frame_filename`, `parse_frame_range`, `parse_orbit_spec_str` | `foresight_batch`, `foresight_anim` | checkpoint discovery, 360° orbits, transient rendering, `frames.txt` manifests, pure-Fortran GIF89a/APNG encoders, and optional `ffmpeg` encoding — see [Animations & Batch](animations) |

### Optional MPI batch & in-situ modules (`src/mpi/`, excluded from serial builds)

| Entity | Module | Purpose |
|---|---|---|
| `mpi_batch_orbit`, `mpi_batch_transient`, `mpi_load_xh5f_shared` | `foresight_mpi_batch` | rank-per-frame MPI orbits/transients and collective `HDFor` `mpi_store` XH5F v1 loading (`foresight-mpi-gnu`, `foresight-mpi-intel`) — see [MPI-parallel batch rendering](animations#mpi-parallel-batch-rendering-foresight-mpi) |
| `mpi_insitu_slice_2d`, `mpi_insitu_optical`, `mpi_insitu_render3d` | `foresight_mpi_insitu` | zero-copy MPI in-situ 2D slice/LOS/optical reduction and disjoint + overlapping Beer–Lambert slab + nested-AMR sort-last 3D compositing — see [In-Situ Solver Bridge](/tutorial/09-batch-hpc/04-in-situ-solver-bridge) |

The other modules are internal: their interfaces may change without notice.
