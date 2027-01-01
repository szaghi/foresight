!< foresight, FORtran Engine for Scientific Imaging, Graphics & HPC Tooling.
module foresight
!< foresight, FORtran Engine for Scientific Imaging, Graphics & HPC Tooling.
!<
!< Library entry point: re-exports the public API of all foresight modules.
use foresight_anim, only : apng_write_animation, apng_write_from_pngs, gif_write_animation, gif_write_from_pngs
use foresight_backend, only : axes_view, backend_object
use foresight_figure, only : figure_info, figure_object
use foresight_fit, only : fit, fit_report, fit_result, fit_settings, model_function
use foresight_fingerprint, only : file_fingerprint
use foresight_glyphs, only : glyphs_to_mesh, mesh_sample_glyphs
use foresight_gpu, only : gpu_backend_name, gpu_init, gpu_is_available, gpu_set_enabled, gpu_sync
use foresight_insitu_device_kernels, only : INSITU_OP_GRAD, INSITU_OP_LAPL, INSITU_OP_VAR, INSITU_OP_VMAG, &
                                            slice_adam_device_blocks
use foresight_io_vtk, only : is_unstructured_vtk, is_vtk_file, read_vtk, read_vtk_unstructured, write_pvd, &
                             write_pvtu_unstructured, write_vtk, write_vtk_unstructured, write_vtk_unstructured_series
use foresight_isosurface, only : isosurface_object
use foresight_lic, only : color_lic, integrate_surface_loads, lic_2d, lic_plane, lic_white_noise, &
                          surface_aero_loads_t, surface_cp_cf, surface_to_indexed, trace_surface_streamlines
use foresight_mesh, only : mesh_block, mesh_field, mesh_object
use foresight_mesh_fields, only : line_field, los_field, ortho_slices, slice_field, slice_oblique_field
use foresight_mesh_slice, only : mesh_line, mesh_oblique_plane, mesh_plane
use foresight_mesh_xh5f, only : find_step, STEP_LAST, xh5f_object, xh5f_swmr_probe, xh5f_swmr_watcher
use foresight_modal, only : dmd_result_object, dmd_snapshots, run_modal_command, spod_result_object, spod_snapshots
use foresight_optical, only : body_mask, bos_background_pattern, bos_from_deflections, bos_render, crop_image, crop_plane, &
                              film_grain, fringe_count, gaussian_blur, interferogram_filter, interferogram_finite, &
                              optical_percentile, percentile_clip, schlieren_directional, schlieren_filter, &
                              schlieren_rainbow, shadowgraph_filter, symmetric_range, tone_map, vignette
use foresight_optical_ray, only : optical_ray_result, optical_ray_spec, optical_raytrace_volume
use foresight_plates, only : mesh_block_outlines, plate_amr_levels, plate_begin, plate_body_overlay, &
                             plate_colorbar_pill, plate_inset, plate_scalar_rgb, plate_split
use foresight_batch, only : batch_frame_entry, batch_manifest_object, discover_checkpoints, encode_animation, &
                            ensure_directory, frame_filename, orbit_spec_object, parse_frame_range, &
                            parse_orbit_spec_str, render_orbit, render_transient_script
use foresight_render3d, only : MAX_COLORBARS3D, axes_box3d_object, camera3d_object, colorbar3d_object, hg_phase, &
                               material3d_object, scalebar3d_object, scene3d_object, title3d_object, &
                               transfer_function_object, triad3d_object
use foresight_render3d_grid, only : scene3d_grid_object
use foresight_scene_dsl, only : build_scene_dsl, build_scene_grid_dsl, run_scene_dsl, run_scene_grid_dsl
use foresight_script, only : script_object
use foresight_stats, only : stats, stats_column, stats_report, stats_result
use foresight_streamlines, only : mesh_streamlines, mesh_streamlines_3d, seed_inflow_rake, streamline_set, &
                                  streamline3d_set, streamlines_to_tubes, trace_streamlines, trace_streamlines_3d, &
                                  trace_streamlines_even, trace_unstructured_streamlines, trace_unstructured_streamlines_3d
use foresight_surface, only : surface_object
use foresight_temporal, only : coherence_1d, cross_psd, fft_1d, pod_result_object, pod_snapshots, &
                               run_temporal_command, temporal_stats_object, temporal_stats_series, welch_psd
use foresight_unstructured, only : VTK_HEXAHEDRON, VTK_PYRAMID, VTK_QUAD, VTK_TETRA, VTK_TRIANGLE, VTK_WEDGE, &
                                   cell_type_is_2d, cell_type_nverts, unst_bvh_node, unst_field, &
                                   unstructured_mesh_object
use foresight_unstructured_ops, only : cell_to_point, eval_unstructured_field, line_unstructured, nodal_gradient, &
                                       slice_oblique_unstructured, slice_unstructured
use foresight_volume, only : oblique_to_mesh, plane_to_mesh, volume_object
use foresight_sys, only : rename_file, sleep_ms
use foresight_theme, only : THEMES
use foresight_time, only : civil_time, strftime, strptime
use penf, only : I4P, I8P, R4P, R8P

implicit none
private
! expose foresight version (kept in sync with VERSION by scripts/release_hook.sh)
character(len=*), parameter, public :: FORESIGHT_VERSION = 'v0.28.0'
! expose pure-Fortran GIF89a and lossless APNG animation encoders
public :: apng_write_animation
public :: apng_write_from_pngs
public :: gif_write_animation
public :: gif_write_from_pngs
! expose foresight figure (gnuplot-like API)
public :: figure_info
public :: figure_object
! expose the abstract output device, for a device of the caller's (figure_object%draw)
public :: axes_view
public :: backend_object
! expose gnuplot's fit (Marquardt-Levenberg) for Fortran models
public :: fit
public :: fit_report
public :: fit_result
public :: fit_settings
public :: model_function
! expose gnuplot's stats for Fortran arrays
public :: stats
public :: stats_column
public :: stats_report
public :: stats_result
! expose block-structured CFD data
public :: mesh_block
public :: mesh_field
public :: mesh_object
! expose the values of a mesh on a plane, along a line, and by line-of-sight integration
public :: line_field
public :: los_field
public :: mesh_line
public :: mesh_oblique_plane
public :: mesh_plane
public :: ortho_slices
public :: slice_field
public :: slice_oblique_field
! expose the reader of MOTIOn's HDF5 files, the checkpoints of a run
public :: find_step
public :: STEP_LAST
public :: xh5f_object
public :: xh5f_swmr_probe
public :: xh5f_swmr_watcher
! expose VTK XML and VTKHDF readers and writers
public :: is_unstructured_vtk
public :: is_vtk_file
public :: read_vtk
public :: read_vtk_unstructured
public :: write_pvd
public :: write_pvtu_unstructured
public :: write_vtk
public :: write_vtk_unstructured
public :: write_vtk_unstructured_series
! expose Marching Cubes 3D isosurfaces and .vtp export
public :: isosurface_object
! expose 3D vector glyph geometry generators
public :: glyphs_to_mesh
public :: mesh_sample_glyphs
! expose 2D Fast-LIC and Color-LIC
public :: color_lic
public :: integrate_surface_loads
public :: lic_2d
public :: lic_plane
public :: lic_white_noise
public :: surface_aero_loads_t
public :: surface_cp_cf
public :: surface_to_indexed
public :: trace_surface_streamlines
! expose STL and 2D .loop surface geometry with BVH distance and body masks
public :: surface_object
! expose streaming Chan-Welford temporal stats, pure-Fortran FFT/Welch PSD, and Sirovich snapshot POD
public :: coherence_1d
public :: cross_psd
public :: dmd_result_object
public :: dmd_snapshots
public :: fft_1d
public :: pod_result_object
public :: pod_snapshots
public :: run_modal_command
public :: run_temporal_command
public :: spod_result_object
public :: spod_snapshots
public :: temporal_stats_object
public :: temporal_stats_series
public :: welch_psd
! expose unstructured CFD/FEM mesh container, VTK cell types, and flat AABB BVH
public :: VTK_HEXAHEDRON
public :: VTK_PYRAMID
public :: VTK_QUAD
public :: VTK_TETRA
public :: VTK_TRIANGLE
public :: VTK_WEDGE
public :: cell_type_is_2d
public :: cell_type_nverts
public :: unst_bvh_node
public :: unst_field
public :: unstructured_mesh_object
! expose unstructured slicing, oblique cuts, line probes, nodal gradients, and vortex criteria
public :: cell_to_point
public :: eval_unstructured_field
public :: line_unstructured
public :: nodal_gradient
public :: slice_oblique_unstructured
public :: slice_unstructured
! expose 2D/3D RK4 streamline integration and Bishop-frame streamtubes
public :: mesh_streamlines
public :: mesh_streamlines_3d
public :: seed_inflow_rake
public :: streamline_set
public :: streamline3d_set
public :: streamlines_to_tubes
public :: trace_streamlines
public :: trace_streamlines_3d
public :: trace_streamlines_even
public :: trace_unstructured_streamlines
public :: trace_unstructured_streamlines_3d
! expose 3D AMR volume pooling, IRIS volume filters, slice revolution, and plane-to-mesh adapters
public :: oblique_to_mesh
public :: plane_to_mesh
public :: volume_object
! expose optical flow visualization presets and composable 2D image filters
public :: body_mask
public :: bos_background_pattern
public :: bos_from_deflections
public :: bos_render
public :: crop_image
public :: crop_plane
public :: film_grain
public :: fringe_count
public :: gaussian_blur
public :: interferogram_filter
public :: interferogram_finite
public :: optical_percentile
public :: optical_ray_result
public :: optical_ray_spec
public :: optical_raytrace_volume
public :: percentile_clip
public :: schlieren_directional
public :: schlieren_filter
public :: schlieren_rainbow
public :: shadowgraph_filter
public :: symmetric_range
public :: tone_map
public :: vignette
! expose IRIS-grade 2D CFD publication plate composition helpers
public :: mesh_block_outlines
public :: plate_amr_levels
public :: plate_begin
public :: plate_body_overlay
public :: plate_colorbar_pill
public :: plate_inset
public :: plate_scalar_rgb
public :: plate_split
! expose headless OpenMP 3D Z-buffer renderer, volume raycaster, 3D annotations, and declarative scene DSL
public :: MAX_COLORBARS3D
public :: axes_box3d_object
public :: build_scene_dsl
public :: build_scene_grid_dsl
public :: camera3d_object
public :: colorbar3d_object
public :: material3d_object
public :: run_scene_dsl
public :: run_scene_grid_dsl
public :: scalebar3d_object
public :: scene3d_grid_object
public :: scene3d_object
public :: title3d_object
public :: hg_phase
public :: transfer_function_object
public :: triad3d_object
! expose batch time-series, 360-degree camera orbits, frame manifests, and optional ffmpeg encoding
public :: batch_frame_entry
public :: batch_manifest_object
public :: discover_checkpoints
public :: encode_animation
public :: ensure_directory
public :: frame_filename
public :: orbit_spec_object
public :: parse_frame_range
public :: parse_orbit_spec_str
public :: render_orbit
public :: render_transient_script
! expose foresight gnuplot-subset interpreter
public :: script_object
! expose gnuplot's time conversions (seconds since 1970 UTC)
public :: civil_time
public :: strftime
public :: strptime
! expose foresight system services
public :: file_fingerprint
public :: rename_file
public :: sleep_ms
! expose the output theme names
public :: THEMES
! expose FUNDAL GPU runtime controls, synchronization, and ADAM-layout device slicing
public :: INSITU_OP_GRAD
public :: INSITU_OP_LAPL
public :: INSITU_OP_VAR
public :: INSITU_OP_VMAG
public :: gpu_backend_name
public :: gpu_init
public :: gpu_is_available
public :: gpu_set_enabled
public :: gpu_sync
public :: slice_adam_device_blocks
! expose PENF kinds
public :: I4P, I8P, R4P, R8P
endmodule foresight
