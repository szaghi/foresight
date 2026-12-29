!< foresight_gpu, FUNDAL GPU runtime initialization, availability query, and wait-bracketed synchronization.
module foresight_gpu
!< foresight_gpu, FUNDAL GPU runtime initialization, availability query, and wait-bracketed synchronization.
!<
!< Provides a single lightweight entry point over FUNDAL (`https://github.com/szaghi/FUNDAL`) for all GPU-offloaded
!< foresight kernels (volume raycasting, 3D deferred shading/SSAO/shadows, Marching Cubes/Tetrahedra, and in-situ
!< device slicing):
!< - Under `-DDEV_OAC` (OpenACC) or `-DDEV_OMP` (OpenMP target): lazily initializes FUNDAL (`dev_init`), respects
!<   `FORESIGHT_NO_GPU=1` and `gpu_set_enabled(.false.)` for CPU-vs-GPU parity verification in the same binary, and
!<   exposes wait-bracketed `gpu_sync()` (`!$acc wait` / `!$omp taskwait`) for accurate wall-clock timing.
!< - In serial / CPU-only / `fpm` builds (neither `DEV_OAC` nor `DEV_OMP`): zero GPU runtime libraries are linked and
!<   `gpu_is_available()` returns `.false.` cleanly.
use fundal, only : dev_get_device_num, dev_get_num_devices, dev_init, dev_is_host_fallback, devs_number, mydev
use penf, only : I4P

implicit none
private
public :: gpu_backend_name
public :: gpu_init
public :: gpu_is_available
public :: gpu_set_enabled
public :: gpu_sync

logical :: gpu_initialized = .false. !< Lazy one-time `dev_init` guard.
logical :: gpu_hw_ready    = .false. !< True when compiled with DEV_OAC/DEV_OMP and a GPU device is active.
logical :: gpu_user_enable = .true.  !< Runtime toggle (disabled by `FORESIGHT_NO_GPU=1` or `gpu_set_enabled`).

contains
   subroutine gpu_init()
   !< Lazily initialize FUNDAL device runtime once per process and check `FORESIGHT_NO_GPU`.
   character(len=32) :: env_val
   integer(I4P)      :: env_len, env_stat

   if (gpu_initialized) return
   gpu_initialized = .true.

   call get_environment_variable('FORESIGHT_NO_GPU', value=env_val, length=env_len, status=env_stat)
   if (env_stat == 0_I4P .and. env_len > 0_I4P) then
      if (trim(adjustl(env_val)) == '1' .or. trim(adjustl(env_val)) == 'true' .or. &
          trim(adjustl(env_val)) == 'TRUE') then
         gpu_user_enable = .false.
      endif
   endif

#if defined(DEV_OAC) || defined(DEV_OMP)
   call dev_init()
   gpu_hw_ready = (.not. dev_is_host_fallback()) .and. (devs_number > 0_I4P)
#else
   gpu_hw_ready = .false.
#endif
   endsubroutine gpu_init

   function gpu_is_available() result(yes)
   !< Return `.true.` when a FUNDAL GPU backend (`DEV_OAC` or `DEV_OMP`) is active and enabled.
   logical :: yes

   if (.not. gpu_initialized) call gpu_init()
   yes = gpu_hw_ready .and. gpu_user_enable
   endfunction gpu_is_available

   subroutine gpu_set_enabled(enabled)
   !< Enable or disable FUNDAL GPU dispatch at runtime (useful for CPU-vs-GPU parity tests).
   logical, intent(in) :: enabled

   if (.not. gpu_initialized) call gpu_init()
   gpu_user_enable = enabled
   endsubroutine gpu_set_enabled

   function gpu_backend_name() result(name)
   !< Human-readable name of the active FUNDAL execution backend.
   character(len=:), allocatable :: name

   if (.not. gpu_initialized) call gpu_init()
#if defined(DEV_OAC)
   if (gpu_hw_ready) then
      name = 'OpenACC (FUNDAL)'
   else
      name = 'OpenACC host-fallback (FUNDAL)'
   endif
#elif defined(DEV_OMP)
   if (gpu_hw_ready) then
      name = 'OpenMP-target (FUNDAL)'
   else
      name = 'OpenMP-target host-fallback (FUNDAL)'
   endif
#else
   name = 'CPU (FUNDAL compile-time fallback)'
#endif
   endfunction gpu_backend_name

   subroutine gpu_sync()
   !< Synchronize the active GPU device queue (mandatory before wall-clock timing reads).
#if defined(DEV_OAC)
   !$acc wait
#elif defined(DEV_OMP)
   !$omp taskwait
#endif
   endsubroutine gpu_sync
endmodule foresight_gpu
