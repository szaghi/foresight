!< foresight_sort, shared pure stable O(N log N) merge sort for real(R8P) arrays.
module foresight_sort
!< foresight_sort, shared pure stable O(N log N) merge sort for real(R8P) arrays.
!<
!< Bottom-up index merge sort returning the ascending permutation `order` (equal keys retain their original order,
!< matching glibc's stable qsort / gnuplot). With `nan_last=.true.`, non-finite values sort after all finite values
!< while retaining their relative order.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use penf, only : I4P, R8P

implicit none
private
public :: sorted
public :: sort_r8

contains
   pure function sorted(values, nan_last) result(order)
   !< Permutation sorting `values` ascending, stably (equal keys keep their input order).
   !< When `nan_last` is present and `.true.`, non-finite values sort after all finite values.
   real(R8P), intent(in)           :: values(:) !< Keys.
   logical,   intent(in), optional :: nan_last  !< Sort non-finite values last.
   integer(I4P), allocatable       :: order(:)  !< Sorted 1-based indices.
   integer(I4P), allocatable       :: work(:)   !< Merge scratch buffer.
   integer(I4P)                    :: n         !< Element count.
   integer(I4P)                    :: width     !< Current sorted run width.
   integer(I4P)                    :: lo        !< Left run start.
   integer(I4P)                    :: mid       !< Right run start.
   integer(I4P)                    :: hi        !< Right run end.
   integer(I4P)                    :: a         !< Left run cursor.
   integer(I4P)                    :: b         !< Right run cursor.
   integer(I4P)                    :: k         !< Output cursor.
   logical                         :: handle_nan !< Whether to guard non-finite keys.
   logical                         :: take_b     !< Whether right element strictly precedes left element.

   n = size(values, kind=I4P)
   allocate(order(n), work(n))
   do k = 1_I4P, n
      order(k) = k
   enddo
   if (n <= 1_I4P) return
   handle_nan = .false.
   if (present(nan_last)) handle_nan = nan_last
   width = 1_I4P
   do while (width < n)
      lo = 1_I4P
      do while (lo <= n)
         mid = min(lo + width, n + 1_I4P)
         hi = min(lo + 2_I4P * width - 1_I4P, n)
         a = lo
         b = mid
         do k = lo, hi
            if (b > hi) then
               work(k) = order(a)
               a = a + 1_I4P
            elseif (a >= mid) then
               work(k) = order(b)
               b = b + 1_I4P
            else
               if (handle_nan) then
                  if (.not. ieee_is_finite(values(order(a)))) then
                     take_b = ieee_is_finite(values(order(b)))
                  elseif (.not. ieee_is_finite(values(order(b)))) then
                     take_b = .false.
                  else
                     take_b = values(order(b)) < values(order(a))
                  endif
               else
                  take_b = values(order(b)) < values(order(a))
               endif
               if (take_b) then
                  work(k) = order(b)
                  b = b + 1_I4P
               else
                  work(k) = order(a)
                  a = a + 1_I4P
               endif
            endif
         enddo
         lo = hi + 1_I4P
      enddo
      order = work
      width = 2_I4P * width
   enddo
   endfunction sorted

   pure subroutine sort_r8(values, nan_last)
   !< Sort `values` ascending in place via the stable O(N log N) merge sort.
   real(R8P), intent(inout)        :: values(:) !< Values to sort.
   logical,   intent(in), optional :: nan_last  !< Sort non-finite values last.
   integer(I4P), allocatable       :: order(:)  !< Sorted permutation.
   real(R8P),    allocatable       :: tmp(:)    !< Reordered copy (avoids aliasing in `values = values(order)`).
   integer(I4P)                    :: n         !< Element count.
   integer(I4P)                    :: k         !< Index.

   n = size(values, kind=I4P)
   if (n <= 1_I4P) return
   order = sorted(values, nan_last)
   allocate(tmp(n))
   do k = 1_I4P, n
      tmp(k) = values(order(k))
   enddo
   do k = 1_I4P, n
      values(k) = tmp(k)
   enddo
   endsubroutine sort_r8
endmodule foresight_sort
