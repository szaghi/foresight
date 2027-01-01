!< foresight_script_splot, table, image/rgbimage, bins, arrowstyle and series-marking helpers for `plot`/`splot`.
module foresight_script_splot
!< foresight_script_splot, extracted `plot`/`splot` item helpers (`script_table_item`, `script_item_arrow_style`,
!< `script_mark_last`, `script_bins_option`, `script_image_item`, `script_rgb_item`) from `foresight_script_plot`
!< to keep every library module strictly under 3,500 LOC.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_datafile, only : datafile_object
use foresight_expression, only : expression_object
use foresight_font, only : font_object
use foresight_script_binary, only : regular_grid
use foresight_script_state
use foresight_script_util, only : is_datablock, item_auto_title, latex_title, matrix_every, next_integer, &
                                  plain_columns, split_using, to_number
use foresight_style, only : WITH_LABELS, WITH_LINESPOINTS, WITH_MASK, WITH_POINTS, WITH_SPIDERPLOT, &
                            WITH_XERRORBARS, WITH_XERRORLINES, WITH_XYERRORBARS, WITH_XYERRORLINES, &
                            WITH_YERRORBARS, WITH_YERRORLINES
use foresight_tokens, only : token_object, TOKEN_RANGE
use penf, only : I4P, I8P, R8P

implicit none
private
public :: script_bins_option
public :: script_image_item
public :: script_item_arrow_style
public :: script_mark_last
public :: script_rgb_item
public :: script_table_item

contains
   subroutine script_table_item(self, data, fields, set_index, every, spec, table_md, title_column, head_skipped, &
                                has_table_if, table_if, iostat, iomsg)
   !< A data item `with table`: its rows written as text where `set table` sends them.
   class(script_state),                  intent(inout) :: self
   type(datafile_object),                intent(in)    :: data
   type(expression_object), allocatable, intent(in)    :: fields(:)
   integer(I4P),                         intent(in)    :: set_index, every(6), title_column
   character(len=*),                     intent(in)    :: spec
   logical,                              intent(in)    :: table_md, head_skipped, has_table_if
   type(expression_object),              intent(in)    :: table_if
   integer(I4P),                         intent(out)   :: iostat
   character(len=:),        allocatable, intent(out)   :: iomsg
   type(expression_object), allocatable                :: used(:)
   character(len=:),        allocatable                :: lines, old, heads(:)
   logical                                             :: found, markdown, header
   integer(I4P)                                        :: unit

   iostat = 0_I4P ; iomsg = ''
   if (allocated(fields)) then
      used = fields
   else
      allocate(used(0))
   endif
   markdown = table_md .or. self%table_markdown
   call split_using(spec, heads)
   header = any(used%name_count() > 0_I4P)
   if (markdown) header = header .or. title_column >= 0_I4P .or. self%autotitle == 'columnhead' .or. &
                          self%column_headers .or. head_skipped
   header = header .or. data%header_row
   if (has_table_if) then
      call data%table_lines(used, set_index, every, header, self%table_sep, is_datablock(self%table_file), lines, &
                            condition=table_if, markdown=markdown, titles=heads, host=self)
   else
      call data%table_lines(used, set_index, every, header, self%table_sep, is_datablock(self%table_file), lines, &
                            markdown=markdown, titles=heads, host=self)
   endif
   if (is_datablock(self%table_file)) then
      call self%symbols%string_of(self%table_file, old, found)
      if (.not. found) old = ''
      call self%symbols%set_string(self%table_file, old//lines)
   elseif (len(lines) == 0) then
      return
   elseif (self%table_file == '-') then
      write(output_unit, '(A)') lines(1:len(lines) - 1)
   else
      open(newunit=unit, file=self%table_file, position='append', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('set table: cannot write "'//self%table_file//'"', iostat, iomsg)
         return
      endif
      write(unit, '(A)') lines(1:len(lines) - 1)
      close(unit)
   endif
   endsubroutine script_table_item

   function script_item_arrow_style(self, tokens, i, arrow_var, heads, item_head, item_head_fixed, item_head_system, &
                                    line, iostat, iomsg) result(ok)
   !< `as N` or `arrowstyle N` of vectors and arrows.
   class(script_state),           intent(inout) :: self
   type(token_object),            intent(in)    :: tokens(:)
   integer(I4P),                  intent(inout) :: i
   logical,                       intent(inout) :: arrow_var, item_head_fixed
   character(len=:), allocatable, intent(inout) :: heads
   real(R8P),                     intent(inout) :: item_head(2)
   character(len=9),              intent(inout) :: item_head_system
   type(line_style_object),       intent(inout) :: line
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   logical                                      :: ok
   integer(I4P)                                 :: n, j

   ok = .false. ; iostat = 0_I4P ; iomsg = ''
   if (i < size(tokens, kind=I4P)) then
      if (tokens(i + 1_I4P)%text == 'variable' .or. tokens(i + 1_I4P)%text == 'var') then
         i = i + 1_I4P ; arrow_var = .true. ; ok = .true. ; return
      endif
   endif
   if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
   ok = .true.
   if (.not. allocated(self%arrow_styles)) return
   do j = 1_I4P, size(self%arrow_styles, kind=I4P)
      if (self%arrow_styles(j)%tag /= n) cycle
      associate(style => self%arrow_styles(j))
         heads = heads//' '//trim(merge('nohead  ', 'head    ', style%head == 0_I4P))
         if (style%head == 2_I4P) heads = heads//' backhead'
         if (style%head == 3_I4P) heads = heads//' heads'
         if (any(trim(style%fill) == ['filled  ', 'noborder'])) then
            heads = heads//' filled'
         else
            heads = heads//' nofilled'
         endif
         item_head = 0.0_R8P
         item_head_fixed = style%fixed
         if (style%length > 0.0_R8P) then
            item_head = [style%length, style%angle]
            item_head_system = style%length_system
         endif
         if (allocated(style%color)) then
            if (len(style%color) > 0) line%lc = style%color
         endif
         line%lw = style%lw
      endassociate
      exit
   enddo
   endfunction script_item_arrow_style

   subroutine script_mark_last(self, label_axis, spider_group, keyentry, line, label_col, keyed, label_col2, &
                               labels2, label_axis2, ellipse_units, item_uncounted, item_noauto, item_mask, &
                               surface_item, point_sizes, point_types, hypertext, keyentry_blank, with_given, &
                               keyentry_text, auto_title, plain_item, is_function, title_at, title_justify, title_xy, &
                               point_tc, item_font)
   !< Annotate the series just added to the active panel with tic labels, point intervals, keyentry and font state.
   class(script_state),           intent(inout) :: self
   character(len=2),              intent(in)    :: label_axis, label_axis2, ellipse_units
   integer(I4P),                  intent(in)    :: spider_group, label_col, label_col2, title_at, title_justify
   logical,                       intent(in)    :: keyentry, keyed, item_uncounted, item_noauto, item_mask
   logical,                       intent(in)    :: surface_item, hypertext, keyentry_blank, with_given
   logical,                       intent(in)    :: auto_title, plain_item, is_function
   type(line_style_object),       intent(in)    :: line
   character(len=:), allocatable, intent(in)    :: labels2(:), point_tc
   character(len=*),              intent(in)    :: keyentry_text
   real(R8P),        allocatable, intent(in)    :: point_sizes(:)
   integer(I4P),     allocatable, intent(in)    :: point_types(:)
   real(R8P),                     intent(in)    :: title_xy(2)
   type(font_object),             intent(in)    :: item_font
   integer(I4P)                                 :: last, kpt

   associate(panel => self%figure%panels(self%figure%current))
      last = size(panel%series, kind=I4P)
      if (last < 1_I4P) return
      panel%series(last)%label_axis = label_axis
      if (panel%series(last)%style%with == WITH_SPIDERPLOT) then
         panel%series(last)%spider_group = spider_group
         panel%series(last)%spider_key = keyentry
         if (allocated(line%lc)) then
            if (len(line%lc) > 0) then
               if (line%lc(1:1) /= '*') panel%series(last)%spider_color = line%lc
            endif
         endif
         if (allocated(line%lw)) panel%series(last)%spider_lw = line%lw
      endif
      panel%series(last)%blank_ticks = label_col > 0_I4P .and. .not. keyed
      if (label_col2 > 0_I4P .and. allocated(labels2)) then
         if (size(labels2) == size(panel%series(last)%x)) then
            panel%series(last)%label_axis2 = label_axis2
            allocate(panel%series(last)%xlabels2(size(labels2)))
            panel%series(last)%xlabels2 = labels2
         endif
      endif
      if (panel%series(last)%style%pointtype < 0_I4P) then
         select case (panel%series(last)%style%with)
         case (WITH_POINTS, WITH_LINESPOINTS, WITH_YERRORBARS, WITH_XERRORBARS, WITH_XYERRORBARS, &
               WITH_YERRORLINES, WITH_XERRORLINES, WITH_XYERRORLINES)
            kpt = last + panel%color_shift
            if (line%ptdef > 0_I4P) kpt = line%ptdef
            panel%series(last)%style%pointtype = modulo(kpt - 1_I4P, 15_I4P) + 1_I4P
         case (WITH_LABELS)
            panel%series(last)%style%pointtype = 1_I4P
         endselect
      endif
      if (allocated(line%pi)) panel%series(last)%pointinterval = line%pi
      if (allocated(line%pn)) panel%series(last)%pointnumber = line%pn
      panel%series(last)%ellipse_units = ellipse_units
      if (keyentry .or. item_uncounted) panel%color_shift = panel%color_shift - 1_I4P
      panel%series(last)%noautoscale = item_noauto
      panel%series(last)%masked = item_mask
      panel%series(last)%key_blank = panel%series(last)%key_blank .or. panel%series(last)%style%with == WITH_MASK
      panel%series(last)%key_mid_palette = surface_item
      panel%series(last)%crisp = surface_item
      if (allocated(point_sizes)) then
         if (size(point_sizes) == size(panel%series(last)%x)) panel%series(last)%point_sizes = point_sizes
      endif
      if (allocated(point_types)) then
         if (size(point_types) == size(panel%series(last)%x)) panel%series(last)%point_types = point_types
      endif
      panel%series(last)%hypertext = hypertext
      if (panel%series(last)%style%with == WITH_LABELS .and. allocated(line%lc)) then
         if (len(line%lc) > 0) then
            if (line%lc(1:1) /= '*') panel%series(last)%point_color = line%lc
         endif
      endif
      if (keyentry_blank .or. (keyentry .and. .not. with_given)) panel%series(last)%style%color = 'none'
      if (len(keyentry_text) > 0) panel%series(last)%key_text = keyentry_text
      panel%series(last)%gnuplot_sample = .true.
      panel%series(last)%title_plain = auto_title .or. plain_item
      panel%series(last)%title_auto = auto_title
      if (auto_title .and. self%term_name == 'cairolatex' .and. allocated(panel%series(last)%title)) &
         panel%series(last)%title = latex_title(panel%series(last)%title, is_function)
      panel%series(last)%title_at = title_at
      panel%series(last)%title_justify = title_justify
      panel%series(last)%title_xy = title_xy
      if (allocated(line%pt_char)) panel%series(last)%style%point_char = line%pt_char
      if (allocated(point_tc) .and. panel%series(last)%style%with /= WITH_LABELS) &
         panel%series(last)%text_color = point_tc
      panel%series(last)%font = item_font
   endassociate
   endsubroutine script_mark_last

   function script_bins_option(self, tokens, i, word, is_function, written, filter, binned, nbins, binrange, &
                               binwidth, binavg, iostat, iomsg) result(ok)
   !< Parse `bins[=N]`, `binrange [LO:HI]`, `binwidth=W`, `binvalue=sum|avg` option.
   class(script_state),           intent(inout) :: self
   type(token_object),            intent(in)    :: tokens(:)
   integer(I4P),                  intent(inout) :: i, nbins
   character(len=*),              intent(in)    :: word, written, filter
   logical,                       intent(in)    :: is_function
   logical,                       intent(inout) :: binned, binavg
   real(R8P),                     intent(inout) :: binrange(2), binwidth
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   logical                                      :: ok
   character(len=:), allocatable                :: text, name, message, piece
   real(R8P)                                    :: v
   integer(I4P)                                 :: colon, status, e

   ok = .false. ; iostat = 0_I4P ; iomsg = ''
   if (is_function) then
      call fail('plot: bins apply to data files, not to the function "'//written//'"', iostat, iomsg)
      return
   endif
   name = word
   if (index(word, '=') > 0) name = word(1:index(word, '=') - 1)
   if (name /= 'bins' .and. .not. binned) then
      call fail('plot: '//name//' follows bins', iostat, iomsg)
      return
   endif
   select case (name)
   case ('bins')
      if (len(filter) > 0) then
         call fail('plot: bins and smooth '//filter//': not both', iostat, iomsg)
         return
      endif
      binned = .true.
      if (index(word, '=') == 0) then
         if (i >= size(tokens, kind=I4P)) then
            ok = .true. ; return
         endif
         if (index(tokens(i + 1_I4P)%text, '=') /= 1) then
            ok = .true. ; return
         endif
      endif
      if (.not. value_text(tokens, word, i, text, iostat, iomsg)) return
      if (verify(text, '0123456789+-') /= 0 .or. scan(text, '0123456789') == 0 .or. len(text) > 9) then
         call fail('plot: bins=N needs an integer, found "'//text//'"', iostat, iomsg)
         return
      endif
      read(text, *) nbins
      if (nbins <= 0_I4P) nbins = self%samples
   case ('binrange')
      if (i >= size(tokens, kind=I4P)) then
         call fail('plot: binrange needs [LO:HI]', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
      text = tokens(i)%text
      colon = index(text, ':', kind=I4P)
      if (tokens(i)%kind /= TOKEN_RANGE .or. colon == 0_I4P) then
         call fail('plot: binrange needs [LO:HI]', iostat, iomsg)
         return
      endif
      do e = 1_I4P, 2_I4P
         if (e == 1_I4P) then
            piece = trim(adjustl(text(1:colon - 1_I4P)))
         else
            piece = trim(adjustl(text(colon + 1_I4P:)))
         endif
         if (.not. to_number(piece, binrange(e))) then
            status = 1_I4P
            if (len(piece) > 0) call self%symbols%constant(piece, binrange(e), status, message, host=self)
            if (status /= 0_I4P) then
               call fail('plot: binrange needs two numbers, found "['//text//']"', iostat, iomsg)
               return
            endif
         endif
      enddo
   case ('binwidth')
      if (.not. value_text(tokens, word, i, text, iostat, iomsg)) return
      if (.not. to_number(text, v)) then
         call fail('plot: binwidth=W needs a number, found "'//text//'"', iostat, iomsg)
         return
      endif
      if (.not. v > 0.0_R8P) then
         call fail('plot: binwidth must be positive', iostat, iomsg)
         return
      endif
      binwidth = v
   case default
      if (.not. (keyword(name, 'binvalue', 6_I4P))) then
         call fail('plot: unsupported option "'//word//'"', iostat, iomsg)
         return
      endif
      if (.not. value_text(tokens, word, i, text, iostat, iomsg)) return
      if (text /= 'sum' .and. text /= 'avg') then
         call fail('plot: expecting binvalue={sum|avg}', iostat, iomsg)
         return
      endif
      binavg = text == 'avg'
   endselect
   ok = .true.
   endfunction script_bins_option

   function value_text(toks, word, i, text, iostat, iomsg) result(ok)
   type(token_object),            intent(in)    :: toks(:)
   character(len=*),              intent(in)    :: word
   integer(I4P),                  intent(inout) :: i
   character(len=:), allocatable, intent(out)   :: text
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   logical                                      :: ok

   ok = .false. ; text = '' ; iostat = 0_I4P ; iomsg = ''
   if (index(word, '=') > 0) then
      text = word(index(word, '=') + 1:)
   elseif (i < size(toks, kind=I4P)) then
      if (index(toks(i + 1_I4P)%text, '=') == 1) then
         i = i + 1_I4P ; text = toks(i)%text(2:)
      endif
   endif
   if (len(text) == 0 .and. i < size(toks, kind=I4P)) then
      if (index(word, '=') > 0 .or. toks(i)%text == '=') then
         i = i + 1_I4P ; text = toks(i)%text
      endif
   endif
   if (len(text) == 0) then
      call fail('plot: '//word//' needs =VALUE', iostat, iomsg)
      return
   endif
   ok = .true.
   endfunction value_text

   subroutine script_image_item(self, data, fields, set_index, every, with, file, is_matrix, nonuniform, has_title, &
                                text, first_pos, last_pos, title_last_pos, written, quote, shown_spec, using, title, &
                                item_smooth, iostat, iomsg)
   !< An image/rgbimage/rgbalpha item from a matrix file or regular grid `using` columns.
   class(script_state),                  intent(inout) :: self
   type(datafile_object),                intent(in)    :: data
   type(expression_object), allocatable, intent(inout) :: fields(:)
   integer(I4P),                         intent(in)    :: set_index, every(6), first_pos, last_pos, title_last_pos
   character(len=*),                     intent(in)    :: with, file, text, written, shown_spec, using
   character(len=1),                     intent(in)    :: quote
   logical,                              intent(in)    :: is_matrix, nonuniform, has_title, item_smooth
   character(len=:),        allocatable, intent(inout) :: title
   integer(I4P),                         intent(out)   :: iostat
   character(len=:),        allocatable, intent(out)   :: iomsg
   real(R8P),               allocatable                :: points(:,:), z(:,:), sub(:,:), xs(:), ys(:)
   character(len=:),        allocatable                :: problem

   iostat = 0_I4P ; iomsg = ''
   if (.not. has_title .and. self%autotitle == 'file') then
      call item_auto_title(text, first_pos, last_pos, title_last_pos, written, quote, shown_spec, using, title)
   endif
   if (is_matrix) then
      if (allocated(fields)) then
         call fail('plot: a matrix item takes no using', iostat, iomsg) ; return
      endif
      call data%matrix(set_index, z, problem)
      if (len(problem) > 0) then
         call fail('plot: '//problem//' in "'//file//'"', iostat, iomsg) ; return
      endif
      if (size(z) == 0) then
         call fail('plot: no values in "'//file//'"', iostat, iomsg) ; return
      endif
      if (nonuniform) then
         if (size(z, 1) < 2 .or. size(z, 2) < 2) then
            call fail('plot: a nonuniform matrix needs its x row, its y column and values in "'//file//'"', &
                      iostat, iomsg)
            return
         endif
         xs = z(2:, 1) ; ys = z(1, 2:)
         if (.not. (even(xs) .and. even(ys))) then
            call fail('plot: image of a nonuniform matrix: evenly spaced x and y increasing are expected (the '// &
                      'pixels of uneven ones are not supported)', iostat, iomsg)
            return
         endif
         call self%figure%image(z(2:, 2:), xs, ys, title=title, smooth=item_smooth)
         return
      endif
      if (any(every /= [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P])) then
         call matrix_every(z, every, sub, xs, ys)
         if (size(sub) == 0) then
            call fail('plot: every leaves no values of "'//file//'"', iostat, iomsg) ; return
         endif
         call self%figure%image(sub, xs, ys, title=title, smooth=item_smooth)
         return
      endif
      call self%figure%image(z, title=title, smooth=item_smooth)
      return
   endif
   if (with /= 'image') then
      call script_rgb_item(self, data, fields, set_index, every, with, file, title, iostat, iomsg)
      return
   endif
   if (.not. allocated(fields)) fields = plain_columns([1_I4P, 2_I4P, 3_I4P])
   if (size(fields) /= 3) then
      call fail('plot: image needs using x:y:z (or a matrix file)', iostat, iomsg) ; return
   endif
   call data%table(fields, set_index, every, points, host=self)
   call regular_grid(points(:, 1), points(:, 2), points(:, 3), xs, ys, z, problem)
   if (len(problem) > 0) then
      call fail('plot: image of "'//file//'": '//problem, iostat, iomsg) ; return
   endif
   call self%figure%image(z, xs, ys, title=title, smooth=item_smooth)
   endsubroutine script_image_item

   pure function even(v) result(yes)
   real(R8P), intent(in) :: v(:)
   logical               :: yes
   real(R8P)             :: step

   yes = .true.
   if (size(v) < 2) return
   step = v(2) - v(1)
   yes = step > 0.0_R8P .and. all(abs((v(2:) - v(:size(v) - 1)) - step) <= 1.0e-9_R8P * abs(step) * size(v))
   endfunction even

   subroutine script_rgb_item(self, data, fields, set_index, every, with, file, title, iostat, iomsg)
   !< An `rgbimage` (`x:y:r:g:b`) or `rgbalpha` (`x:y:r:g:b:a`) item on a regular grid.
   class(script_state),                  intent(inout) :: self
   type(datafile_object),                intent(in)    :: data
   type(expression_object), allocatable, intent(inout) :: fields(:)
   integer(I4P),                         intent(in)    :: set_index, every(6)
   character(len=*),                     intent(in)    :: with, file, title
   integer(I4P),                         intent(out)   :: iostat
   character(len=:),        allocatable, intent(out)   :: iomsg
   real(R8P),               allocatable                :: points(:,:), unpacked(:,:), c(:,:,:), z(:,:), xs(:), ys(:)
   character(len=:),        allocatable                :: problem
   integer(I4P)                                        :: m, k, r
   integer(I8P)                                        :: argb
   integer(I8P), parameter                             :: MASK32 = 4294967295_I8P

   iostat = 0_I4P ; iomsg = ''
   m = merge(4_I4P, 3_I4P, with == 'rgbalpha')
   if (.not. allocated(fields)) fields = plain_columns([(k, k = 1_I4P, m + 2_I4P)])
   if (size(fields) /= m + 2_I4P .and. size(fields) /= 3) then
      call fail('plot: '//with//' needs using x:y:r:g:b'//trim(merge(':a', '  ', m == 4_I4P))//' or x:y:argb', &
                iostat, iomsg)
      return
   endif
   call data%table(fields, set_index, every, points, host=self)
   if (size(fields) == 3) then
      allocate(unpacked(size(points, 1), 6))
      unpacked(:, 1:2) = points(:, 1:2)
      do r = 1_I4P, size(points, 1, kind=I4P)
         if (.not. ieee_is_finite(points(r, 3))) then
            unpacked(r, 3:6) = points(r, 3)
            cycle
         endif
         argb = iand(int(points(r, 3), I8P), MASK32)
         unpacked(r, 3) = real(iand(shiftr(argb, 16), 255_I8P), R8P)
         unpacked(r, 4) = real(iand(shiftr(argb, 8), 255_I8P), R8P)
         unpacked(r, 5) = real(iand(argb, 255_I8P), R8P)
         unpacked(r, 6) = real(255_I8P - iand(shiftr(argb, 24), 255_I8P), R8P)
      enddo
      unpacked(:, 3:6) = unpacked(:, 3:6) * (self%rgbmax / 255.0_R8P)
      points = unpacked
   endif
   do k = 1_I4P, m
      call regular_grid(points(:, 1), points(:, 2), points(:, 2_I4P + k) * (255.0_R8P / self%rgbmax), xs, ys, z, &
                        problem)
      if (len(problem) > 0) then
         call fail('plot: '//with//' of "'//file//'": '//problem, iostat, iomsg) ; return
      endif
      if (k == 1_I4P) then
         allocate(c(4, size(z, 1), size(z, 2)))
         c(4, :, :) = 255.0_R8P
      endif
      c(k, :, :) = z
   enddo
   call self%figure%rgbimage(c(1, :, :), c(2, :, :), c(3, :, :), xs, ys, title=title, alpha=c(4, :, :))
   endsubroutine script_rgb_item
endmodule foresight_script_splot
