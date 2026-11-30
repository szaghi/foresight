!< foresight Markdown test: BARUCH, the Markdown parser and writer foresight depends on, under foresight's flags.
program foresight_markdown_test
!< foresight Markdown test: BARUCH, the Markdown parser and writer foresight depends on, under foresight's flags.
!<
!< 1. The smoke test of the dependency (szaghi/foresight#8, step 1.1): a GFM table parsed with the table extension has
!<    one table of two columns, aligned none and right, and the tree writer writes it back byte for byte.
!< 2. The Fortran oracle of the Markdown goldens (step 2.1): BARUCH reads `src/tests/goldens/table_markdown_{1..4}.md`
!<    (written by `set table ... markdown` and `with table markdown`, check 303 of foresight_script_test) into the
!<    tables, column alignments, cell texts and titles (the paragraph right before a table) that
!<    `src/js/markdown_tables_test.js` expects from markdown-it: what the goldens mean, independent of their bytes.
!< 3. foresight_markdown (step 2.2): seven hazard texts (Markdown syntax, a `|`) as a title and as cells read back by
!<    BARUCH as the same texts, and the four goldens rebuilt through it byte for byte.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use baruch, only : markdown_document, markdown_options, gfm_table_extension, NODE_GFM_TABLE, NODE_PARAGRAPH, &
                   NODE_TEXT, NODE_CODE, SLOT_GFM_TABLE_COLUMNS, SLOT_GFM_CELL_ALIGN, GFM_ALIGN_NONE,         &
                   GFM_ALIGN_RIGHT, BARUCH_OK
use foresight_markdown, only : caption_html, markdown_builder
use penf, only : I4P

implicit none
character,    parameter   :: LF = achar(10)                                                !< Line feed.
character(*), parameter   :: SMOKE = '| a | b |'//LF//'| --- | --: |'//LF//'| 1 | 2 |'//LF !< The smoke table.
character(*), parameter   :: GOLDENS = 'src/tests/goldens/table_markdown_' !< The goldens, but their number.
logical                   :: test_passed(8)                                !< Per-check outcome.
type(markdown_options)    :: options                                       !< CommonMark and GFM tables.
integer(I4P)              :: tables                                        !< Tables read.
integer(I4P)              :: columns                                       !< Their columns.
integer(I4P)              :: right                                         !< Right-aligned columns.
integer(I4P)              :: none                                          !< Columns of no alignment.
integer(I4P)              :: cells                                         !< Cells read.
integer(I4P)              :: titles                                        !< Titles read.
character(48), allocatable :: want(:)                                      !< Expected cells, row by row.

test_passed = .false.
call options%register(gfm_table_extension())
call smoke_test
tables = 0_I4P
columns = 0_I4P
right = 0_I4P
none = 0_I4P
cells = 0_I4P
titles = 0_I4P
! the expectations of src/js/markdown_tables_test.js, cells row by row (the header first)
test_passed(3) = .true.
want = [character(48) :: 'x', 'y', '0', '0.000', '0.5', '0.250', '1', '1.000']
call table(1_I4P, 1_I4P, 'x squared', 'rr', want)
want = [character(48) :: 'x', 'y', '0', '1.000', '0.5', '0.500', '1', '0.000']
call table(1_I4P, 2_I4P, '', 'rr', want)
want = [character(48) :: '2', '($3*1e3)', '32', '12', '64', '3.1', '128', '0.79']
call table(2_I4P, 1_I4P, '', 'rr', want)
want = [character(48) :: 'case', 'error', "(sprintf('%d|%d', $2, 2*$2))", 'coarse', '0.012', '32|64', &
        'medium', '0.0031', '64|128', 'fine', '0.00079', '128|256']
call table(3_I4P, 1_I4P, '', 'nrn', want)
want = [character(48) :: 'x', 'y', 'label', '32 K', '0.012', 'coarse', '64 K', '0.0031', 'medium', &
        '128 K', '0.00079', 'fine']
call table(4_I4P, 1_I4P, 'Runs', 'rrn', want)
! each golden holds exactly the tables expected
test_passed(4) = count_tables(1_I4P) == 2_I4P .and. count_tables(2_I4P) == 1_I4P .and. &
                 count_tables(3_I4P) == 1_I4P .and. count_tables(4_I4P) == 1_I4P
write(output_unit, '(I0,A,I0,A,I0,A,I0,A,I0,A,I0,A)') tables, ' tables, ', columns, ' columns (', right, ' right, ', &
   none, ' none), ', cells, ' cells, ', titles, ' titles'
test_passed(5) = tables == 5_I4P .and. columns == 12_I4P .and. right == 9_I4P .and. none == 3_I4P .and. &
                 cells == 48_I4P .and. titles == 2_I4P
call hazards
call rebuild
call caption
write(output_unit, '(A,8L2)') 'foresight_markdown checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   subroutine smoke_test()
   !< The smoke test: one table of two columns, aligned none and right, written back byte for byte.
   type(markdown_document)   :: doc      !< The document.
   character(:), allocatable :: markdown !< The document written back.
   character(:), allocatable :: errmsg   !< Message.
   integer(I4P)              :: t        !< The table.
   integer(I4P)              :: c        !< A cell of its header.
   integer(I4P)              :: stat     !< Status.

   call doc%load(SMOKE)
   call options%parse(doc)
   t = doc%first_child(doc%root())
   test_passed(1) = t /= 0_I4P .and. doc%children_number(doc%root()) == 1_I4P
   if (test_passed(1)) test_passed(1) = doc%node_kind(t) == NODE_GFM_TABLE .and. &
                                        doc%int_slot(t, SLOT_GFM_TABLE_COLUMNS) == 2_I4P
   if (test_passed(1)) then
      c = doc%first_child(doc%first_child(t))
      test_passed(1) = doc%int_slot(c, SLOT_GFM_CELL_ALIGN) == GFM_ALIGN_NONE .and. &
                       doc%int_slot(doc%next_sibling(c), SLOT_GFM_CELL_ALIGN) == GFM_ALIGN_RIGHT
   endif
   call options%write_markdown(doc, markdown, stat=stat, errmsg=errmsg)
   test_passed(2) = stat == BARUCH_OK
   if (test_passed(2)) test_passed(2) = markdown == SMOKE
   if (.not. test_passed(2)) write(error_unit, '(A)') 'smoke: written back: '//markdown
   endsubroutine smoke_test

   subroutine table(golden, k, title, align, expected)
   !< Check the k-th table of a golden: its title (the paragraph right before it, '' for none), its alignments
   !< (`r` right, `n` none, one letter per column) and its cells, row by row; count what was read.
   integer(I4P), intent(in) :: golden      !< Golden number.
   integer(I4P), intent(in) :: k           !< Table of the golden.
   character(*), intent(in) :: title       !< Expected title.
   character(*), intent(in) :: align       !< Expected alignments.
   character(*), intent(in) :: expected(:) !< Expected cells.
   type(markdown_document)  :: doc         !< The golden.
   character(:), allocatable :: got        !< A text read.
   integer(I4P)             :: t           !< The table.
   integer(I4P)             :: before      !< The block before it.
   integer(I4P)             :: r, c        !< A row, a cell.
   integer(I4P)             :: n, j        !< Cells read, a column.
   integer(I4P)             :: stat        !< Status.
   logical                  :: ok          !< The table is as expected.

   call load(golden, doc, stat)
   t = nth_table(doc, k, before)
   ok = stat == BARUCH_OK .and. t /= 0_I4P
   if (ok) then
      tables = tables + 1_I4P
      got = ''
      if (before /= 0_I4P) then
         if (doc%node_kind(before) == NODE_PARAGRAPH) got = text(doc, before)
      endif
      if (len(got) > 0) titles = titles + 1_I4P
      if (got /= title) call fail(golden, k, 'title "'//got//'"')
      ok = doc%int_slot(t, SLOT_GFM_TABLE_COLUMNS) == len(align)
      if (.not. ok) call fail(golden, k, 'columns')
   endif
   if (ok) then
      columns = columns + len(align, I4P)
      c = doc%first_child(doc%first_child(t))
      do j = 1_I4P, len(align, I4P)
         select case (doc%int_slot(c, SLOT_GFM_CELL_ALIGN))
         case (GFM_ALIGN_RIGHT)
            right = right + 1_I4P
            if (align(j:j) /= 'r') call fail(golden, k, 'alignment of a column')
         case (GFM_ALIGN_NONE)
            none = none + 1_I4P
            if (align(j:j) /= 'n') call fail(golden, k, 'alignment of a column')
         case default
            call fail(golden, k, 'alignment of a column')
         endselect
         c = doc%next_sibling(c)
      enddo
      n = 0_I4P
      r = doc%first_child(t)
      do while (r /= 0_I4P)
         c = doc%first_child(r)
         do while (c /= 0_I4P)
            n = n + 1_I4P
            got = text(doc, c)
            if (n > size(expected, kind=I4P)) then
               call fail(golden, k, 'a cell more: "'//got//'"')
            elseif (got /= trim(expected(n))) then
               call fail(golden, k, 'cell '//trim(expected(n))//' read as "'//got//'"')
            endif
            c = doc%next_sibling(c)
         enddo
         r = doc%next_sibling(r)
      enddo
      cells = cells + n
      if (n /= size(expected, kind=I4P)) call fail(golden, k, 'cells number')
   else
      call fail(golden, k, 'no such table')
   endif
   endsubroutine table

   subroutine load(golden, doc, stat)
   !< Load and parse a golden.
   integer(I4P),            intent(in)    :: golden !< Golden number.
   type(markdown_document), intent(inout) :: doc    !< Document.
   integer(I4P),            intent(out)   :: stat   !< Status.
   character(1)                           :: digit  !< The golden's number.
   character(:), allocatable              :: errmsg !< Message.

   write(digit, '(I1)') golden
   call doc%load_file(GOLDENS//digit//'.md', stat=stat, errmsg=errmsg)
   if (stat /= BARUCH_OK) then
      write(error_unit, '(A)') 'cannot load '//GOLDENS//digit//'.md: '//errmsg
      return
   endif
   call options%parse(doc)
   endsubroutine load

   function nth_table(doc, k, before) result(t)
   !< The k-th table among the document's top-level blocks (0 if none), and the block before it (0 if none).
   type(markdown_document), intent(in)  :: doc    !< Document.
   integer(I4P),            intent(in)  :: k      !< Table wanted.
   integer(I4P),            intent(out) :: before !< The block before it.
   integer(I4P)                         :: t      !< The table.
   integer(I4P)                         :: b, m   !< A block, tables met.

   t = 0_I4P
   before = 0_I4P
   m = 0_I4P
   b = doc%first_child(doc%root())
   do while (b /= 0_I4P)
      if (doc%node_kind(b) == NODE_GFM_TABLE) then
         m = m + 1_I4P
         if (m == k) then
            t = b
            return
         endif
      endif
      before = b
      b = doc%next_sibling(b)
   enddo
   before = 0_I4P
   endfunction nth_table

   function count_tables(golden) result(m)
   !< The number of tables of a golden.
   integer(I4P), intent(in) :: golden !< Golden number.
   integer(I4P)             :: m      !< Tables.
   type(markdown_document)  :: doc    !< The golden.
   integer(I4P)             :: b      !< A block.
   integer(I4P)             :: stat   !< Status.

   m = -1_I4P
   call load(golden, doc, stat)
   if (stat /= BARUCH_OK) return
   m = 0_I4P
   b = doc%first_child(doc%root())
   do while (b /= 0_I4P)
      if (doc%node_kind(b) == NODE_GFM_TABLE) m = m + 1_I4P
      b = doc%next_sibling(b)
   enddo
   endfunction count_tables

   function text(doc, node) result(s)
   !< The text of a block or cell: its text nodes and code spans in order, emphasis and links walked through.
   type(markdown_document), intent(in) :: doc  !< Document.
   integer(I4P),            intent(in) :: node !< Block or cell.
   character(:), allocatable           :: s    !< Its text.
   integer(I4P)                        :: n    !< A node inside it.

   s = ''
   n = doc%first_child(node)
   do while (n /= 0_I4P)
      if (doc%node_kind(n) == NODE_TEXT .or. doc%node_kind(n) == NODE_CODE) s = s//doc%literal(n)
      if (doc%first_child(n) /= 0_I4P) then
         n = doc%first_child(n)
         cycle
      endif
      do while (n /= node)
         if (doc%next_sibling(n) /= 0_I4P) exit
         n = doc%parent(n)
      enddo
      if (n == node) exit
      n = doc%next_sibling(n)
   enddo
   endfunction text

   subroutine hazards()
   !< Each hazard text, as a paragraph and as a table's header and body cell, reads back as itself.
   character(16), parameter  :: HAZARD(7) = [character(16) :: '*fast* run', '# 1', '1. coarse', '`x`', '<b>b</b>', &
                                             '[a](b)', 'a|b']
   type(markdown_builder)    :: md    !< The builder.
   type(markdown_document)   :: doc   !< Its Markdown read back.
   character(16)             :: row(2) !< A row.
   integer(I4P)              :: k, good !< Counter, texts read back.
   integer(I4P)              :: b, t, c !< A block, the table, a cell.

   good = 0_I4P
   do k = 1_I4P, size(HAZARD, kind=I4P)
      call md%reset()
      call md%paragraph(trim(HAZARD(k)))
      row(1) = HAZARD(k)
      row(2) = '1'
      call md%begin_table(row, [.false., .true.])
      call md%row(row)
      call doc%load(md%markdown())
      call options%parse(doc)
      b = doc%first_child(doc%root())
      if (doc%children_number(doc%root()) /= 2_I4P) then
         write(error_unit, '(A)') 'hazard "'//trim(HAZARD(k))//'": blocks: '//md%markdown()
         cycle
      endif
      t = doc%next_sibling(b)
      if (doc%node_kind(b) /= NODE_PARAGRAPH .or. doc%node_kind(t) /= NODE_GFM_TABLE) then
         write(error_unit, '(A)') 'hazard "'//trim(HAZARD(k))//'": kinds: '//md%markdown()
         cycle
      endif
      c = doc%first_child(doc%first_child(t))
      if (text(doc, b) == trim(HAZARD(k)) .and. text(doc, c) == trim(HAZARD(k)) .and. &
          text(doc, doc%first_child(doc%next_sibling(doc%first_child(t)))) == trim(HAZARD(k))) then
         good = good + 1_I4P
      else
         write(error_unit, '(A)') 'hazard "'//trim(HAZARD(k))//'" read back as "'//text(doc, b)//'", "'// &
                                  text(doc, c)//'": '//md%markdown()
      endif
   enddo
   write(output_unit, '(I0,A,I0,A)') good, '/', size(HAZARD), ' hazard texts round trip'
   test_passed(6) = good == size(HAZARD, kind=I4P)
   endsubroutine hazards

   subroutine rebuild()
   !< The four goldens rebuilt through foresight_markdown, byte for byte.
   type(markdown_builder)    :: md      !< The builder.
   character(48)             :: r2(2)   !< A row of two cells.
   character(48)             :: r3(3)   !< A row of three cells.
   integer(I4P)              :: same    !< Goldens rebuilt equal.

   same = 0_I4P
   call md%reset()
   call md%paragraph('x squared')
   r2 = [character(48) :: 'x', 'y']
   call md%begin_table(r2, [.true., .true.])
   r2 = [character(48) :: '0', '0.000']
   call md%row(r2)
   r2 = [character(48) :: '0.5', '0.250']
   call md%row(r2)
   r2 = [character(48) :: '1', '1.000']
   call md%row(r2)
   r2 = [character(48) :: 'x', 'y']
   call md%begin_table(r2, [.true., .true.])
   r2 = [character(48) :: '0', '1.000']
   call md%row(r2)
   r2 = [character(48) :: '0.5', '0.500']
   call md%row(r2)
   r2 = [character(48) :: '1', '0.000']
   call md%row(r2)
   if (same_as(1_I4P, md%markdown())) same = same + 1_I4P
   call md%reset()
   r2 = [character(48) :: '2', '($3*1e3)']
   call md%begin_table(r2, [.true., .true.])
   r2 = [character(48) :: '32', '12']
   call md%row(r2)
   r2 = [character(48) :: '64', '3.1']
   call md%row(r2)
   r2 = [character(48) :: '128', '0.79']
   call md%row(r2)
   if (same_as(2_I4P, md%markdown())) same = same + 1_I4P
   call md%reset()
   r3 = [character(48) :: 'case', 'error', "(sprintf('%d|%d', $2, 2*$2))"]
   call md%begin_table(r3, [.false., .true., .false.])
   r3 = [character(48) :: 'coarse', '0.012', '32|64']
   call md%row(r3)
   r3 = [character(48) :: 'medium', '0.0031', '64|128']
   call md%row(r3)
   r3 = [character(48) :: 'fine', '0.00079', '128|256']
   call md%row(r3)
   if (same_as(3_I4P, md%markdown())) same = same + 1_I4P
   call md%reset()
   call md%paragraph('Runs')
   r3 = [character(48) :: 'x', 'y', 'label']
   call md%begin_table(r3, [.true., .true., .false.])
   r3 = [character(48) :: '32 K', '0.012', 'coarse']
   call md%row(r3)
   r3 = [character(48) :: '64 K', '0.0031', 'medium']
   call md%row(r3)
   r3 = [character(48) :: '128 K', '0.00079', 'fine']
   call md%row(r3)
   if (same_as(4_I4P, md%markdown())) same = same + 1_I4P
   write(output_unit, '(I0,A)') same, '/4 goldens rebuilt byte for byte'
   test_passed(7) = same == 4_I4P
   endsubroutine rebuild

   subroutine caption()
   !< caption_html (#10 step 3.1): emphasis and a link rendered; raw HTML shown as text; a `javascript:` link without
   !< its destination.
   character(:), allocatable :: html !< A caption rendered.

   html = caption_html('A *damped* oscillation, see [F1](#f1).')
   test_passed(8) = index(html, '<em>damped</em>') > 0 .and. index(html, '<a href="#f1">F1</a>') > 0
   ! a line opening with <script> is an HTML block: shown as its text
   html = caption_html('<script>alert(1)</script>')
   test_passed(8) = test_passed(8) .and. index(html, '<script') == 0 .and. index(html, '&lt;script&gt;') > 0
   if (.not. test_passed(8)) write(error_unit, '(A)') 'caption_html: '//html
   ! raw inline HTML shown as its text, a javascript: link without its destination
   html = caption_html('see [x](javascript:void) and <b>b</b>')
   test_passed(8) = test_passed(8) .and. index(html, 'href="javascript') == 0 .and. index(html, '>x</a>') > 0 .and. &
                    index(html, '<b>') == 0 .and. index(html, '&lt;b&gt;') > 0
   if (.not. test_passed(8)) write(error_unit, '(A)') 'caption_html: '//html
   test_passed(8) = test_passed(8) .and. len(caption_html('')) == 0
   endsubroutine caption

   function same_as(golden, markdown) result(same)
   !< A golden's bytes equal a Markdown text (the differences printed).
   integer(I4P), intent(in) :: golden   !< Golden number.
   character(*), intent(in) :: markdown !< Markdown.
   logical                  :: same     !< Equal.
   character(1)             :: digit    !< The golden's number.
   character(:), allocatable :: bytes   !< The golden's bytes.
   integer(I4P)             :: u, n     !< Unit, size.

   write(digit, '(I1)') golden
   open(newunit=u, file=GOLDENS//digit//'.md', access='stream', form='unformatted', action='read')
   inquire(unit=u, size=n)
   allocate(character(n) :: bytes)
   read(u) bytes
   close(u)
   same = bytes == markdown .and. len(bytes) == len(markdown)
   if (.not. same) write(error_unit, '(A)') 'table_markdown_'//digit//'.md rebuilt as:'//achar(10)//markdown
   endfunction same_as

   subroutine fail(golden, k, what)
   !< Record a difference from the expectations.
   integer(I4P), intent(in) :: golden !< Golden number.
   integer(I4P), intent(in) :: k      !< Table of the golden.
   character(*), intent(in) :: what   !< What differs.

   test_passed(3) = .false.
   write(error_unit, '(A,I0,A,I0,A)') 'table_markdown_', golden, '.md, table ', k, ': '//what
   endsubroutine fail
endprogram foresight_markdown_test
