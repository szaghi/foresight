!< foresight Markdown test: BARUCH, the Markdown parser and writer foresight depends on, under foresight's flags.
program foresight_markdown_test
!< foresight Markdown test: BARUCH, the Markdown parser and writer foresight depends on, under foresight's flags.
!<
!< The smoke test of the dependency (szaghi/foresight#8, step 1.1): a GFM table parsed with the table extension has one
!< table of two columns, aligned none and right, and the tree writer writes it back byte for byte.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use baruch, only : markdown_document, markdown_options, gfm_table_extension, NODE_GFM_TABLE, SLOT_GFM_TABLE_COLUMNS, &
                   SLOT_GFM_CELL_ALIGN, GFM_ALIGN_NONE, GFM_ALIGN_RIGHT, BARUCH_OK
use penf, only : I4P

implicit none
character, parameter :: LF = achar(10)                                          !< Line feed.
character(*), parameter :: SMOKE = '| a | b |'//LF//'| --- | --: |'//LF//'| 1 | 2 |'//LF !< The smoke table.
logical                   :: test_passed(3) !< Per-check outcome.
type(markdown_document)   :: doc            !< The document.
type(markdown_options)    :: options        !< CommonMark and GFM tables.
character(:), allocatable :: markdown       !< The document written back.
character(:), allocatable :: errmsg         !< Message.
integer(I4P)              :: table          !< The table.
integer(I4P)              :: cell           !< A cell of its header.
integer(I4P)              :: stat           !< Status.

test_passed = .false.
call options%register(gfm_table_extension())
call doc%load(SMOKE)
call options%parse(doc)
table = doc%first_child(doc%root())
test_passed(1) = table /= 0_I4P .and. doc%children_number(doc%root()) == 1_I4P
if (test_passed(1)) test_passed(1) = doc%node_kind(table) == NODE_GFM_TABLE .and. &
                                     doc%int_slot(table, SLOT_GFM_TABLE_COLUMNS) == 2_I4P
if (test_passed(1)) then
   cell = doc%first_child(doc%first_child(table))
   test_passed(2) = doc%int_slot(cell, SLOT_GFM_CELL_ALIGN) == GFM_ALIGN_NONE .and. &
                    doc%int_slot(doc%next_sibling(cell), SLOT_GFM_CELL_ALIGN) == GFM_ALIGN_RIGHT
endif
call options%write_markdown(doc, markdown, stat=stat, errmsg=errmsg)
test_passed(3) = stat == BARUCH_OK
if (test_passed(3)) test_passed(3) = markdown == SMOKE
if (.not. test_passed(3)) write(error_unit, '(A)') 'written back: '//markdown
write(output_unit, '(A,3L2)') 'foresight_markdown checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1
endprogram foresight_markdown_test
