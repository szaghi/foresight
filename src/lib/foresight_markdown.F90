!< foresight_markdown: foresight's Markdown written through BARUCH's tree writer (paragraphs and GFM tables).
module foresight_markdown
!< foresight_markdown: foresight's Markdown written through BARUCH's tree writer (paragraphs and GFM tables).
!<
!< `set table ... markdown` and `with table markdown` build their output with a `markdown_builder`: a paragraph (a
!< series title), then a GFM table (a header, one alignment per column, rows of cells), as BARUCH nodes; `markdown`
!< returns the Markdown BARUCH's writer makes of them, as a `character` (the writers append it to a file, print it or
!< store it in a datablock). Titles and cells are **text**: BARUCH escapes them where reading back would change them
!< (szaghi/foresight#8 D1, D2), so `*fast* run` reads back as those characters and `1. coarse` stays a paragraph. The
!< Markdown ends with a blank line: a paragraph appended right after a table would otherwise be read as its row.
!< Internal to the library: `use foresight` does not export it (#8 D7).
use baruch, only : markdown_document, markdown_options, gfm_table_extension, NODE_PARAGRAPH, NODE_TEXT,           &
                   NODE_GFM_TABLE, NODE_GFM_TABLE_ROW, NODE_GFM_TABLE_CELL, SLOT_GFM_TABLE_COLUMNS,              &
                   SLOT_GFM_ROW_HEADER, SLOT_GFM_CELL_ALIGN, GFM_ALIGN_NONE, GFM_ALIGN_RIGHT, BARUCH_OK
use penf, only : I4P

implicit none
private
public :: markdown_builder

character, parameter :: LF = achar(10) !< Line feed.

type :: markdown_builder
   !< Markdown blocks built as a BARUCH tree, written as a `character`.
   private
   type(markdown_document)   :: doc               !< The blocks.
   type(markdown_options)    :: options           !< CommonMark and GFM tables.
   integer(I4P)              :: table = 0_I4P     !< The open table, 0 if none.
   integer(I4P), allocatable :: align(:)          !< Its columns' alignments.
   logical                   :: ready = .false.   !< Options and kinds set.
   contains
      procedure, pass(self) :: reset       !< Forget the blocks added.
      procedure, pass(self) :: paragraph   !< Add a paragraph of text.
      procedure, pass(self) :: begin_table !< Add a table: its header and the alignment of its columns.
      procedure, pass(self) :: row         !< Add a row to the table.
      procedure, pass(self) :: begin_table_fields !< Add a table, its header as fields joined by a separator.
      procedure, pass(self) :: row_fields  !< Add a row to the table, its cells as fields joined by a separator.
      procedure, pass(self) :: markdown    !< Return the Markdown of the blocks added.
endtype markdown_builder

contains
   subroutine reset(self)
   !< Forget the blocks added: an empty builder (no empty structure constructor: nvfortran 26.9's fort1 fails on them,
   !< szaghi/foresight#3).
   class(markdown_builder), intent(inout) :: self !< Builder.

   call self%doc%destroy()
   self%table = 0_I4P
   if (self%ready) call self%options%register_kinds(self%doc)
   endsubroutine reset

   subroutine paragraph(self, text)
   !< Add a paragraph of text (ends the table, if any).
   class(markdown_builder), intent(inout) :: self !< Builder.
   character(*),            intent(in)    :: text !< Text.
   integer(I4P)                           :: p    !< The paragraph.

   call prepare(self)
   self%table = 0_I4P
   p = self%doc%new_node(NODE_PARAGRAPH)
   call self%doc%append_child(self%doc%root(), p)
   call append_text(self, p, text)
   endsubroutine paragraph

   subroutine begin_table(self, header, right)
   !< Add a table: the header's cells and, for each column, whether it is right-aligned (numbers, `--:`) or not
   !< aligned (`---`).
   class(markdown_builder), intent(inout) :: self      !< Builder.
   character(*),            intent(in)    :: header(:) !< The header's cells.
   logical,                 intent(in)    :: right(:)  !< Right-aligned columns.

   call prepare(self)
   self%table = self%doc%new_node(NODE_GFM_TABLE)
   call self%doc%append_child(self%doc%root(), self%table)
   call self%doc%set_int_slot(self%table, SLOT_GFM_TABLE_COLUMNS, size(header, kind=I4P))
   ! allocated first: ifx 2026.2 -check all does not allocate on assignment from an elemental merge of scalars
   ! ("attempt to assign a scalar to an unallocated allocatable array")
   if (allocated(self%align)) deallocate(self%align)
   allocate(self%align(size(right)))
   self%align = merge(GFM_ALIGN_RIGHT, GFM_ALIGN_NONE, right)
   call add_row(self, header, .true.)
   endsubroutine begin_table

   subroutine row(self, cells)
   !< Add a row to the open table: as many cells as its header (the missing ones empty, the extra ones dropped).
   class(markdown_builder), intent(inout) :: self     !< Builder.
   character(*),            intent(in)    :: cells(:) !< Cells.

   if (self%table == 0_I4P) return
   call add_row(self, cells, .false.)
   endsubroutine row

   subroutine begin_table_fields(self, header, separator, right)
   !< Add a table whose header's cells are `header`'s fields joined by `separator`.
   class(markdown_builder), intent(inout) :: self      !< Builder.
   character(*),            intent(in)    :: header    !< The header's cells, joined.
   character(1),            intent(in)    :: separator !< Their separator.
   logical,                 intent(in)    :: right(:)  !< Right-aligned columns.
   character(:), allocatable              :: cells(:)  !< The cells.

   call split_fields(header, separator, cells)
   call self%begin_table(cells, right)
   endsubroutine begin_table_fields

   subroutine row_fields(self, fields, separator)
   !< Add a row whose cells are `fields` joined by `separator`.
   class(markdown_builder), intent(inout) :: self      !< Builder.
   character(*),            intent(in)    :: fields    !< The cells, joined.
   character(1),            intent(in)    :: separator !< Their separator.
   character(:), allocatable              :: cells(:)  !< The cells.

   call split_fields(fields, separator, cells)
   call self%row(cells)
   endsubroutine row_fields

   function markdown(self) result(md)
   !< Return the Markdown of the blocks added, ending with a blank line ('' if none).
   class(markdown_builder), intent(in) :: self   !< Builder.
   character(:), allocatable           :: md     !< Markdown.
   integer(I4P)                        :: stat   !< Status.

   md = ''
   if (.not. self%ready) return
   call self%options%write_markdown(self%doc, md, stat=stat)
   if (stat /= BARUCH_OK) return
   if (len(md) > 0) md = md//LF
   endfunction markdown

   ! private
   subroutine prepare(self)
   !< Register the GFM table extension and its kinds, once.
   class(markdown_builder), intent(inout) :: self !< Builder.

   if (self%ready) return
   call self%options%register(gfm_table_extension())
   call self%options%register_kinds(self%doc)
   self%ready = .true.
   endsubroutine prepare

   subroutine add_row(self, cells, header)
   !< Add a row of cells to the open table, one per column.
   class(markdown_builder), intent(inout) :: self     !< Builder.
   character(*),            intent(in)    :: cells(:) !< Cells.
   logical,                 intent(in)    :: header   !< The header row.
   integer(I4P)                           :: r, c     !< The row, a cell.
   integer(I4P)                           :: k        !< Column.

   r = self%doc%new_node(NODE_GFM_TABLE_ROW)
   call self%doc%append_child(self%table, r)
   call self%doc%set_int_slot(r, SLOT_GFM_ROW_HEADER, merge(1_I4P, 0_I4P, header))
   do k = 1_I4P, size(self%align, kind=I4P)
      c = self%doc%new_node(NODE_GFM_TABLE_CELL)
      call self%doc%append_child(r, c)
      call self%doc%set_int_slot(c, SLOT_GFM_CELL_ALIGN, self%align(k))
      if (k <= size(cells, kind=I4P)) call append_text(self, c, trim(adjustl(cells(k))))
   enddo
   endsubroutine add_row

   pure subroutine split_fields(fields, separator, cells)
   !< Fields joined by a separator, as an array of cells (trimmed when added).
   character(*),              intent(in)  :: fields    !< Fields.
   character(1),              intent(in)  :: separator !< Their separator.
   character(:), allocatable, intent(out) :: cells(:)  !< Cells.
   integer(I4P)                           :: n, w      !< Cells, the widest.
   integer(I4P)                           :: from, c   !< First character of a field, a character.
   integer(I4P)                           :: k         !< Cell counter.

   ! two passes, the count and width then the cells: no character array grown (nvfortran 26.9, szaghi/foresight#3)
   n = 0_I4P
   w = 0_I4P
   from = 1_I4P
   do c = 1_I4P, len(fields, kind=I4P) + 1_I4P
      if (c <= len(fields, kind=I4P)) then
         if (fields(c:c) /= separator) cycle
      endif
      n = n + 1_I4P
      w = max(w, c - from)
      from = c + 1_I4P
   enddo
   allocate(character(len=w) :: cells(n))
   k = 0_I4P
   from = 1_I4P
   do c = 1_I4P, len(fields, kind=I4P) + 1_I4P
      if (c <= len(fields, kind=I4P)) then
         if (fields(c:c) /= separator) cycle
      endif
      k = k + 1_I4P
      cells(k) = fields(from:c - 1_I4P)
      from = c + 1_I4P
   enddo
   endsubroutine split_fields

   subroutine append_text(self, parent, text)
   !< Append a text node to a block or cell, nothing for an empty text.
   class(markdown_builder), intent(inout) :: self   !< Builder.
   integer(I4P),            intent(in)    :: parent !< Block or cell.
   character(*),            intent(in)    :: text   !< Text.
   integer(I4P)                           :: t      !< The text node.

   if (len(text) == 0) return
   t = self%doc%new_node(NODE_TEXT)
   call self%doc%set_literal(t, text)
   call self%doc%append_child(parent, t)
   endsubroutine append_text
endmodule foresight_markdown
