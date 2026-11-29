!> Submodule implementing full Derived-Type I/O (DTIO): formatted and
!> length-prefixed unformatted read/write for `string_t`.
submodule (string_type) string_io
  implicit none

  integer, parameter :: CHUNK_SIZE = 256

contains

  pure function escape_namelist(s) result(out)
    character(len=*), intent(in)  :: s
    character(len=:), allocatable :: out
    integer                       :: i, n, nquotes, pos

    n = len(s)
    nquotes = 0
    do i = 1, n
      if (s(i:i) == '"') nquotes = nquotes + 1
    end do

    allocate(character(len=n + nquotes + 2) :: out)
    out(1:1) = '"'
    pos = 2
    do i = 1, n
      if (s(i:i) == '"') then
        out(pos:pos + 1) = '""'
        pos = pos + 2
      else
        out(pos:pos) = s(i:i)
        pos = pos + 1
      end if
    end do
    out(pos:pos) = '"'
  end function escape_namelist

  module subroutine write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(string_t), intent(in)     :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    character(len=:), allocatable   :: val
    character(len=64)               :: fmt_str

    val = raw_value(dtv)
    iostat = 0

    if (len(iotype) >= 2) then
      if (iotype(1:2) == 'DT' .and. size(v_list) >= 1) then
        if (v_list(1) > 0) then
          write(fmt_str, '(a,i0,a)') '(a', v_list(1), ')'
          write(unit, fmt_str, iostat=iostat, iomsg=iomsg) val
          return
        end if
      end if
    end if

    if (iotype == 'NAMELIST') then
      write(unit, '(a)', iostat=iostat, iomsg=iomsg) escape_namelist(val)
    else
      write(unit, '(a)', iostat=iostat, iomsg=iomsg) val
    end if
  end subroutine write_formatted

  module subroutine read_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(string_t), intent(inout)  :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    character(len=CHUNK_SIZE)       :: chunk
    character(len=4096)             :: lbuf
    character(len=:), allocatable   :: buf
    character(len=256)              :: local_msg
    character(len=64)               :: fmt_str
    character(len=1)                :: ch
    integer                         :: ios, nchunk

    iostat = 0

    ! Explicit DT with width specifier: DT(w)
    if (len(iotype) >= 2) then
      if (iotype(1:2) == 'DT' .and. size(v_list) >= 1) then
        if (v_list(1) > 0) then
          allocate(character(len=v_list(1)) :: buf)
          write(fmt_str, '(a,i0,a)') '(a', v_list(1), ')'
          read(unit, fmt_str, iostat=iostat, iomsg=iomsg) buf
          if (iostat == 0) then
            dtv%value_ = buf
          else
            dtv%value_ = ''
          end if
          return
        end if
      end if
    end if

    ! List-directed or namelist read: read single list-directed token
    if (iotype == 'LISTDIRECTED' .or. iotype == 'NAMELIST') then
      lbuf = ''
      read(unit, *, iostat=iostat, iomsg=iomsg) lbuf
      if (iostat == 0) then
        dtv%value_ = trim(lbuf)
      else
        dtv%value_ = ''
      end if
      return
    end if

    ! Explicit DT without width: child I/O is non-advancing per Fortran 2008.
    ! Read characters into CHUNK_SIZE batches until EOR/EOF.
    ! Use a local iomsg buffer so dummy `iomsg` is never modified when returning `iostat = 0`
    ! (required by Fortran 2008 section 9.6.4.8.3 and enforced at runtime by Intel ifx).
    buf = ''
    nchunk = 0
    local_msg = ''
    do
      read(unit, '(a1)', iostat=ios, iomsg=local_msg) ch
      if (ios == 0) then
        nchunk = nchunk + 1
        chunk(nchunk:nchunk) = ch
        if (nchunk == CHUNK_SIZE) then
          buf = buf // chunk
          nchunk = 0
        end if
      else if (is_iostat_eor(ios)) then
        if (nchunk > 0) buf = buf // chunk(1:nchunk)
        iostat = 0
        exit
      else if (is_iostat_end(ios)) then
        if (nchunk > 0) buf = buf // chunk(1:nchunk)
        if (len(buf) > 0) then
          iostat = 0
        else
          iostat = ios
          iomsg = trim(local_msg)
        end if
        exit
      else
        if (nchunk > 0) buf = buf // chunk(1:nchunk)
        iostat = ios
        iomsg = trim(local_msg)
        exit
      end if
    end do

    dtv%value_ = buf
  end subroutine read_formatted

  module subroutine write_unformatted(dtv, unit, iostat, iomsg)
    class(string_t), intent(in)     :: dtv
    integer, intent(in)             :: unit
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    integer(i8)                     :: n

    n = int(raw_len(dtv), kind=i8)
    write(unit, iostat=iostat, iomsg=iomsg) n
    if (iostat == 0 .and. n > 0_i8) then
      write(unit, iostat=iostat, iomsg=iomsg) dtv%value_
    end if
  end subroutine write_unformatted

  module subroutine read_unformatted(dtv, unit, iostat, iomsg)
    class(string_t), intent(inout)  :: dtv
    integer, intent(in)             :: unit
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    integer(i8)                     :: n

    read(unit, iostat=iostat, iomsg=iomsg) n
    if (iostat /= 0) return

    if (n < 0_i8) then
      iostat = 1
      iomsg = 'Invalid negative length in unformatted string_t record'
      dtv%value_ = ''
      return
    end if

    if (allocated(dtv%value_)) deallocate(dtv%value_)
    allocate(character(len=int(n)) :: dtv%value_)
    if (n > 0_i8) then
      read(unit, iostat=iostat, iomsg=iomsg) dtv%value_
    end if
  end subroutine read_unformatted

end submodule string_io
