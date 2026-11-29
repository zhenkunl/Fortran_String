!> Submodule implementing text inspection, slicing, transformation, search,
!> replace, split, join, and in-place mutation methods for `string_t`.
submodule (string_type) string_methods
  implicit none

contains

  !--- Basic inspection & extraction ---

  module pure function get_string_value(self) result(string_value)
    class(string_t), intent(in)   :: self
    character(len=:), allocatable :: string_value

    string_value = raw_value(self)
  end function get_string_value

  module elemental function len_string(self) result(length)
    class(string_t), intent(in) :: self
    integer                     :: length

    length = raw_len(self)
  end function len_string

  module elemental function len_trim_string(self) result(length)
    class(string_t), intent(in) :: self
    integer                     :: length

    if (allocated(self%value_)) then
      length = len_trim(self%value_)
    else
      length = 0
    end if
  end function len_trim_string

  !--- Trimming, stripping & alignment ---

  module elemental function trim_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res

    res%value_ = trim(raw_value(self))
  end function trim_string

  module elemental function adjustl_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res

    res%value_ = adjustl(raw_value(self))
  end function adjustl_string

  module elemental function adjustr_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res

    res%value_ = adjustr(raw_value(self))
  end function adjustr_string

  module elemental function strip_char(self, chars) result(res)
    class(string_t), intent(in)            :: self
    character(len=*), intent(in), optional :: chars
    type(string_t)                         :: res
    character(len=:), allocatable          :: val, cset
    integer                                :: n, i, j

    val = raw_value(self)
    n = len(val)
    if (n == 0) then
      res%value_ = ''
      return
    end if

    if (present(chars)) then
      cset = chars
    else
      cset = WHITESPACE_CHARS
    end if

    if (len(cset) == 0) then
      res%value_ = val
      return
    end if

    i = verify(val, cset)
    if (i == 0) then
      res%value_ = ''
    else
      j = verify(val, cset, back=.true.)
      res%value_ = val(i:j)
    end if
  end function strip_char

  module elemental function strip_str(self, chars) result(res)
    class(string_t), intent(in) :: self
    class(string_t), intent(in) :: chars
    type(string_t)              :: res

    res = strip_char(self, raw_value(chars))
  end function strip_str

  module elemental function lstrip_char(self, chars) result(res)
    class(string_t), intent(in)            :: self
    character(len=*), intent(in), optional :: chars
    type(string_t)                         :: res
    character(len=:), allocatable          :: val, cset
    integer                                :: n, i

    val = raw_value(self)
    n = len(val)
    if (n == 0) then
      res%value_ = ''
      return
    end if

    if (present(chars)) then
      cset = chars
    else
      cset = WHITESPACE_CHARS
    end if

    if (len(cset) == 0) then
      res%value_ = val
      return
    end if

    i = verify(val, cset)
    if (i == 0) then
      res%value_ = ''
    else
      res%value_ = val(i:n)
    end if
  end function lstrip_char

  module elemental function lstrip_str(self, chars) result(res)
    class(string_t), intent(in) :: self
    class(string_t), intent(in) :: chars
    type(string_t)              :: res

    res = lstrip_char(self, raw_value(chars))
  end function lstrip_str

  module elemental function rstrip_char(self, chars) result(res)
    class(string_t), intent(in)            :: self
    character(len=*), intent(in), optional :: chars
    type(string_t)                         :: res
    character(len=:), allocatable          :: val, cset
    integer                                :: n, j

    val = raw_value(self)
    n = len(val)
    if (n == 0) then
      res%value_ = ''
      return
    end if

    if (present(chars)) then
      cset = chars
    else
      cset = WHITESPACE_CHARS
    end if

    if (len(cset) == 0) then
      res%value_ = val
      return
    end if

    j = verify(val, cset, back=.true.)
    if (j == 0) then
      res%value_ = ''
    else
      res%value_ = val(1:j)
    end if
  end function rstrip_char

  module elemental function rstrip_str(self, chars) result(res)
    class(string_t), intent(in) :: self
    class(string_t), intent(in) :: chars
    type(string_t)              :: res

    res = rstrip_char(self, raw_value(chars))
  end function rstrip_str

  module elemental function ljust_string(self, width, fillchar) result(res)
    class(string_t), intent(in)            :: self
    integer, intent(in)                    :: width
    character(len=*), intent(in), optional :: fillchar
    type(string_t)                         :: res
    character(len=:), allocatable          :: val
    character(len=1)                       :: fc
    integer                                :: n

    val = raw_value(self)
    n = len(val)
    if (width <= n) then
      res%value_ = val
      return
    end if

    fc = ' '
    if (present(fillchar)) then
      if (len(fillchar) >= 1) fc = fillchar(1:1)
    end if
    res%value_ = val // repeat(fc, width - n)
  end function ljust_string

  module elemental function rjust_string(self, width, fillchar) result(res)
    class(string_t), intent(in)            :: self
    integer, intent(in)                    :: width
    character(len=*), intent(in), optional :: fillchar
    type(string_t)                         :: res
    character(len=:), allocatable          :: val
    character(len=1)                       :: fc
    integer                                :: n

    val = raw_value(self)
    n = len(val)
    if (width <= n) then
      res%value_ = val
      return
    end if

    fc = ' '
    if (present(fillchar)) then
      if (len(fillchar) >= 1) fc = fillchar(1:1)
    end if
    res%value_ = repeat(fc, width - n) // val
  end function rjust_string

  module elemental function center_string(self, width, fillchar) result(res)
    class(string_t), intent(in)            :: self
    integer, intent(in)                    :: width
    character(len=*), intent(in), optional :: fillchar
    type(string_t)                         :: res
    character(len=:), allocatable          :: val
    character(len=1)                       :: fc
    integer                                :: n, pad, left_pad, right_pad

    val = raw_value(self)
    n = len(val)
    if (width <= n) then
      res%value_ = val
      return
    end if

    fc = ' '
    if (present(fillchar)) then
      if (len(fillchar) >= 1) fc = fillchar(1:1)
    end if

    pad = width - n
    left_pad = pad / 2
    right_pad = pad - left_pad
    res%value_ = repeat(fc, left_pad) // val // repeat(fc, right_pad)
  end function center_string

  !--- Case & transformation ---

  module elemental function reverse_string(self) result(res)
    class(string_t), intent(in)   :: self
    type(string_t)                :: res
    character(len=:), allocatable :: val
    integer                       :: i, n

    val = raw_value(self)
    n = len(val)
    allocate(character(len=n) :: res%value_)
    do i = 1, n
      res%value_(n - i + 1:n - i + 1) = val(i:i)
    end do
  end function reverse_string

  module elemental function to_lower_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res
    integer                     :: i, n

    res%value_ = raw_value(self)
    n = len(res%value_)
    do i = 1, n
      select case (res%value_(i:i))
      case ('A':'Z')
        res%value_(i:i) = achar(iachar(res%value_(i:i)) + 32)
      case default
      end select
    end do
  end function to_lower_string

  module elemental function to_upper_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res
    integer                     :: i, n

    res%value_ = raw_value(self)
    n = len(res%value_)
    do i = 1, n
      select case (res%value_(i:i))
      case ('a':'z')
        res%value_(i:i) = achar(iachar(res%value_(i:i)) - 32)
      case default
      end select
    end do
  end function to_upper_string

  module elemental function capitalize_string(self) result(res)
    class(string_t), intent(in) :: self
    type(string_t)              :: res

    res = to_lower_string(self)
    if (len(res%value_) >= 1) then
      select case (res%value_(1:1))
      case ('a':'z')
        res%value_(1:1) = achar(iachar(res%value_(1:1)) - 32)
      case default
      end select
    end if
  end function capitalize_string

  module elemental function repeat_string(self, ncopies) result(res)
    class(string_t), intent(in) :: self
    integer, intent(in)         :: ncopies
    type(string_t)              :: res

    if (ncopies <= 0 .or. raw_len(self) == 0) then
      res%value_ = ''
    else
      res%value_ = repeat(self%value_, ncopies)
    end if
  end function repeat_string

  !--- Indexing & slicing ---

  module elemental function string_at(self, idx) result(res)
    class(string_t), intent(in) :: self
    integer, intent(in)         :: idx
    type(string_t)              :: res
    integer                     :: n, pos

    n = raw_len(self)
    if (n == 0) then
      res%value_ = ''
      return
    end if

    if (idx < 0) then
      pos = n + 1 + idx
    else
      pos = idx
    end if

    if (pos < 1 .or. pos > n) then
      res%value_ = ''
    else
      res%value_ = self%value_(pos:pos)
    end if
  end function string_at

  module elemental function string_slice(self, start, end, step) result(res)
    class(string_t), intent(in)   :: self
    integer, intent(in), optional :: start
    integer, intent(in), optional :: end
    integer, intent(in), optional :: step
    type(string_t)                :: res
    integer                       :: n, s, e, st, cnt, k, pos

    n = raw_len(self)
    st = 1
    if (present(step)) st = step

    if (n == 0 .or. st == 0) then
      res%value_ = ''
      return
    end if

    if (st > 0) then
      if (present(start)) then
        if (start < 0) then
          s = n + 1 + start
        else
          s = start
        end if
      else
        s = 1
      end if

      if (present(end)) then
        if (end < 0) then
          e = n + 1 + end
        else
          e = end
        end if
      else
        e = n
      end if

      s = max(1, s)
      e = min(n, e)
      if (s > n .or. e < 1 .or. s > e) then
        res%value_ = ''
        return
      end if

      cnt = (e - s) / st + 1
      allocate(character(len=cnt) :: res%value_)
      do k = 1, cnt
        pos = s + (k - 1) * st
        res%value_(k:k) = self%value_(pos:pos)
      end do
    else
      if (present(start)) then
        if (start < 0) then
          s = n + 1 + start
        else
          s = start
        end if
      else
        s = n
      end if

      if (present(end)) then
        if (end < 0) then
          e = n + 1 + end
        else
          e = end
        end if
      else
        e = 1
      end if

      s = min(n, s)
      e = max(1, e)
      if (s < 1 .or. e > n .or. s < e) then
        res%value_ = ''
        return
      end if

      cnt = (s - e) / (-st) + 1
      allocate(character(len=cnt) :: res%value_)
      do k = 1, cnt
        pos = s + (k - 1) * st
        res%value_(k:k) = self%value_(pos:pos)
      end do
    end if
  end function string_slice

  !--- Search & match ---

  module elemental function count_char(self, substring) result(number)
    class(string_t), intent(in)  :: self
    character(len=*), intent(in) :: substring
    integer                      :: number
    integer                      :: n, m, pos, idx

    number = 0
    n = raw_len(self)
    m = len(substring)
    if (m == 0 .or. m > n) return

    pos = 1
    do while (pos <= n - m + 1)
      idx = index(self%value_(pos:), substring)
      if (idx == 0) exit
      number = number + 1
      pos = pos + idx + m - 1
    end do
  end function count_char

  module elemental function count_str(self, substring) result(number)
    class(string_t), intent(in) :: self
    class(string_t), intent(in) :: substring
    integer                     :: number

    number = count_char(self, raw_value(substring))
  end function count_str

  module elemental function index_char(self, substring, back) result(idx)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: substring
    logical, intent(in), optional :: back
    integer                       :: idx

    if (present(back)) then
      idx = index(raw_value(self), substring, back=back)
    else
      idx = index(raw_value(self), substring)
    end if
  end function index_char

  module elemental function index_str(self, substring, back) result(idx)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: substring
    logical, intent(in), optional :: back
    integer                       :: idx

    idx = index_char(self, raw_value(substring), back=back)
  end function index_str

  module elemental function contains_char(self, substring) result(res)
    class(string_t), intent(in)  :: self
    character(len=*), intent(in) :: substring
    logical                      :: res

    if (len(substring) == 0) then
      res = .true.
    else
      res = (index(raw_value(self), substring) > 0)
    end if
  end function contains_char

  module elemental function contains_str(self, substring) result(res)
    class(string_t), intent(in) :: self
    class(string_t), intent(in) :: substring
    logical                     :: res

    res = contains_char(self, raw_value(substring))
  end function contains_str

  module elemental function scan_char(self, set, back) result(idx)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: set
    logical, intent(in), optional :: back
    integer                       :: idx

    if (present(back)) then
      idx = scan(raw_value(self), set, back=back)
    else
      idx = scan(raw_value(self), set)
    end if
  end function scan_char

  module elemental function scan_str(self, set, back) result(idx)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: set
    logical, intent(in), optional :: back
    integer                       :: idx

    idx = scan_char(self, raw_value(set), back=back)
  end function scan_str

  module elemental function verify_char(self, set, back) result(idx)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: set
    logical, intent(in), optional :: back
    integer                       :: idx

    if (present(back)) then
      idx = verify(raw_value(self), set, back=back)
    else
      idx = verify(raw_value(self), set)
    end if
  end function verify_char

  module elemental function verify_str(self, set, back) result(idx)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: set
    logical, intent(in), optional :: back
    integer                       :: idx

    idx = verify_char(self, raw_value(set), back=back)
  end function verify_str

  module elemental function starts_with_char(self, prefix, start, end) result(res)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: prefix
    integer, intent(in), optional :: start
    integer, intent(in), optional :: end
    logical                       :: res
    integer                       :: n, m, s, e
    logical                       :: valid

    n = raw_len(self)
    m = len(prefix)

    if (m == 0) then
      if (.not. present(start) .and. .not. present(end)) then
        res = .true.
      else
        call normalize_bounds(n, start, end, s, e, valid)
        res = valid
      end if
      return
    end if

    call normalize_bounds(n, start, end, s, e, valid)
    if (.not. valid .or. (e - s + 1) < m) then
      res = .false.
      return
    end if

    res = (self%value_(s:s + m - 1) == prefix)
  end function starts_with_char

  module elemental function starts_with_str(self, prefix, start, end) result(res)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: prefix
    integer, intent(in), optional :: start
    integer, intent(in), optional :: end
    logical                       :: res

    res = starts_with_char(self, raw_value(prefix), start=start, end=end)
  end function starts_with_str

  module elemental function ends_with_char(self, suffix, start, end) result(res)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: suffix
    integer, intent(in), optional :: start
    integer, intent(in), optional :: end
    logical                       :: res
    integer                       :: n, m, s, e
    logical                       :: valid

    n = raw_len(self)
    m = len(suffix)

    if (m == 0) then
      if (.not. present(start) .and. .not. present(end)) then
        res = .true.
      else
        call normalize_bounds(n, start, end, s, e, valid)
        res = valid
      end if
      return
    end if

    call normalize_bounds(n, start, end, s, e, valid)
    if (.not. valid .or. (e - s + 1) < m) then
      res = .false.
      return
    end if

    res = (self%value_(e - m + 1:e) == suffix)
  end function ends_with_char

  module elemental function ends_with_str(self, suffix, start, end) result(res)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: suffix
    integer, intent(in), optional :: start
    integer, intent(in), optional :: end
    logical                       :: res

    res = ends_with_char(self, raw_value(suffix), start=start, end=end)
  end function ends_with_str

  !--- Replace ---

  module elemental function replace_cc(self, old, new, count) result(res)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: old
    character(len=*), intent(in)  :: new
    integer, intent(in), optional :: count
    type(string_t)                :: res
    integer                       :: n, m_old, m_new, limit, matches
    integer                       :: pos, idx, out_len, out_pos, seg_len, done

    n = raw_len(self)
    m_old = len(old)
    m_new = len(new)
    limit = -1
    if (present(count)) limit = count

    if (n == 0 .or. m_old == 0 .or. m_old > n .or. limit == 0) then
      res%value_ = raw_value(self)
      return
    end if

    ! Pass 1: count replacements up to limit
    matches = 0
    pos = 1
    do while (pos <= n - m_old + 1)
      if (limit >= 0 .and. matches >= limit) exit
      idx = index(self%value_(pos:), old)
      if (idx == 0) exit
      matches = matches + 1
      pos = pos + idx + m_old - 1
    end do

    if (matches == 0) then
      res%value_ = self%value_
      return
    end if

    ! Pass 2: build output in a single allocation
    out_len = n + matches * (m_new - m_old)
    allocate(character(len=out_len) :: res%value_)

    pos = 1
    out_pos = 1
    done = 0
    do while (done < matches)
      idx = index(self%value_(pos:), old)
      seg_len = idx - 1
      if (seg_len > 0) then
        res%value_(out_pos:out_pos + seg_len - 1) = self%value_(pos:pos + seg_len - 1)
        out_pos = out_pos + seg_len
      end if
      if (m_new > 0) then
        res%value_(out_pos:out_pos + m_new - 1) = new
        out_pos = out_pos + m_new
      end if
      pos = pos + idx + m_old - 1
      done = done + 1
    end do

    if (pos <= n) then
      res%value_(out_pos:out_len) = self%value_(pos:n)
    end if
  end function replace_cc

  module elemental function replace_cs(self, old, new, count) result(res)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: old
    class(string_t), intent(in)   :: new
    integer, intent(in), optional :: count
    type(string_t)                :: res

    res = replace_cc(self, old, raw_value(new), count=count)
  end function replace_cs

  module elemental function replace_sc(self, old, new, count) result(res)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: old
    character(len=*), intent(in)  :: new
    integer, intent(in), optional :: count
    type(string_t)                :: res

    res = replace_cc(self, raw_value(old), new, count=count)
  end function replace_sc

  module elemental function replace_ss(self, old, new, count) result(res)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: old
    class(string_t), intent(in)   :: new
    integer, intent(in), optional :: count
    type(string_t)                :: res

    res = replace_cc(self, raw_value(old), raw_value(new), count=count)
  end function replace_ss

  !--- Split & join ---

  module pure function split_char(self, sep, maxsplit) result(tokens)
    class(string_t), intent(in)            :: self
    character(len=*), intent(in), optional :: sep
    integer, intent(in), optional          :: maxsplit
    type(string_t), allocatable            :: tokens(:)
    character(len=:), allocatable          :: val
    integer                                :: n, m, limit, ntok, k, pos, tok_start, idx, splits

    val = raw_value(self)
    n = len(val)
    limit = -1
    if (present(maxsplit)) limit = maxsplit

    if (.not. present(sep)) then
      ! Whitespace splitting (Python str.split() semantics)
      ntok = 0
      pos = 1
      splits = 0
      do while (pos <= n)
        do while (pos <= n)
          if (index(WHITESPACE_CHARS, val(pos:pos)) == 0) exit
          pos = pos + 1
        end do
        if (pos > n) exit
        ntok = ntok + 1
        if (limit >= 0 .and. splits >= limit) exit
        do while (pos <= n)
          if (index(WHITESPACE_CHARS, val(pos:pos)) /= 0) exit
          pos = pos + 1
        end do
        splits = splits + 1
      end do

      allocate(tokens(ntok))
      if (ntok == 0) return

      pos = 1
      splits = 0
      do k = 1, ntok
        do while (pos <= n)
          if (index(WHITESPACE_CHARS, val(pos:pos)) == 0) exit
          pos = pos + 1
        end do
        tok_start = pos
        if (limit >= 0 .and. splits >= limit) then
          ! Remainder up to end (strip trailing whitespace? Python keeps remainder stripped of leading ws)
          tokens(k)%value_ = val(tok_start:n)
          exit
        end if
        do while (pos <= n)
          if (index(WHITESPACE_CHARS, val(pos:pos)) /= 0) exit
          pos = pos + 1
        end do
        tokens(k)%value_ = val(tok_start:pos - 1)
        splits = splits + 1
      end do
      return
    end if

    ! Explicit separator splitting
    m = len(sep)
    if (m == 0 .or. limit == 0) then
      allocate(tokens(1))
      tokens(1)%value_ = val
      return
    end if

    splits = 0
    pos = 1
    do while (pos <= n - m + 1)
      if (limit >= 0 .and. splits >= limit) exit
      idx = index(val(pos:), sep)
      if (idx == 0) exit
      splits = splits + 1
      pos = pos + idx + m - 1
    end do

    ntok = splits + 1
    allocate(tokens(ntok))
    pos = 1
    do k = 1, splits
      idx = index(val(pos:), sep)
      tokens(k)%value_ = val(pos:pos + idx - 2)
      pos = pos + idx + m - 1
    end do
    tokens(ntok)%value_ = val(pos:n)
  end function split_char

  module pure function split_str(self, sep, maxsplit) result(tokens)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: sep
    integer, intent(in), optional :: maxsplit
    type(string_t), allocatable   :: tokens(:)

    tokens = split_char(self, raw_value(sep), maxsplit=maxsplit)
  end function split_str

  module pure function join_str(self, items) result(res)
    class(string_t), intent(in)   :: self
    class(string_t), intent(in)   :: items(:)
    type(string_t)                :: res
    character(len=:), allocatable :: sep
    integer                       :: nitems, sep_len, total_len, i, pos, item_len

    nitems = size(items)
    if (nitems == 0) then
      res%value_ = ''
      return
    end if

    sep = raw_value(self)
    sep_len = len(sep)
    total_len = (nitems - 1) * sep_len
    do i = 1, nitems
      total_len = total_len + raw_len(items(i))
    end do

    allocate(character(len=total_len) :: res%value_)
    pos = 1
    do i = 1, nitems
      if (i > 1 .and. sep_len > 0) then
        res%value_(pos:pos + sep_len - 1) = sep
        pos = pos + sep_len
      end if
      item_len = raw_len(items(i))
      if (item_len > 0) then
        res%value_(pos:pos + item_len - 1) = items(i)%value_
        pos = pos + item_len
      end if
    end do
  end function join_str

  module pure function join_char(self, items) result(res)
    class(string_t), intent(in)   :: self
    character(len=*), intent(in)  :: items(:)
    type(string_t)                :: res
    character(len=:), allocatable :: sep
    integer                       :: nitems, sep_len, item_len, total_len, i, pos

    nitems = size(items)
    if (nitems == 0) then
      res%value_ = ''
      return
    end if

    sep = raw_value(self)
    sep_len = len(sep)
    item_len = len(items)
    total_len = nitems * item_len + (nitems - 1) * sep_len

    allocate(character(len=total_len) :: res%value_)
    pos = 1
    do i = 1, nitems
      if (i > 1 .and. sep_len > 0) then
        res%value_(pos:pos + sep_len - 1) = sep
        pos = pos + sep_len
      end if
      if (item_len > 0) then
        res%value_(pos:pos + item_len - 1) = items(i)
        pos = pos + item_len
      end if
    end do
  end function join_char

  !--- In-place mutators ---

  module elemental subroutine append_char(self, other)
    class(string_t), intent(inout) :: self
    character(len=*), intent(in)   :: other

    self%value_ = raw_value(self) // other
  end subroutine append_char

  module elemental subroutine append_str(self, other)
    class(string_t), intent(inout) :: self
    class(string_t), intent(in)    :: other

    self%value_ = raw_value(self) // raw_value(other)
  end subroutine append_str

  module elemental subroutine insert_char(self, pos, other)
    class(string_t), intent(inout) :: self
    integer, intent(in)            :: pos
    character(len=*), intent(in)   :: other
    character(len=:), allocatable  :: val
    integer                        :: n, p

    val = raw_value(self)
    n = len(val)

    if (pos < 0) then
      p = n + 1 + pos
    else
      p = pos
    end if

    if (p <= 1) then
      self%value_ = other // val
    else if (p > n) then
      self%value_ = val // other
    else
      self%value_ = val(1:p - 1) // other // val(p:n)
    end if
  end subroutine insert_char

  module elemental subroutine insert_str(self, pos, other)
    class(string_t), intent(inout) :: self
    integer, intent(in)            :: pos
    class(string_t), intent(in)    :: other

    call insert_char(self, pos, raw_value(other))
  end subroutine insert_str

  module elemental subroutine erase_string(self, start, end)
    class(string_t), intent(inout) :: self
    integer, intent(in)            :: start
    integer, intent(in), optional  :: end
    character(len=:), allocatable  :: val
    integer                        :: n, s, e, p
    logical                        :: valid

    val = raw_value(self)
    n = len(val)
    if (n == 0) then
      self%value_ = ''
      return
    end if

    if (present(end)) then
      call normalize_bounds(n, start, end, s, e, valid)
      if (.not. valid) return
      self%value_ = val(1:s - 1) // val(e + 1:n)
    else
      if (start < 0) then
        p = n + 1 + start
      else
        p = start
      end if
      if (p < 1 .or. p > n) return
      self%value_ = val(1:p - 1) // val(p + 1:n)
    end if
  end subroutine erase_string

end submodule string_methods
