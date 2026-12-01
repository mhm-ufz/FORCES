!> \file mo_os.F90
!> \copybrief mo_os

!> \brief Path and directory management.
!> \details Path handling and existence checks for files and directories.
!> \changelog
!! - Nicola Doering, Aug 2020
!!   - module implementation
!! - Sebastian Mueller, Jan 2023
!!   - changed signatures (path, answer, verbose, raise) for path_exists, path_isfile and path_isdir
!!   - respect show_msg and show_err from mo_message
!!   - simplify inquire logic
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_io
module mo_os
  use mo_forces_message, only: error_message, message

  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, c_size_t
  use mo_kind, only: i4

  implicit none

  public :: get_cwd
  public :: change_dir
  public :: check_path_exists
  public :: check_path_isfile
  public :: check_path_isdir
  public :: path_cwd
  public :: path_exists
  public :: path_isfile
  public :: path_isdir
  public :: path_isabs
  public :: path_isroot
  public :: path_splitext
  public :: path_split
  public :: path_parts
  public :: path_dirname
  public :: path_basename
  public :: path_root
  public :: path_ext
  public :: path_stem
  public :: path_as_posix
  public :: path_as_windows
  public :: path_as_native
  public :: path_normpath
  public :: path_abspath
  public :: path_join

  !> \brief Join given path segments with separator if needed.
  !> \details If a segment is an absolute path, the previous ones will be ignored.
  !> \author Sebastian Müller
  !> \date Mar 2023
  interface path_join
    module procedure :: path_join_char_opt
    module procedure :: path_join_arr
  end interface

  !> The constant string used by the operating system to refer to the current directory.
  character(len = *), public, parameter :: curdir = '.'
  !> The constant string used by the operating system to refer to the parent directory.
  character(len = *), public, parameter :: pardir = '..'
  !> The canonical FORCES character used to separate pathname components.
  character(len = *), public, parameter :: sep = '/'
  !> The character which separates the base filename from the extension.
  character(len = *), public, parameter :: extsep = '.'
  !> The string used to separate (or, rather, terminate) lines on the current platform.
  character(len = *), public, parameter :: linesep = '\n'
  !> The file path of the null device.
#ifdef FORCES_OS_WINDOWS
  character(len = *), public, parameter :: devnull = 'NUL'
#else
  character(len = *), public, parameter :: devnull = '/dev/null'
#endif
  !> Maximum length of a path component (folder/file names).
  integer(i4), public, save :: max_path_comp_len = 256_i4
  !> Maximum length of a path (16 max. length components).
  integer(i4), public, save :: max_path_len = 4096_i4

  integer(i4), parameter :: OS_PATH_MISSING = 0_i4
  integer(i4), parameter :: OS_PATH_FILE = 1_i4
  integer(i4), parameter :: OS_PATH_DIR = 2_i4

  interface
    !> \brief C binding to copy the current working directory into a caller-owned buffer.
    integer(c_int) function forces_os_getcwd(buffer, buffer_len) bind(C, name="forces_os_getcwd")
      import :: c_char, c_int, c_size_t
      character(kind=c_char, len=1), intent(out) :: buffer(*)
      integer(c_size_t), value :: buffer_len
    end function forces_os_getcwd

    !> \brief C binding to change the working directory using a null-terminated path.
    integer(c_int) function forces_os_chdir(path) bind(C, name="forces_os_chdir")
      import :: c_char, c_int
      character(kind=c_char, len=1), intent(in) :: path(*)
    end function forces_os_chdir

    !> \brief C binding to classify a null-terminated path as missing, a file, or a directory.
    integer(c_int) function forces_os_path_kind(path) bind(C, name="forces_os_path_kind")
      import :: c_char, c_int
      character(kind=c_char, len=1), intent(in) :: path(*)
    end function forces_os_path_kind
  end interface

  private

  ! ------------------------------------------------------------------

contains

  pure logical function is_drive_letter(ch)
    character(len=1), intent(in) :: ch

    is_drive_letter = ((ch >= 'a') .and. (ch <= 'z')) .or. ((ch >= 'A') .and. (ch <= 'Z'))

  end function is_drive_letter

  subroutine path_to_c_chars(path, cpath)
    implicit none

    character(len=*), intent(in) :: path
    character(kind=c_char, len=1), allocatable, intent(out) :: cpath(:)

    integer(i4) :: i, n

    n = len_trim(path)
    allocate(cpath(n + 1))
    do i = 1, n
      cpath(i) = achar(iachar(path(i:i)), kind=c_char)
    end do
    cpath(n + 1) = c_null_char

  end subroutine path_to_c_chars

  subroutine c_chars_to_path(cpath, path)
    implicit none

    character(kind=c_char, len=1), intent(in) :: cpath(*)
    character(len=*), intent(out) :: path

    integer(i4) :: i

    path = ""
    do i = 1, len(path)
      if (cpath(i) == c_null_char) exit
      path(i:i) = char(iachar(cpath(i)))
    end do

  end subroutine c_chars_to_path

  integer(i4) function query_path_kind(path)
    implicit none

    character(len=*), intent(in) :: path

    character(kind=c_char, len=1), allocatable :: cpath(:)

    call path_to_c_chars(trim(path), cpath)
    query_path_kind = int(forces_os_path_kind(cpath), i4)

  end function query_path_kind

  ! ------------------------------------------------------------------
  !> \brief Get the current working directory.
  !> \author Sebastian Müller
  !> \date Mar 2023
  subroutine get_cwd(path, status, verbose, raise)
    implicit none

    character(*), intent(out) :: path !< the current working directory
    integer(i4), intent(out), optional :: status !< error status (will prevent error raise if present)
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if current directory can't be determined (default: .true.)

    integer(i4) :: status_
    logical :: raise_
    character(kind=c_char, len=1) :: cpath(len(path) + 1)

    raise_ = .true.
    if ( present(raise) ) raise_ = raise
    ! prevent raise if error code should be returned
    raise_ = raise_ .and. .not. present(status)

    cpath = c_null_char
    status_ = int(forces_os_getcwd(cpath, int(size(cpath), c_size_t)), i4)
    call c_chars_to_path(cpath, path)

    if (status_ /= 0) call path_msg("Can't determine current working directory.", verbose=verbose, raise=raise_)
    if ( present(status) ) status = status_

  end subroutine get_cwd

  ! ------------------------------------------------------------------
  !> \brief Change current working directory.
  !> \author Sebastian Müller
  !> \date Mar 2023
  subroutine change_dir(path, status, verbose, raise)
    implicit none

    character(*), intent(in) :: path !< path to change CWD to
    integer(i4), intent(out), optional :: status !< error status (will prevent error raise if present)
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if directory can't be opened (default: .true.)

    integer(i4) :: status_
    logical :: raise_
    character(kind=c_char, len=1), allocatable :: cpath(:)

    raise_ = .true.
    if ( present(raise) ) raise_ = raise
    ! prevent raise if error code should be returned
    raise_ = raise_ .and. .not. present(status)

    call path_to_c_chars(trim(path), cpath)
    status_ = int(forces_os_chdir(cpath), i4)

    if (status_ /= 0) call path_msg("Can't open directory: ", trim(path), verbose, raise_)
    if ( present(status) ) status = status_

  end subroutine change_dir

  ! ------------------------------------------------------------------
  !> \brief Checks whether a given path exists.
  !> \author Nicola Doering
  !> \date Aug 2020
  subroutine check_path_exists(path, answer, verbose, raise)

    implicit none

    character(len=*), intent(in)  :: path !< given path
    logical, intent(out), optional :: answer !< result
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if path does not exist (default: .false.)

    LOGICAL :: exists

    exists = path_exists(path)
    if (.not. exists) call path_msg("Path does not exist: ", path, verbose, raise)
    if (present(answer)) answer = exists

  end subroutine check_path_exists

  ! ------------------------------------------------------------------
  !> \brief Checks whether a given path exists and describes a file.
  !> \author Nicola Doering
  !> \date Aug 2020
  subroutine check_path_isfile(path, answer, verbose, raise)

    implicit none

    character(len=*), intent(in)  :: path !< given path
    logical, intent(out), optional :: answer !< result
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if file does not exist (default: .false.)

    LOGICAL :: isfile

    isfile = path_isfile(path)
    if (.not. isfile) call path_msg("File does not exist: ", path, verbose, raise)
    if (present(answer)) answer = isfile

  end subroutine check_path_isfile

  ! ------------------------------------------------------------------
  !> \brief Checks whether a given path exists and describes a directory.
  !> \author Nicola Doering
  !> \date Aug 2020
  subroutine check_path_isdir(path, answer, verbose, raise)

    implicit none

    character(len=*), intent(in)  :: path !< given path
    logical, intent(out), optional :: answer !< result
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if dir does not exist (default: .false.)

    logical :: isdir

    isdir = path_isdir(path)
    if (.not. isdir) call path_msg("Directory does not exist: ", path, verbose, raise)
    if (present(answer)) answer = isdir

  end subroutine check_path_isdir

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path refers to an existing path.
  !> \author Sebastian Mueller
  !> \date Mar 2023
  function path_cwd(status, verbose, raise) result(cwd)
    implicit none
    integer(i4), intent(out), optional :: status !< error status (will prevent error raise if present)
    logical, intent(in), optional :: verbose !< Be verbose or not (default: setting of SHOW_MSG/SHOW_ERR)
    logical, intent(in), optional :: raise !< Throw an error if current directory can't be determined (default: .true.)
    character(:), allocatable     :: cwd !< current working directory
    character(len=max_path_len) :: cwdpath
    call get_cwd(cwdpath, status, verbose, raise)
    cwd = trim(cwdpath)
  end function path_cwd

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path refers to an existing path.
  !> \author Sebastian Mueller
  !> \date Mar 2023
  logical function path_exists(path)
    implicit none
    character(len=*), intent(in)  :: path !< given path

    path_exists = query_path_kind(path) /= OS_PATH_MISSING

  end function path_exists

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path is an existing regular file.
  !> \author Sebastian Mueller
  !> \date Mar 2023
  logical function path_isfile(path)
    implicit none
    character(len=*), intent(in)  :: path !< given path

    path_isfile = query_path_kind(path) == OS_PATH_FILE

  end function path_isfile

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path is an existing directory.
  !> \author Sebastian Mueller
  !> \date Mar 2023
  logical function path_isdir(path)
    implicit none
    character(len=*), intent(in)  :: path !< given path

    path_isdir = query_path_kind(path) == OS_PATH_DIR

  end function path_isdir

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path is an absolute pathname.
  !> \author Sebastian Müller
  !> \date Mar 2023
  logical function path_isabs(path)
    implicit none
    character(len=*), intent(in)  :: path !< given path

    character(:), allocatable :: posix
    integer(i4) :: path_len

    posix = path_as_posix(path)
    path_len = len_trim(posix)
    if (path_len == 0) then
      path_isabs = .false.
    else if (posix(1:1) == sep) then
      path_isabs = .true.
    else
      path_isabs = .false.
      if (path_len >= 3) then
        if (is_drive_letter(posix(1:1)) .and. (posix(2:2) == ':')) then
          path_isabs = posix(3:3) == sep
        end if
      end if
    end if

  end function path_isabs

  ! ------------------------------------------------------------------
  !> \brief Return .true. if path is root ('/' or '//' or '///' and so on).
  !> \author Sebastian Müller
  !> \date Mar 2023
  logical function path_isroot(path)
    implicit none
    character(len=*), intent(in)  :: path !< given path

    character(:), allocatable :: posix, temp, server, share
    integer(i4) :: i, slash_i, share_i, temp_len
    logical :: all_sep

    posix = path_as_posix(path)
    temp = trim(posix)
    temp_len = len_trim(temp)

    if (temp_len == 0) then
      path_isroot = .false.
      return
    end if

    ! Windows drive roots: "C:" is drive-relative, while "C:/" is a root.
    if (temp_len >= 3) then
      if (is_drive_letter(temp(1:1)) .and. (temp(2:2) == ':')) then
        if ((temp_len == 3) .and. (temp(3:3) == sep)) then
          path_isroot = .true.
          return
        end if
      end if
    end if

    ! Pure separator strings are roots. This preserves existing POSIX behavior where
    ! "/" and "//" are roots, and "///" or more still count as a root-like anchor.
    all_sep = .true.
    do i = 1, temp_len
      if (temp(i:i) /= sep) then
        all_sep = .false.
        exit
      end if
    end do
    if (all_sep) then
      path_isroot = .true.
      return
    end if

    ! UNC/network roots: accept "//server/share" but reject degenerate forms such as
    ! "//", "///..", "//..", or "//../.." that are not valid server/share anchors.
    if (temp_len >= 2) then
      if (temp(1:2) == sep // sep) then
        ! Strip trailing separators before validating the UNC server/share pair.
        do i = temp_len, 3, -1
          if (temp(i:i) /= sep) exit
          temp = temp(:i - 1)
        end do
        temp_len = len_trim(temp)
        if (temp_len < 5) then
          path_isroot = .false.
          return
        end if
        if (temp(3:3) == sep) then
          path_isroot = .false.
          return
        end if
        slash_i = index(temp(3:), sep)
        if (slash_i == 0) then
          path_isroot = .false.
          return
        end if
        if (slash_i == 1) then
          path_isroot = .false.
          return
        end if
        if ((3 + slash_i) > temp_len) then
          path_isroot = .false.
          return
        end if
        ! Reject "." and ".." as UNC server/share components.
        server = temp(3:slash_i + 1)
        if ((trim(server) == curdir) .or. (trim(server) == pardir)) then
          path_isroot = .false.
          return
        end if
        share = temp(3 + slash_i:temp_len)
        if ((trim(share) == curdir) .or. (trim(share) == pardir)) then
          path_isroot = .false.
          return
        end if
        share_i = index(temp(3 + slash_i:), sep)
        if (temp(3 + slash_i:3 + slash_i) == sep) then
          path_isroot = .false.
          return
        end if
        path_isroot = share_i == 0
        return
      end if
    end if

    ! Fallback POSIX root check for strings like "/" after the special Windows/UNC
    ! cases above have been ruled out.
    do i = temp_len, 0, -1
      if (i == 0) exit ! only sep found or empty
      if (temp(i:i) /= sep) exit
    end do
    path_isroot = (i == 0) .and. (temp_len > 0)

  end function path_isroot

  ! ------------------------------------------------------------------
  !> \brief Splitting the path into root and ext
  !> \details Splitting the path name into a pair root and ext.
  !!          Here, ext stands for extension and has the extension string
  !!          of the specified path while root is everything except this extension.
  !> \changelog
  !! - Sebastian Müller Mar 2023
  !!   - don't check for folder
  !!   - ignore leading dots in tail of the path
  !!   - make root and ext optional
  !> \author Nicola Doering
  !> \date Aug 2020
  subroutine path_splitext(path, root, ext)

    use mo_string_utils, only: endswith
    implicit none

    character(len=*), intent(in)  :: path !< given path
    character(len=*), intent(out), optional :: root !< root part of path without extension
    character(len=*), intent(out), optional :: ext  !< extension of given path (starting with ".")

    integer   :: lead_i, dot_i, sep_i
    character(:), allocatable :: head, posix, tail

    posix = path_as_posix(path)

    ! find last '/' and split there
    sep_i = index(trim(posix), sep, back=.true.)
    head = posix(1:sep_i)
    tail = posix(sep_i+1:len_trim(posix))

    ! ignore leading dots of the tail ("...a" has no extension)
    do lead_i = 1, len_trim(tail) + 1
      if ( lead_i > len_trim(tail) ) exit ! only dots
      if ( tail(lead_i:lead_i) /= extsep ) exit
    end do

    ! check for last dot in tail to split extension
    dot_i = index(trim(tail), extsep, back=.true.)
    ! last dot needs to come after leading dots to indicate an extension
    if ( dot_i > lead_i ) then
      ! dot_i is at least 2 here
      if (present(ext)) ext = tail(dot_i:len_trim(tail))
      if (present(root)) root = trim(head) // tail(1:dot_i-1)
    else
      ! no dot found at all or the leading dots are found
      if (present(ext)) ext = ""
      if (present(root)) root = trim(head) // trim(tail)
    end if

  end subroutine path_splitext

  ! ------------------------------------------------------------------
  !>\brief Splitting the path into head and tail
  !>\details Splitting the path name into a pair head and tail.
  !!         Here, tail is the last path name component and head is
  !!         everything leading up to that.
  !!         If the path ends with an '/' tail is returned empty and
  !!         if there is no '/' in path head is returned empty.
  !!         Trailing '/'es are stripped from head unless it is the root.
  !> \changelog
  !! - Sebastian Müller Mar 2023
  !!   - remove trailing '/' from head unleass it is root (e.g. '/' or '//' or '///' and so on)
  !!   - make head and tail optional
  !>\author Nicola Doering
  !>\date Aug 2020
  !! \callergraph
  subroutine path_split(path, head, tail)

    implicit none

    character(len=*), intent(in)  :: path !< given path
    character(len=*), intent(out), optional :: head !< everything leading up to the last path component
    character(len=*), intent(out), optional :: tail !< last pathname component

    integer   :: i
    character(:), allocatable :: head_, posix

    posix = path_as_posix(path)

    ! find last '/'
    i = index(trim(posix), sep, back=.true.)

    if (i == 0) then
      ! no '/' found
      if (present(tail)) tail = trim(posix)
      if (present(head)) head = ''
    else
      if (present(tail)) tail = posix((i+1):len_trim(posix))
      if (.not. present(head)) return
      head_ = posix(1:i)
      ! remove trailing '/' from head unless it is root
      do i=len_trim(head_), 0, -1
        if (i == 0) exit ! only sep found
        if (head_(i:i) /= sep) exit
      end do
      if (i == 0) i = len_trim(head_) ! all characters are '/'
      head = head_(1:i)
    endif

  end subroutine path_split

  ! ------------------------------------------------------------------
  !>\brief Splitting the path into its components.
  !>\author Sebastian Müller
  !>\date Mar 2023
  subroutine path_parts(path, parts)
    use mo_append, only : append
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(len=len_trim(path)), allocatable, intent(out) :: parts(:) !< parts of the given path

    integer   :: i
    character(len=len_trim(path)) :: temp, head, comp
    character(:), allocatable :: posix

    ! create array to join
    posix = path_as_posix(path)
    temp = trim(posix)
    allocate(parts(0))
    ! stop if we can't further split the path
    do while (len_trim(temp) > 0)
      if (path_isroot(temp)) then
        ! POSIX allows one or two initial slashes, but treats three or more as single slash.
        if (len_trim(temp) == 2) then
          call append(parts, temp)
        else
          call append(parts, sep)
        end if
        exit
      end if
      ! get next component
      call path_split(temp, head, comp)
      temp = head
      if (len_trim(comp) > 0) call append(parts, comp)
    end do

    ! reverse only if 2 or more elements
    if (size(parts) > 1) parts = [(parts(i), i = size(parts), 1, -1)]

  end subroutine path_parts

  ! ------------------------------------------------------------------
  !> \brief Return the directory name of pathname path.
  !> \details This is the first element of the pair returned by passing path to the subroutine path_split.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_dirname(path) result(dirname)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: dirname !< dirname

    character(len=len_trim(path)) :: temp

    call path_split(path, head=temp)
    dirname = trim(temp)

  end function path_dirname

  ! ------------------------------------------------------------------
  !> \brief Return the base name of pathname path.
  !> \details This is the second element of the pair returned by passing path to the subroutine path_split.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_basename(path) result(basename)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: basename !< basename

    character(len=len_trim(path)) :: temp

    call path_split(path, tail=temp)
    basename = trim(temp)

  end function path_basename

  ! ------------------------------------------------------------------
  !> \brief Return the path without its suffix.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_root(path) result(root)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: root !< root

    character(len=len_trim(path)) :: temp

    call path_splitext(path, root=temp)
    root = trim(temp)

  end function path_root

  ! ------------------------------------------------------------------
  !> \brief Return the file extension of the final path component.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_ext(path) result(ext)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: ext !< ext

    character(len=len_trim(path)) :: temp

    call path_splitext(path, ext=temp)
    ext = trim(temp)

  end function path_ext

  ! ------------------------------------------------------------------
  !> \brief Return the final path component without its suffix.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_stem(path) result(stem)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: stem !< stem

    character(len=len_trim(path)) :: temp, tail

    call path_split(path, tail=tail)
    call path_splitext(tail, root=temp)
    stem = trim(temp)

  end function path_stem

  ! ------------------------------------------------------------------
  !> \brief Return the string representation of the path with forward (/) slashes.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_as_posix(path) result(posix)
    use mo_string_utils, only : replace_text
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: posix !< posix version of the path

    posix = trim(replace_text(path, "\", sep))

  end function path_as_posix

  ! ------------------------------------------------------------------
  !> \brief Return the string representation of the path with backward (\) slashes.
  !> \author Sebastian Müller
  !> \date May 2026
  function path_as_windows(path) result(windows)
    use mo_string_utils, only : replace_text
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: windows !< windows version of the path

    windows = trim(replace_text(path_as_posix(path), sep, "\"))

  end function path_as_windows

  ! ------------------------------------------------------------------
  !> \brief Return the string representation of the path with native OS slashes.
  !> \author Sebastian Müller
  !> \date May 2026
  function path_as_native(path) result(native)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: native !< native version of the path

#ifdef FORCES_OS_WINDOWS
    native = path_as_windows(path)
#else
    native = path_as_posix(path)
#endif

  end function path_as_native

  ! ------------------------------------------------------------------
  !> \brief Normalize a pathname by collapsing redundant separators and up-level references.
  !> \details Normalize a pathname by collapsing redundant separators and up-level references so that
  !! A//B, A/B/, A/./B and A/foo/../B all become A/B.
  !! This string manipulation may change the meaning of a path that contains symbolic links.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_normpath(path) result(normpath)
    use mo_append, only : append
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: normpath !< normalized path

    character(len=len_trim(path)) :: comp
    character(len=len_trim(path)), allocatable :: comps_raw(:), comps(:)
    integer :: i
    logical :: has_root ! flag to indicate an absolute path

    ! get path components
    call path_parts(path, comps_raw)
    ! return '.' for empty path
    if (size(comps_raw) == 0) then
      normpath = curdir
      return
    end if

    has_root = path_isroot(comps_raw(1))

    allocate(comps(0))
    ! care about '.' and '..'
    do i = 1, size(comps_raw)
      comp = comps_raw(i)
      if ( len_trim(comp) == 0 ) cycle ! skip empty
      if ( trim(comp) == curdir ) cycle ! skip '.'
      ! handle '..'
      if ( trim(comp) /= pardir ) then
        ! append normal component
        call append(comps, comp)
      else if (.not. has_root .and. (size(comps) == 0)) then
        ! if '..' but we can't pop anything, append
        call append(comps, comp)
      else if ( size(comps) > 0 ) then
        if (comps(size(comps)) == pardir) then
          ! if '..' but previous is also '..', append
          call append(comps, comp)
        else if (.not. path_isroot(comps(size(comps)))) then
          ! if '..' pop previous folder if it is not root
          call pop(comps)
        end if
      end if
      ! in all other cases, don't append anything
    end do

    if (size(comps) > 0) then
      normpath = path_join_arr(comps)
    else
      ! '.' if no components given
      normpath = curdir
    end if

  end function path_normpath

  ! ------------------------------------------------------------------
  !> \brief Return a normalized absolutized version of the given path.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_abspath(path) result(abspath)
    implicit none
    character(len=*), intent(in)  :: path !< given path
    character(:), allocatable     :: abspath !< stem

    character(len=max_path_len) :: cwd

    call get_cwd(cwd)
    abspath = path_normpath(path_join_char(cwd, path))

  end function path_abspath

  ! ------------------------------------------------------------------
  !> \brief Join two path segments with separator if needed.
  !> \details If the second segment is an absolute path, the first one will be ignored.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_join_char(p1, p2) result(join)
    use mo_string_utils, only : endswith
    implicit none
    character(len=*), intent(in)  :: p1, p2 ! given paths
    character(:), allocatable     :: join !< joined paths
    character(:), allocatable     :: p1_posix, p2_posix

    p1_posix = path_as_posix(p1)
    p2_posix = path_as_posix(p2)

    if (path_isabs(p2_posix)) then
      ! if second path is absolute, first path gets ignored
      join = trim(p2_posix)
    else
      ! check if sep should be added (p1 not empty and not ending with sep)
      if ( (len_trim(p1_posix) > 0) .and. .not. endswith(p1_posix, sep) ) then
        join = trim(p1_posix) // sep // trim(p2_posix)
      else
        join = trim(p1_posix) // trim(p2_posix)
      end if
    end if

  end function path_join_char

  ! ------------------------------------------------------------------
  !> \brief Join given path segments with separator if needed.
  !> \details If a segment is an absolute path, the previous ones will be ignored.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_join_char_opt(p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16) result(join)
    use mo_string_utils, only : endswith
    implicit none
    character(len=*), intent(in)           :: p1  !< Initial path segment.
    character(len=*), intent(in), optional :: p2  !< Second path segment.
    character(len=*), intent(in), optional :: p3  !< Third path segment.
    character(len=*), intent(in), optional :: p4  !< Fourth path segment.
    character(len=*), intent(in), optional :: p5  !< Fifth path segment.
    character(len=*), intent(in), optional :: p6  !< Sixth path segment.
    character(len=*), intent(in), optional :: p7  !< Seventh path segment.
    character(len=*), intent(in), optional :: p8  !< Eighth path segment.
    character(len=*), intent(in), optional :: p9  !< Ninth path segment.
    character(len=*), intent(in), optional :: p10 !< Tenth path segment.
    character(len=*), intent(in), optional :: p11 !< Eleventh path segment.
    character(len=*), intent(in), optional :: p12 !< Twelfth path segment.
    character(len=*), intent(in), optional :: p13 !< Thirteenth path segment.
    character(len=*), intent(in), optional :: p14 !< Fourteenth path segment.
    character(len=*), intent(in), optional :: p15 !< Fifteenth path segment.
    character(len=*), intent(in), optional :: p16 !< Sixteenth path segment.
    character(:), allocatable              :: join !< Joined path.

    join = path_as_posix(p1)
    if (present(p2)) join = path_join_char(join, p2)
    if (present(p3)) join = path_join_char(join, p3)
    if (present(p4)) join = path_join_char(join, p4)
    if (present(p5)) join = path_join_char(join, p5)
    if (present(p6)) join = path_join_char(join, p6)
    if (present(p7)) join = path_join_char(join, p7)
    if (present(p8)) join = path_join_char(join, p8)
    if (present(p9)) join = path_join_char(join, p9)
    if (present(p10)) join = path_join_char(join, p10)
    if (present(p11)) join = path_join_char(join, p11)
    if (present(p12)) join = path_join_char(join, p12)
    if (present(p13)) join = path_join_char(join, p13)
    if (present(p14)) join = path_join_char(join, p14)
    if (present(p15)) join = path_join_char(join, p15)
    if (present(p16)) join = path_join_char(join, p16)

  end function path_join_char_opt

  ! ------------------------------------------------------------------
  !> \brief Join given path segments with separator if needed.
  !> \details If a segment is an absolute path, the previous ones will be ignored.
  !> \author Sebastian Müller
  !> \date Mar 2023
  function path_join_arr(paths) result(join)
    implicit none
    character(len=*), dimension(:), intent(in)  :: paths !< given paths
    character(:), allocatable                   :: join !< joined paths

    integer(i4) :: i

    join = ""
    do i = 1, size(paths)
      join = path_join_char(join, paths(i))
    end do
  end function path_join_arr

  ! ------------------------------------------------------------------

  subroutine path_msg(msg, path, verbose, raise)
    implicit none
    character(len=*), intent(in), optional :: msg
    character(len=*), intent(in), optional :: path
    logical, intent(in), optional ::  verbose
    logical, intent(in), optional ::  raise

    logical :: raise_

    raise_ = .false.
    if (present(raise)) raise_ = raise
    if (raise_) then                                    ! LCOV_EXCL_LINE
      call error_message(msg, trim(path), show=verbose) ! LCOV_EXCL_LINE
    else
      call message(msg, trim(path), show=verbose)
    endif

  end subroutine path_msg

  !> \brief character array pop
  subroutine pop(arr)
    ! TODO: move to mo_utils; add other type versions
    implicit none
    character(len=*), allocatable, intent(inout) :: arr(:)

    character(:), allocatable :: temp(:)

    if (.not.allocated(arr)) return
    if (size(arr) == 0) return

    allocate(character(len(arr(1))) :: temp(size(arr)-1))
    temp(:) = arr(1:size(arr)-1)
    call move_alloc(temp, arr)

  end subroutine pop

end module mo_os
