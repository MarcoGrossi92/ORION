! Whole-file outputs that are never seen half written: the file is written under a temporary name, closed, forced to the disk
! and renamed over its final name. The final name holds the previous complete file until the rename and the new complete one
! after it, for a reader and after a killed run, a full disk or a crash of the machine.
!
! The writers of ORION use this module. A writer outside ORION uses it as they do:
!
!   part = atomic_part_name(final, mode)
!   open(newunit=u, file=part, iostat=err, ...); write(u, ..., iostat=err) ...; if (err == 0) err = atomic_close(u)
!   if (err == 0) then
!     err = atomic_commit(part, final, mode)
!   else
!     call atomic_abort(part, final)
!   endif
!
! mode is the value of the input key atomic-output of the solvers:
!   'true'   (also '' or absent) temporary file, sync to the disk, rename
!   'nosync' temporary file and rename: a crash of the machine may leave a final file whose data had not reached the disk
!   'false'  the final file is written in place: no space for a second copy is needed, and an interrupted write leaves it broken
module Lib_AtomicFile
  use, intrinsic :: ISO_C_BINDING, only: c_int, c_long_long, c_char, c_null_char
  implicit none
  private

  public :: atomic_mode_valid
  public :: atomic_in_place
  public :: atomic_part_name
  public :: atomic_close
  public :: atomic_size
  public :: atomic_took
  public :: atomic_commit
  public :: atomic_abort
  public :: atomic_clean
  public :: sync_path
  public :: remove_path

  ! atomic_close: data written to the unit are not in the file. The value of EIO: no call gave an errno
  integer, parameter :: DATA_LOST = 5

  interface
    function c_fsync_path(path) bind(C, name='orion_fsync_path') result(err)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int) :: err
    end function c_fsync_path
    function c_rename_path(from, to) bind(C, name='orion_rename') result(err)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: from(*), to(*)
      integer(c_int) :: err
    end function c_rename_path
    function c_unlink_path(path) bind(C, name='orion_unlink') result(err)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int) :: err
    end function c_unlink_path
    function c_not_replaceable(path) bind(C, name='orion_not_replaceable') result(yes)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int) :: yes
    end function c_not_replaceable
    function c_file_size(path) bind(C, name='orion_file_size') result(bytes)
      import :: c_long_long, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_long_long) :: bytes
    end function c_file_size
    function c_clean_parts(dir, stem) bind(C, name='orion_clean_parts') result(removed)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: dir(*), stem(*)
      integer(c_int) :: removed
    end function c_clean_parts
  end interface

contains

  ! Whether mode is one of the values above.
  pure logical function atomic_mode_valid(mode)
    character(len=*), intent(in), optional :: mode
    atomic_mode_valid = .true.
    if (.not.present(mode)) return
    select case(trim(mode))
    case('', 'true', 'nosync', 'false')
    case default
      atomic_mode_valid = .false.
    end select
  end function atomic_mode_valid

  ! Whether mode asks for a write in place.
  pure logical function atomic_in_place(mode)
    character(len=*), intent(in), optional :: mode
    atomic_in_place = .false.
    if (present(mode)) atomic_in_place = (trim(mode) == 'false')
  end function atomic_in_place

  ! Name to write in place of final: <stem>.part.<ext>, or <name>.part for a name without extension. It is final itself for a
  ! write in place, and when final is a symbolic link, a pipe or a device, which a rename would replace with a file.
  function atomic_part_name(final, mode) result(part)
    character(len=*), intent(in)           :: final
    character(len=*), intent(in), optional :: mode
    character(len=:), allocatable :: part
    integer :: slash, dot
    part = trim(final)
    if (atomic_in_place(mode)) return
    if (c_not_replaceable(trim(final)//c_null_char) /= 0) return
    slash = index(part, '/', back=.true.)
    dot   = index(part(slash+1:), '.', back=.true.)
    ! A name that begins with its only dot has no extension
    if (dot > 1) then
      part = part(:slash+dot-1)//'.part'//part(slash+dot:)
    else
      part = part//'.part'
    endif
  end function atomic_part_name

  ! Close a unit that was written; 0, or a nonzero value when the close fails or the file does not hold all the data written.
  ! The run-time library of gfortran does not give the error of a buffer that could not reach the file (a full disk, a quota):
  ! the write, the flush and the close end with the status 0, and the file is cut. The size of the unit, which counts the
  ! buffer, is then larger than that of the closed file; smaller, when the data lost are of a formatted record longer than
  ! half the buffer, after which the unit takes nothing more (atomic_took).
  function atomic_close(unit) result(err)
    integer, intent(in) :: unit
    integer :: err, ios
    integer(c_long_long) :: written, held
    character(len=4096) :: name
    logical :: named
    named = .false.
    written = -1
    inquire(unit=unit, named=named, name=name, size=written, iostat=ios)
    if (ios /= 0) written = -1
    close(unit, iostat=err)
    if (err /= 0 .or. .not.named .or. written < 0) return
    ! -1: a pipe or a device, whose size says nothing
    held = c_file_size(trim(name)//c_null_char)
    if (held < 0) return
#ifdef __GFORTRAN__
    if (held /= written) err = DATA_LOST
#else
    ! Another run-time library may leave its buffer out of the size of the unit, and gives the errors of its writes
    if (held < written) err = DATA_LOST
#endif
  end function atomic_close

  ! Whether a unit took the record just written, for the formatted records that may be longer than half the buffer of gfortran
  ! (4096 characters), or that follow one: size is the size of the unit before the record (atomic_size), and after it on
  ! return. 0, or a nonzero value when the unit did not grow: with gfortran such a record can be lost with the status 0.
  function atomic_took(unit, size) result(err)
    integer, intent(in)                 :: unit
    integer(c_long_long), intent(inout) :: size
    integer :: err
    integer(c_long_long) :: before
    err = 0
    before = size
    size = atomic_size(unit)
#ifdef __GFORTRAN__
    if (before >= 0 .and. size >= 0 .and. size <= before) err = DATA_LOST
#endif
  end function atomic_took

  ! Size of a connected unit [bytes]; -1 when it has none (a pipe, a device).
  function atomic_size(unit) result(size)
    integer, intent(in) :: unit
    integer(c_long_long) :: size
    integer :: ios
    logical :: named
    character(len=4096) :: name
    size = -1
    inquire(unit=unit, named=named, name=name, iostat=ios)
    if (ios /= 0 .or. .not.named) return
    if (c_file_size(trim(name)//c_null_char) < 0) return
    inquire(unit=unit, size=size, iostat=ios)
    if (ios /= 0) size = -1
  end function atomic_size

  ! Put the closed file part in the place of final. On an error part is removed, final is untouched, and the errno is returned.
  function atomic_commit(part, final, mode) result(err)
    character(len=*), intent(in)           :: part, final
    character(len=*), intent(in), optional :: mode
    integer :: err
    logical :: sync
    err = 0
    if (trim(part) == trim(final)) return
    sync = .true.
    if (present(mode)) sync = (trim(mode) /= 'nosync')
    if (sync) err = sync_path(part)
    if (err == 0) err = int(c_rename_path(trim(part)//c_null_char, trim(final)//c_null_char))
    if (err /= 0) then
      call atomic_abort(part, final)
      return
    endif
    ! The new name reaches the disk with its directory. The file is complete already: a refusal is not an error of the write
    if (sync) call sync_directory(final)
  end function atomic_commit

  ! Remove the temporary file of a write that failed. A file written in place stays as the failure left it.
  subroutine atomic_abort(part, final)
    character(len=*), intent(in) :: part, final
    if (trim(part) /= trim(final)) call remove_path(part)
  end subroutine atomic_abort

  ! Remove the temporary files that a killed run left for the outputs whose names begin with stem, whatever follows it (a
  ! number, an extension). stem holds the path, e.g. 'OUTPUT/gas-field'. To be called by one process, when no output is being
  ! written.
  subroutine atomic_clean(stem, removed)
    character(len=*), intent(in)   :: stem
    integer, intent(out), optional :: removed
    integer :: slash, n
    slash = index(stem, '/', back=.true.)
    n = int(c_clean_parts(directory(stem)//c_null_char, trim(stem(slash+1:))//c_null_char))
    if (present(removed)) removed = n
  end subroutine atomic_clean

  ! Force a closed file to the disk; 0 or the errno.
  function sync_path(path) result(err)
    character(len=*), intent(in) :: path
    integer :: err
    err = int(c_fsync_path(trim(path)//c_null_char))
  end function sync_path

  subroutine sync_directory(path)
    character(len=*), intent(in) :: path
    integer(c_int) :: ignored
    ignored = c_fsync_path(directory(path)//c_null_char)
  end subroutine sync_directory

  ! Remove a file; one that does not exist is not an error.
  subroutine remove_path(path)
    character(len=*), intent(in) :: path
    integer(c_int) :: ignored
    ignored = c_unlink_path(trim(path)//c_null_char)
  end subroutine remove_path

  pure function directory(path) result(dir)
    character(len=*), intent(in) :: path
    character(len=:), allocatable :: dir
    integer :: slash
    slash = index(path, '/', back=.true.)
    if (slash == 0) then
      dir = '.'
    elseif (slash == 1) then
      dir = '/'
    else
      dir = path(:slash-1)
    endif
  end function directory

end module Lib_AtomicFile
