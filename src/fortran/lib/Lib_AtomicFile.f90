! Whole-file outputs that are never seen half written: the file is written under a temporary name, closed, forced to the disk
! and renamed over its final name. The final name holds the previous complete file until the rename and the new complete one
! after it, for a reader and after a killed run, a full disk or a crash of the machine.
!
! The writers of ORION use this module. A writer outside ORION uses it as they do:
!
!   part = atomic_part_name(final, mode)
!   open(newunit=u, file=part, iostat=err, ...); write(u, ..., iostat=err) ...; close(u, iostat=err)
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
  use, intrinsic :: ISO_C_BINDING, only: c_int, c_char, c_null_char
  implicit none
  private

  public :: atomic_mode_valid
  public :: atomic_in_place
  public :: atomic_part_name
  public :: atomic_commit
  public :: atomic_abort
  public :: atomic_clean
  public :: sync_path
  public :: remove_path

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
