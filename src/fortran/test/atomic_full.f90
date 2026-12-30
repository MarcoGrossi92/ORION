program atomic_full
  !---------------------------------------------------------------------------------------------------------------------------------
  !> A write that finds the disk full gives a nonzero value and leaves the previous output, whole. The full disk is a limit on
  !> the size of a file (file_limit.c), placed at half of the file, 600 bytes before its end (inside the last buffer of the
  !> run-time library) and one byte before its end; for the records longer than that buffer, where each of them begins.
  !> Exit status 0 when every check passes, 1 otherwise.
  !> Defects, up to v2.3.0: with gfortran a write, a flush and a close whose buffer does not reach the file give the status 0, so
  !> that a cut file took the place of the previous one; VTK_END_XML kept the status of its close alone, with any compiler.
  !---------------------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: ISO_C_BINDING, only: c_int, c_long_long
  use IR_Precision
  use Lib_ORION_data
  use Lib_AtomicFile
  use Lib_Tecplot, only: tec_write_structured_multiblock
  use Lib_PLOT3D,  only: p3d_write_multiblock
  use Lib_VTK,     only: vtk_write_structured_multiblock, VTK_INI_XML, VTK_GEO_XML, VTK_DAT_XML, VTK_VAR_XML, VTK_END_XML
  implicit none
  interface
    function file_limit(bytes) bind(C) result(err)
      import :: c_int, c_long_long
      integer(c_long_long), value :: bytes
      integer(c_int) :: err
    end function file_limit
  end interface
  character(len=*), parameter :: D = 'atomic-full-dir'
  character(len=6), parameter :: formats(3) = ['raw   ', 'ascii ', 'binary']
  integer(I8P), parameter :: NONE = -1_I8P
  integer :: checks = 0, failures = 0, k

  call single_file('tec')
  call single_file('p3d')
#ifdef TECIO
  call single_file('szplt')
#endif
  do k = 1, size(formats)
    call vtk_blocks(trim(formats(k)))
  enddo
  call vtk_append_file
  call vtk_long_records
  call long_names
  call vtm_file
  call outside_writer
  write(*,'(A,I0,A,I0,A)') 'atomic_full: ', checks, ' checks, ', failures, ' failed'
  if (failures > 0) stop 1

contains

  subroutine check(ok, what)
    logical,          intent(in) :: ok
    character(len=*), intent(in) :: what
    checks = checks + 1
    if (ok) return
    failures = failures + 1
    write(*,'(A)') 'FAILED: '//what
  end subroutine check

  logical function test(expr)
    character(len=*), intent(in) :: expr
    integer :: es
    call execute_command_line(expr, exitstat=es)
    test = (es == 0)
  end function test

  subroutine limit(bytes)
    integer(I8P), intent(in) :: bytes
    if (file_limit(int(bytes, c_long_long)) == 0) return
    write(*,'(A)') 'FAILED: the limit cannot be set'
    stop 1
  end subroutine limit

  integer(I8P) function bytes_of(path)
    character(len=*), intent(in) :: path
    inquire(file=path, size=bytes_of)
  end function bytes_of

  subroutine field(o, value, nb, nc)
    type(orion_data), intent(out) :: o
    real(R8P),        intent(in)  :: value
    integer,          intent(in)  :: nb, nc
    integer :: b
    allocate(o%block(nb))
    do b = 1, nb
      write(o%block(b)%name,'(A,I0)') 'Block', b
      o%block(b)%Ni = nc ; o%block(b)%Nj = nc ; o%block(b)%Nk = nc
      allocate(o%block(b)%mesh(3,0:nc,0:nc,0:nc), source=value)
      allocate(o%block(b)%vars(2,nc,nc,nc), source=value)
    enddo
    o%solutiontime = value
  end subroutine field

  integer function put(kind, value, mode, nb) result(err)
    character(len=*), intent(in) :: kind, mode
    real(R8P),        intent(in) :: value
    integer,          intent(in) :: nb
    type(orion_data)  :: o
    character(len=10) :: names
    call field(o, value, nb, 10)
    names = 'v1 v2'
    if (kind == 'p3d') then
      o%p3d%format = 'ascii'
      err = p3d_write_multiblock(o, D//'/f.p3d', mode=mode)
    else
      o%tec%format = merge('ascii ', 'binary', kind == 'tec')
      err = tec_write_structured_multiblock(orion=o, varnames=names, filename=D//'/f.'//kind, mode=mode)
    endif
  end function put

  subroutine single_file(kind)
    character(len=*), intent(in) :: kind
    character(len=24) :: at
    integer(I8P) :: s, limits(3)
    integer :: i, err
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    call check(put(kind, 1._R8P, 'true', 2) == 0, kind//': the previous file')
    call check(test('cp '//D//'/f.'//kind//' '//D//'/old'), kind//': its copy')
    s = bytes_of(D//'/f.'//kind)
    limits = [s/2, s - 600, s - 1]
    do i = 1, 3
      write(at,'(A,I0,A,I0)') ', ', limits(i), ' of ', s
      call limit(limits(i))
      err = put(kind, 2._R8P, 'true', 2)
      call limit(NONE)
      call check(err /= 0, kind//trim(at)//' bytes: a nonzero value')
      call check(test('cmp -s '//D//'/f.'//kind//' '//D//'/old'), kind//trim(at)//' bytes: the previous file')
      call check(.not.test('ls '//D//'/*.part* > /dev/null 2>&1'), kind//trim(at)//' bytes: no temporary file is left')
    enddo
    ! In place there is no previous file to keep, but the failure is told
    call limit(limits(2))
    err = put(kind, 2._R8P, 'false', 2)
    call limit(NONE)
    call check(err /= 0, kind//' in place: a nonzero value')
    ! A shorter output over a longer one is no failure
    call check(put(kind, 1._R8P, 'false', 2) == 0 .and. put(kind, 1._R8P, 'false', 1) == 0, kind//' in place: a shorter file')
    call check(bytes_of(D//'/f.'//kind) < s, kind//' in place: the longer file is cut to the new one')
  end subroutine single_file

  integer function put_vtk(value, fmt, nb, nc) result(err)
    real(R8P),        intent(in) :: value
    character(len=*), intent(in) :: fmt
    integer,          intent(in) :: nb, nc
    type(orion_data)  :: o
    character(len=10) :: names
    call field(o, value, nb, nc)
    names = 'v1 v2'
    o%vtk%format = fmt
    err = vtk_write_structured_multiblock(orion=o, vtspath=D//'/f', vtmpath=D//'/f', varnames=names)
  end function put_vtk

  ! The files of the previous output as they were, and no other
  logical function vtk_previous()
    vtk_previous = test('test "$(cd '//D//' && cksum *)" = "$(cat '//D//'.sums)"')
  end function vtk_previous

  subroutine vtk_blocks(fmt)
    character(len=*), intent(in) :: fmt
    character(len=24) :: at
    integer(I8P) :: s, limits(3)
    integer :: i, err
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    call check(put_vtk(1._R8P, fmt, 2, 10) == 0, 'vtk '//fmt//': the previous output')
    call check(test('cd '//D//' && cksum * > ../'//D//'.sums'), 'vtk '//fmt//': its sums')
    s = bytes_of(D//'/fBlock2.vts')
    limits = [s/2, s - 600, s - 1]
    do i = 1, 3
      write(at,'(A,I0,A,I0)') ', ', limits(i), ' of ', s
      call limit(limits(i))
      err = put_vtk(1._R8P, fmt, 2, 10)
      call limit(NONE)
      call check(err /= 0, 'vtk '//fmt//trim(at)//' bytes: a nonzero value')
      call check(vtk_previous(), 'vtk '//fmt//trim(at)//' bytes: the previous files alone')
    enddo
  end subroutine vtk_blocks

  ! VTK_END_XML copies the arrays from a scratch file: the disk of that file is full after its first array and has room again
  ! when the arrays are copied. The program does not look at the status of each array: the last call gives it
  subroutine vtk_append_file
    ! Arrays larger than the buffer of the run-time library for an unformatted unit (gfortran: 128 KiB)
    integer, parameter :: n = 30, nn = (n+1)**3, nc = n**3
    real(R8P) :: x(nn), v(nc)
    integer(I4P) :: err
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    x = 1._R8P ; v = 2._R8P
    err = VTK_INI_XML(output_format='raw', filename=D//'/a.vts', mesh_topology='StructuredGrid', &
                      nx1=0, nx2=n, ny1=0, ny2=n, nz1=0, nz2=n)
    call check(err == 0, 'vtk append file: the first call')
    err = VTK_GEO_XML(nx1=0, nx2=n, ny1=0, ny2=n, nz1=0, nz2=n, NN=nn, X=x, Y=x, Z=x)
    call limit(24_I8P*nn + 10_I8P)
    err = VTK_DAT_XML(var_location='cell', var_block_action='open')
    err = VTK_VAR_XML(NC_NN=nc, varname='v', var=v)
    err = VTK_DAT_XML(var_location='cell', var_block_action='close')
    err = VTK_GEO_XML()
    call limit(NONE)
    err = VTK_END_XML()
    call check(err /= 0, 'vtk append file: a nonzero value')
  end subroutine vtk_append_file

  ! Each array of a VTK text file is one record, which the run-time library of gfortran writes past its buffer: the disk is full
  ! where the record begins, so that the file holds all that the library knows it wrote
  subroutine vtk_long_records
    integer(I8P) :: at
    integer :: err, u, ios, n
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    call check(put_vtk(1._R8P, 'ascii', 2, 10) == 0, 'vtk long records: the previous output')
    call check(test('cd '//D//' && cksum * > ../'//D//'.sums'), 'vtk long records: its sums')
    if (.not.test("LC_ALL=C awk 'length($0) > 4096 {print n+0} {n += length($0) + 1}' "//D//'/fBlock2.vts > '//D//'.at')) stop 1
    open(newunit=u, file=D//'.at', status='old', action='read')
    n = 0
    do
      read(u,*,iostat=ios) at
      if (ios /= 0) exit
      n = n + 1
      call limit(at)
      err = put_vtk(1._R8P, 'ascii', 2, 10)
      call limit(NONE)
      call check(err /= 0, 'vtk long records: a nonzero value')
      call check(vtk_previous(), 'vtk long records: the previous files alone')
    enddo
    close(u)
    call check(n >= 2, 'vtk long records: two variables')
  end subroutine vtk_long_records

  ! A Tecplot file whose list of variables is longer than the buffer, on a disk that takes nothing at all, or a part of it
  subroutine long_names
    integer, parameter :: nv = 900
    type(orion_data) :: o
    character(len=8*nv) :: names
    integer :: err, s, i
    integer(I8P), parameter :: limits(3) = [0_I8P, 1_I8P, 5000_I8P]
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    write(names,'(*(A,I6.6,:,1X))') ('v', s, s = 1, nv)
    allocate(o%block(1))
    o%block(1)%name = 'Block1'
    o%block(1)%Ni = 1 ; o%block(1)%Nj = 1 ; o%block(1)%Nk = 1
    allocate(o%block(1)%mesh(3,0:1,0:1,0:1), source=1._R8P)
    allocate(o%block(1)%vars(nv,1,1,1), source=1._R8P)
    o%tec%format = 'ascii'
    err = tec_write_structured_multiblock(orion=o, varnames=names, filename=D//'/f.tec')
    call check(err == 0 .and. test('test $(head -n 1 '//D//'/f.tec | wc -c) -gt 5000'), 'long names: the previous file')
    call check(test('cp '//D//'/f.tec '//D//'/old'), 'long names: its copy')
    do i = 1, size(limits)
      call limit(limits(i))
      err = tec_write_structured_multiblock(orion=o, varnames=names, filename=D//'/f.tec')
      call limit(NONE)
      call check(err /= 0, 'long names: a nonzero value')
      call check(test('cmp -s '//D//'/f.tec '//D//'/old'), 'long names: the previous file')
    enddo
  end subroutine long_names

  ! Many small blocks: the .vtm is the largest file, and the only one past the limit
  subroutine vtm_file
    integer(I8P) :: s
    integer :: err
    if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
    call check(put_vtk(1._R8P, 'raw', 60, 1) == 0, 'vtm: the previous output')
    call check(test('cd '//D//' && cksum * > ../'//D//'.sums'), 'vtm: its sums')
    s = bytes_of(D//'/f.vtm')
    call check(bytes_of(D//'/fBlock60.vts') < s - 600, 'vtm: the largest file')
    call limit(s - 1)
    err = put_vtk(1._R8P, 'raw', 60, 1)
    call limit(NONE)
    call check(err /= 0, 'vtm: a nonzero value')
    call check(vtk_previous(), 'vtm: the previous files alone')
  end subroutine vtm_file

  ! atomic_close, in a writer outside ORION: formatted, unformatted and stream units, a long record, a pipe
  subroutine outside_writer
    integer :: u, err, i, m
    character(len=11), parameter :: forms(3) = ['formatted  ', 'unformatted', 'stream     ']
    do m = 1, 6
      if (.not.test('rm -rf '//D//' && mkdir '//D)) stop 1
      if (m > 3) call limit(3000_I8P)
      select case (mod(m - 1, 3))
      case (0)
        open(newunit=u, file=D//'/x', status='replace', action='write')
      case (1)
        open(newunit=u, file=D//'/x', status='replace', action='write', form='unformatted')
      case (2)
        open(newunit=u, file=D//'/x', status='replace', action='write', form='unformatted', access='stream')
      end select
      do i = 1, 500
        if (mod(m, 3) == 1) then
          write(u,'(I10)', iostat=err) i
        else
          write(u, iostat=err) i, i
        endif
        if (err /= 0) exit
      enddo
      if (err == 0) then
        err = atomic_close(u)
      else
        close(u)
      endif
      call limit(NONE)
      call check((err == 0) .eqv. (m <= 3), 'atomic_close: '//trim(forms(mod(m - 1, 3) + 1))//merge(', whole', ', full ', m <= 3))
    enddo
    ! A record longer than the buffer, cut: the unit is then smaller than the file
    open(newunit=u, file=D//'/y', status='replace', action='write')
    call limit(3000_I8P)
    write(u,'(A)', iostat=err) repeat('x', 20000)
    if (err == 0) then
      err = atomic_close(u)
    else
      close(u)
    endif
    call limit(NONE)
    call check(err /= 0, 'atomic_close: a long record, full')
    if (.not.test('mkfifo '//D//'/p && (timeout 5 cat '//D//'/p > /dev/null 2>&1 &)')) stop 1
    open(newunit=u, file=D//'/p', action='write', form='unformatted', access='stream')
    write(u, iostat=err) 'data'
    call check(err == 0 .and. atomic_close(u) == 0, 'atomic_close: a pipe')
  end subroutine outside_writer

end program atomic_full
