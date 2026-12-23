program atomic_write
  !---------------------------------------------------------------------------------------------------------------------------------
  !> The writers put a complete file in the place of the previous one (Lib_AtomicFile): what the directory holds after a write,
  !> after a write that fails, with each value of mode, and after atomic_clean. atomic_kill checks the runs killed during a write.
  !> Exit status 0 when every check passes, 1 otherwise.
  !---------------------------------------------------------------------------------------------------------------------------------
  use IR_Precision
  use Lib_ORION_data
  use Lib_AtomicFile
  use Lib_Tecplot, only: tec_write_structured_multiblock, tec_read_structured_multiblock
  use Lib_PLOT3D,  only: p3d_write_multiblock
  use Lib_VTK,     only: vtk_write_structured_multiblock, vtk_read_structured_multiblock
  implicit none
  character(len=*), parameter :: D = 'atomic-dir'
  character(len=6), parameter :: modes(3) = ['true  ', 'nosync', 'false ']
  integer :: checks = 0, failures = 0

  call part_names
  call single_file('tec')
  call single_file('p3d')
#ifdef TECIO
  call single_file('szplt')
#endif
  call vtk_sets
  call vtk_in_place
  call vtk_failure
  call vtk_fewer_blocks
  call vtk_other_output
  call links_and_pipes
  call cleaning
  call outside_writer
  write(*,'(A,I0,A,I0,A)') 'atomic_write: ', checks, ' checks, ', failures, ' failed'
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

  subroutine sh(cmd)
    character(len=*), intent(in) :: cmd
    integer :: es
    call execute_command_line(cmd, exitstat=es)
    if (es /= 0) write(*,'(A)') 'command failed: '//cmd
  end subroutine sh

  logical function test(expr)
    character(len=*), intent(in) :: expr
    integer :: es
    call execute_command_line(expr, exitstat=es)
    test = (es == 0)
  end function test

  subroutine fresh
    call sh('rm -rf '//D//' && mkdir '//D)
  end subroutine fresh

  ! The directory holds these names and no other
  logical function holds(names)
    character(len=*), intent(in) :: names
    holds = test('test "$(ls '//D//' | tr "\n" " ")" = "'//names//' "')
    if (.not.holds) call execute_command_line('ls '//D)
  end function holds

  subroutine field(o, value, nb)
    type(orion_data), intent(out) :: o
    real(R8P),        intent(in)  :: value
    integer,          intent(in)  :: nb
    integer :: b
    allocate(o%block(nb))
    do b = 1, nb
      write(o%block(b)%name,'(A,I0)') 'Block', b
      o%block(b)%Ni = 3 ; o%block(b)%Nj = 3 ; o%block(b)%Nk = 3
      allocate(o%block(b)%mesh(3,0:3,0:3,0:3), source=value)
      allocate(o%block(b)%vars(2,3,3,3), source=value)
    enddo
    o%solutiontime = value
  end subroutine field

  integer function put(kind, value, mode, path) result(err)
    character(len=*), intent(in) :: kind, mode, path
    real(R8P),        intent(in) :: value
    type(orion_data)  :: o
    character(len=10) :: names
    call field(o, value, 2)
    names = 'v1 v2'
    if (kind == 'p3d') then
      o%p3d%format = 'ascii'
      err = p3d_write_multiblock(o, path//'.p3d', mode=mode)
    else
      o%tec%format = merge('ascii ', 'binary', kind == 'tec')
      err = tec_write_structured_multiblock(orion=o, varnames=names, filename=path//'.'//kind, mode=mode)
    endif
  end function put

  integer function put_vtk(value, mode, nb) result(err)
    real(R8P),        intent(in) :: value
    character(len=*), intent(in) :: mode
    integer,          intent(in) :: nb
    type(orion_data)  :: o
    character(len=10) :: names
    call field(o, value, nb)
    names = 'v1 v2'
    o%vtk%format = 'raw'
    err = vtk_write_structured_multiblock(orion=o, vtspath=D//'/f', vtmpath=D//'/f', varnames=names, mode=mode)
  end function put_vtk

  ! The value that every block of the VTK output holds; -1 when it cannot be read, the blocks differ or a block does not have
  ! its name, the same in both sets
  real(R8P) function vtk_value() result(v)
    type(orion_data)   :: o
    integer :: b
    v = -1._R8P
    o%vtk%format = 'raw'
    if (vtk_read_structured_multiblock(orion=o, vtspath=D//'/', vtmpath=D//'/f') /= 0) return
    do b = 1, size(o%block)
      if (trim(o%block(b)%name) /= 'fBlock'//achar(iachar('0')+b)) return
      if (.not.all(o%block(b)%vars == o%block(1)%vars(1,1,1,1))) return
    enddo
    v = o%block(1)%vars(1,1,1,1)
  end function vtk_value

  subroutine part_names
    call check(atomic_part_name('OUTPUT/gas-field.tec') == 'OUTPUT/gas-field.part.tec', 'name: before the extension')
    call check(atomic_part_name('a.b/field') == 'a.b/field.part', 'name: a dot of a directory is no extension')
    call check(atomic_part_name('x/.hidden') == 'x/.hidden.part', 'name: a leading dot is no extension')
    call check(atomic_part_name('f1.2.szplt', '') == 'f1.2.part.szplt', 'name: the last extension; a blank mode is true')
    call check(atomic_part_name('f.tec', 'false') == 'f.tec', 'name: the final name in place')
    call check(atomic_mode_valid('') .and. atomic_mode_valid('nosync') .and. .not.atomic_mode_valid('False '), 'mode: values')
  end subroutine part_names

  subroutine single_file(kind)
    character(len=*), intent(in) :: kind
    character(len=:), allocatable :: f
    integer :: m
    f = 'f.'//kind
    do m = 1, 3
      call fresh
      call check(put(kind, 1._R8P, trim(modes(m)), D//'/f') == 0, kind//' '//modes(m)//': first write')
      call sh('ln '//D//'/'//f//' '//D//'/old')
      call check(put(kind, 2._R8P, trim(modes(m)), D//'/f') == 0, kind//' '//modes(m)//': second write')
      call check(holds(f//' old'), kind//' '//modes(m)//': no temporary file is left')
      ! A second name of the old file tells a new file from one written in place
      call check(test('cmp -s '//D//'/'//f//' '//D//'/old') .eqv. (m == 3), kind//' '//modes(m)//': new file or in place')
    enddo
    ! The temporary name is taken by a directory: the open fails, for any user
    call fresh
    call check(put(kind, 1._R8P, 'true', D//'/f') == 0, kind//': write before the failure')
    call sh('cp '//D//'/'//f//' '//D//'/old && mkdir '//D//'/f.part.'//kind)
    call check(put(kind, 2._R8P, 'true', D//'/f') /= 0, kind//': a failed write gives a nonzero value')
    call check(test('cmp -s '//D//'/'//f//' '//D//'/old'), kind//': a failed write leaves the previous file')
    ! The final name is taken by a directory
    call fresh
    call sh('mkdir '//D//'/'//f)
    call check(put(kind, 2._R8P, 'true', D//'/f') /= 0, kind//': a directory with the final name: a nonzero value')
    call check(put(kind, 2._R8P, 'maybe', D//'/g') == 1 .and. holds(f), kind//': an unknown mode is refused, nothing is left')
  end subroutine single_file

  subroutine vtk_sets
    integer :: m
    do m = 1, 2
      call fresh
      call check(put_vtk(1._R8P, trim(modes(m)), 2) == 0, 'vtk: write 1')
      call check(holds('f.vtm fBlock1.vts fBlock2.vts') .and. vtk_value() == 1._R8P, 'vtk: the first set')
      call check(put_vtk(2._R8P, trim(modes(m)), 2) == 0, 'vtk: write 2')
      call check(holds('f.vtm fBlock1.b.vts fBlock2.b.vts') .and. vtk_value() == 2._R8P, 'vtk: the second set alone')
      call check(put_vtk(3._R8P, trim(modes(m)), 2) == 0, 'vtk: write 3')
      call check(holds('f.vtm fBlock1.vts fBlock2.vts') .and. vtk_value() == 3._R8P, 'vtk: the first set again')
    enddo
    call check(put_vtk(4._R8P, 'maybe', 2) == 1 .and. vtk_value() == 3._R8P, 'vtk: an unknown mode is refused')
  end subroutine vtk_sets

  ! In place: the set on disk is written over, whichever it is, so that no second copy is needed
  subroutine vtk_in_place
    call fresh
    call check(put_vtk(1._R8P, 'false', 2) == 0 .and. put_vtk(2._R8P, 'false', 2) == 0, 'vtk in place: writes')
    call check(holds('f.vtm fBlock1.vts fBlock2.vts') .and. vtk_value() == 2._R8P, 'vtk in place: the first set')
    call check(put_vtk(3._R8P, 'true', 2) == 0 .and. put_vtk(4._R8P, 'false', 2) == 0, 'vtk in place: after a switch')
    call check(holds('f.vtm fBlock1.b.vts fBlock2.b.vts') .and. vtk_value() == 4._R8P, 'vtk in place: the second set')
  end subroutine vtk_in_place

  subroutine vtk_failure
    call fresh
    call check(put_vtk(1._R8P, 'true', 2) == 0, 'vtk failure: write 1')
    call sh('mkdir '//D//'/fBlock2.b.vts')
    call check(put_vtk(2._R8P, 'true', 2) /= 0, 'vtk failure: a block file: a nonzero value')
    call check(vtk_value() == 1._R8P .and. holds('f.vtm fBlock1.vts fBlock2.b.vts fBlock2.vts'), &
               'vtk failure: a block file: the previous set stays, the new files are removed')
    call sh('rmdir '//D//'/fBlock2.b.vts && mkdir '//D//'/f.part.vtm')
    call check(put_vtk(2._R8P, 'true', 2) /= 0, 'vtk failure: the .vtm: a nonzero value')
    call check(vtk_value() == 1._R8P .and. holds('f.part.vtm f.vtm fBlock1.vts fBlock2.vts'), &
               'vtk failure: the .vtm: the previous set stays, the new files are removed')
  end subroutine vtk_failure

  subroutine vtk_fewer_blocks
    call fresh
    call sh('touch '//D//'/other.vts')
    call check(put_vtk(1._R8P, 'true', 3) == 0 .and. put_vtk(2._R8P, 'true', 1) == 0, 'vtk: from 3 blocks to 1')
    call check(holds('f.vtm fBlock1.b.vts other.vts') .and. vtk_value() == 2._R8P, 'vtk: no file of the old blocks is left')
  end subroutine vtk_fewer_blocks

  ! The .vtm of a numbered output put back under the name of another one, as for a restart: the files that it lists belong to
  ! the numbered output, whose .vtm is still there
  subroutine vtk_other_output
    type(orion_data)  :: o
    character(len=10) :: names
    call fresh
    call field(o, 5._R8P, 2)
    names = 'v1 v2'
    o%vtk%format = 'raw'
    call check(vtk_write_structured_multiblock(orion=o, vtspath=D//'/f2', vtmpath=D//'/f2', varnames=names) == 0, &
               'vtk other output: the numbered output')
    call sh('cp '//D//'/f2.vtm '//D//'/f.vtm')
    call check(put_vtk(1._R8P, 'true', 2) == 0 .and. put_vtk(2._R8P, 'true', 2) == 0, 'vtk other output: writes')
    call check(holds('f.vtm f2.vtm f2Block1.vts f2Block2.vts fBlock1.b.vts fBlock2.b.vts') .and. vtk_value() == 2._R8P, &
               'vtk other output: the files of the numbered output stay')
  end subroutine vtk_other_output

  subroutine links_and_pipes
    call fresh
    call sh('touch '//D//'/target.tec && ln -s target.tec '//D//'/f.tec')
    call check(put('tec', 1._R8P, 'true', D//'/f') == 0, 'link: write')
    call check(test('test -L '//D//'/f.tec -a -s '//D//'/target.tec') .and. holds('f.tec target.tec'), &
               'link: it stays a link, and its target holds the data')
    call sh('rm '//D//'/* && mkfifo '//D//'/f.tec && (timeout 5 cat '//D//'/f.tec > /dev/null 2>&1 &)')
    call check(put('tec', 1._R8P, 'true', D//'/f') == 0 .and. test('test -p '//D//'/f.tec'), 'pipe: it stays a pipe')
  end subroutine links_and_pipes

  subroutine cleaning
    integer :: n
    call fresh
    call sh('cd '//D//' && touch f.tec f.part.tec f12.part.szplt f.part f7.part.vtm g.part.tec f-x.part.tec f.part.a.b f.party .part.tec'// &
            ' && mkdir f3.part.tec')
    call atomic_clean(D//'/f', n)
    call check(n == 5, 'clean: the number of files removed')
    call check(holds('f.part.a.b f.party f.tec f3.part.tec g.part.tec'), &
               'clean: only the temporary files of the outputs that begin with the stem')
    call atomic_clean('no_such_dir/f', n)
    call check(n == 0, 'clean: a directory that does not exist')
  end subroutine cleaning

  ! A writer outside ORION, as the header of Lib_AtomicFile shows it
  subroutine outside_writer
    character(len=:), allocatable :: part
    integer :: u, err
    call fresh
    call sh('echo old > '//D//'/x.bin')
    part = atomic_part_name(D//'/x.bin')
    open(newunit=u, file=part, access='stream', form='unformatted', status='replace', action='write', iostat=err)
    write(u, iostat=err) 'new'
    close(u, iostat=err)
    call check(test('grep -q old '//D//'/x.bin'), 'outside writer: the previous file until the commit')
    call check(atomic_commit(part, D//'/x.bin') == 0, 'outside writer: commit')
    call check(test('grep -q new '//D//'/x.bin') .and. holds('x.bin'), 'outside writer: the new file after it')
    call check(atomic_commit(D//'/none.part.bin', D//'/x.bin') /= 0 .and. test('grep -q new '//D//'/x.bin'), &
               'outside writer: a commit without its file is an error, the final file stays')
    call sh('touch '//D//'/y.part.bin')
    call check(atomic_commit(D//'/y.part.bin', D//'/none/y.bin') /= 0 .and. holds('x.bin'), &
               'outside writer: a rename that fails is an error, and the temporary file is removed')
  end subroutine outside_writer

end program atomic_write
