program atomic_kill
  !---------------------------------------------------------------------------------------------------------------------------------
  !> A run killed while it writes over an output leaves the previous file or the new one, whole. The program starts itself as a
  !> writer (atomic_kill loop <kind>), which writes the same output again and again, the n-th time with every value equal to n,
  !> kills it (SIGKILL) after a delay that changes from one round to the next, and reads the output: every value of every block
  !> must be the same number. Exit status 0 when every round passes, 1 otherwise.
  !> Defect: up to v2.2.0 the writers open the final name, so the output of a killed run is cut, or, for a set of VTK block
  !> files, mixes two solutions.
  !---------------------------------------------------------------------------------------------------------------------------------
  use IR_Precision
  use Lib_ORION_data
  use Lib_Tecplot, only: tec_write_structured_multiblock, tec_read_structured_multiblock
  use Lib_PLOT3D,  only: p3d_write_multiblock, p3d_read_multiblock
  use Lib_VTK,     only: vtk_write_structured_multiblock, vtk_read_structured_multiblock
  implicit none
  integer, parameter :: ROUNDS = 12, NB = 4, NC = 24
  character(len=8), parameter :: kinds(4) = ['tec     ', 'p3d     ', 'vtk     ', 'szplt   ']
  character(len=512) :: exe, arg, kind
  character(len=200) :: cmd
  character(len=8)   :: delay
  integer :: k, r, n, err, failed, total, nk

  call get_command_argument(0, exe)
  call get_command_argument(1, arg)
  if (trim(arg) == 'loop') then
    call get_command_argument(2, kind)
    n = 1
    do
      n = n + 1
      if (write_all(trim(kind), n) /= 0) stop 2
    enddo
  endif

  nk = 3
#ifdef TECIO
  nk = 4
#endif
  total = 0
  do k = 1, nk
    if (write_all(trim(kinds(k)), 1) /= 0) stop 1
    ! A whole output that the reader refuses would count as broken in every round
    if (.not.whole(trim(kinds(k)))) then
      write(*,'(A)') 'FAILED: '//trim(kinds(k))//': the output of a writer that ended cannot be read back'
      total = total + 1
      cycle
    endif
    failed = 0
    do r = 1, ROUNDS
      write(delay,'(F5.3)') 0.150_R8P + 0.013_R8P*r
      cmd = 'timeout -s KILL '//trim(adjustl(delay))//' '
      call execute_command_line(trim(cmd)//' "'//trim(exe)//'" loop '//trim(kinds(k))//' > /dev/null 2>&1', exitstat=err)
      ! 137: the writer was killed. Another status is a writer that ended by itself, and the round shows nothing
      if (err /= 137) then
        write(*,'(A,I0)') 'FAILED: '//trim(kinds(k))//': the writer was not killed, status ', err
        failed = failed + 1
      elseif (.not.whole(trim(kinds(k)))) then
        failed = failed + 1
      endif
    enddo
    write(*,'(A,I0,A,I0,A)') 'atomic_kill: '//trim(kinds(k))//': ', failed, ' broken outputs in ', ROUNDS, ' killed runs'
    total = total + failed
  enddo
  if (total > 0) stop 1

contains

  integer function write_all(what, n) result(err)
    character(len=*), intent(in) :: what
    integer,          intent(in) :: n
    type(orion_data)  :: o
    character(len=10) :: names
    integer :: b
    allocate(o%block(NB))
    do b = 1, NB
      write(o%block(b)%name,'(A,I0)') 'Block', b
      o%block(b)%Ni = NC ; o%block(b)%Nj = NC ; o%block(b)%Nk = NC
      allocate(o%block(b)%mesh(3,0:NC,0:NC,0:NC), source=real(n,R8P))
      allocate(o%block(b)%vars(2,NC,NC,NC), source=real(n,R8P))
    enddo
    o%solutiontime = real(n,R8P)
    names = 'v1 v2'
    err = 1
    select case(what)
    case('tec')
      o%tec%format = 'ascii'
      err = tec_write_structured_multiblock(orion=o, varnames=names, filename='kill.tec')
    case('szplt')
      o%tec%format = 'binary'
      err = tec_write_structured_multiblock(orion=o, varnames=names, filename='kill.szplt')
    case('p3d')
      o%p3d%format = 'ascii'
      err = p3d_write_multiblock(o, 'kill.p3d')
    case('vtk')
      o%vtk%format = 'raw'
      err = vtk_write_structured_multiblock(orion=o, vtspath='kill-', vtmpath='kill', varnames=names)
    end select
  end function write_all

  ! Whether the output is one whole solution
  logical function whole(what)
    character(len=*), intent(in) :: what
    type(orion_data)   :: o
    real(R8P) :: ref
    integer   :: b, err
    whole = .false.
    err = 1
    select case(what)
    case('tec')
      err = tec_read_structured_multiblock(orion=o, filename='kill.tec')
    case('szplt')
      err = tec_read_structured_multiblock(orion=o, filename='kill.szplt')
    case('p3d')
      err = p3d_read_multiblock(o, 'kill.p3d')
    case('vtk')
      o%vtk%format = 'raw'
      err = vtk_read_structured_multiblock(orion=o, vtspath='', vtmpath='kill')
    end select
    if (err /= 0) return
    if (.not.allocated(o%block)) return
    if (size(o%block) /= NB) return
    ref = o%block(1)%mesh(1,0,0,0)
    do b = 1, NB
      if (.not.all(o%block(b)%mesh == ref)) return
      if (what == 'p3d') cycle
      if (.not.allocated(o%block(b)%vars)) return
      if (.not.all(o%block(b)%vars == ref)) return
    enddo
    whole = .true.
  end function whole

end program atomic_kill
