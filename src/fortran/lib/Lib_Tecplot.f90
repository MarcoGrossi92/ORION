!> \addtogroup Library
!> @{
!> \defgroup Lib_TecplotLibrary Lib_Tecplot
!> @}

!> \brief Pure Fortran (2003+) library to write data conforming the Tecplot standard.
!> \details Provides comprehensive routines for reading and writing Tecplot structured multiblock and point data files.
!> Supports both ASCII and binary (with TecIO library) formats for ORION data structures.
!> \ingroup Lib_TecplotLibrary
module Lib_Tecplot
  use, intrinsic:: ISO_FORTRAN_ENV, only: stdout => OUTPUT_UNIT, stderr => ERROR_UNIT ! Standard output/error logical units.
  use IR_Precision
  use Lib_ORION_data
  use Lib_AtomicFile, only: atomic_mode_valid, atomic_part_name, atomic_close, atomic_commit, atomic_abort, &
                            atomic_size, atomic_took
  ! The Tecplot ASCII readers read every line whole, whatever its length: a zone header holds the block name
  use strings, only: read_whole_line
  implicit none
# if defined(TECIO)
  include "tecio.f90"
# endif
  private

  public:: tec_write_structured_multiblock
  public:: tec_read_structured_multiblock


contains

  !> \brief Compute domain dimensions for Tecplot output.
  !> \details Calculates dimension bounds for node-centered and cell-centered data based on block size and boundary conditions.
  !> The boundary condition cells (bc) are a layer of gc cells around the block in each direction in which it has cells
  !> (N > 0), and only for variables at the cells (node false): a direction with one plane of nodes, such as k of a
  !> two-dimensional block, has no such layer.
  !> \param[in] node Whether data is node-centered (.true.) or cell-centered (.false.)
  !> \param[in] bc Whether boundary conditions are included
  !> \param[in] Nx, Ny, Nz Block dimensions in each direction
  !> \param[in] gc Ghost cell width
  !> \param[out] ni1,ni2,nj1,nj2,nk1,nk2 Bounds for node-centered data
  !> \param[out] ci1,ci2,cj1,cj2,ck1,ck2 Bounds for cell-centered data
  subroutine compute_dimensions(node,bc,Nx,Ny,Nz,gc,ni1,ni2,nj1,nj2,nk1,nk2,ci1,ci2,cj1,cj2,ck1,ck2)
    implicit none
    logical, intent(in) :: node 
    logical, intent(in) :: bc 
    integer, intent(IN) :: Nx, Ny, Nz, gc          ! Block-level data.
    integer, intent(OUT):: ni1,ni2,nj1,nj2,nk1,nk2 ! Bounds of dimensions of node-centered data.
    integer, intent(OUT):: ci1,ci2,cj1,cj2,ck1,ck2 ! Bounds of dimensions of cell-centered data.
    integer :: gi, gj, gk                          ! Width of the layer of ghost cells in each direction.
    if (node) then
      ni1 = 0 ; ni2 = Nx
      nj1 = 0 ; nj2 = Ny
      nk1 = 0 ; nk2 = Nz

      ci1 = 0 ; ci2 = Nx
      cj1 = 0 ; cj2 = Ny
      ck1 = 0 ; ck2 = Nz
    else
      gi = 0 ; gj = 0 ; gk = 0
      if (bc) then
        if (Nx > 0) gi = gc
        if (Ny > 0) gj = gc
        if (Nz > 0) gk = gc
      endif
      ni1 = 0 - gi ; ni2 = Nx + gi
      nj1 = 0 - gj ; nj2 = Ny + gj
      nk1 = 0 - gk ; nk2 = Nz + gk

      ci1 = 1 - gi ; ci2 = Nx + gi
      cj1 = 1 - gj ; cj2 = Ny + gj
      ck1 = 1 - gk ; ck2 = Nz + gk
    endif
    ! If 2D domain -> nk = 0; ck = 1 
    if (nk1+nk2==0) then
      ck2 = 1; ck1 = 1
    endif
  endsubroutine compute_dimensions
  !> @}

  !> \ingroup Lib_PostProcessingPublicProcedure
  !> @{
  !> \brief Write ORION structured multiblock data to Tecplot file.
  !> \details Exports ORION block data in Tecplot structured format (ASCII or binary).
  !> Supports both node-centered and cell-centered data with optional boundary conditions.
  !> \param[in] orion ORION data structure containing blocks to write
  !> \param[in] varnames Variable names string (optional): the names of the variables written, separated by blanks, tabs or
  !> commas (double quotes count as blanks, so a name holds none of them), as many as the variables written (Nvars, or
  !> size(vars,1); none when block 1 has no vars): otherwise the function returns 1 and writes nothing
  !> \param[in] filename Output file name (must end with .dat, .tec, .plt, or .szplt)
  !> \param[in] Nvars Number of variables to write (optional, default: all), the first Nvars of vars: from 0 to size(vars,1),
  !> 0 when block 1 has no vars (a write of the mesh only),
  !> otherwise the function returns 1 and writes nothing; every block holds them (size(vars,1) of each block at least the
  !> number written), otherwise the function returns 1 and writes nothing
  !> \param[in] cycle Optional step number, written as the data set auxiliary data CYCLE
  !> \param[in] fldnames,fldvalues Optional names and values of real scalars, each written as data set auxiliary data with its
  !> name, as vtk_write_structured_multiblock writes them as field data. They go together and have the same size, and each
  !> name must be one that an auxiliary data item can hold (aux_names_valid): otherwise the function returns 1 and writes
  !> nothing
  !> \param[in] mode Optional: how the file takes the place of the previous one, 'true' (default), 'nosync' or 'false', as in
  !> Lib_AtomicFile; another value: the function returns 1 and writes nothing. Unless it is 'false', a write that fails leaves
  !> the previous file as it was
  !> \return err Error code (0 if successful; 1 for a binary file name whose extension is neither .plt nor .szplt; for a
  !> binary file, the nonzero status of the first TecIO call that fails, which ends the write and closes the file; the errno
  !> of a complete file that could not take its final name)
  function tec_write_structured_multiblock(orion,varnames,filename,Nvars,cycle,fldnames,fldvalues,mode) result(err)
    implicit none
    type(orion_data), intent(in)              :: orion
    character(len=*), intent(in), optional    :: varnames
    character(len=*), intent(in)              :: filename
    integer, intent(in), optional             :: Nvars
    integer(I4P), intent(in), optional        :: cycle
    character(len=*), intent(in), optional    :: fldnames(:)
    real(R8P), intent(in), optional           :: fldvalues(:)
    character(len=*), intent(in), optional    :: mode
    integer :: err
    character(len=:), allocatable :: part   ! name of the file while it is written

    if (.not.atomic_mode_valid(mode)) then
      write(stderr,'(A)') 'TECPLOT WRITE ERROR: mode "'//trim(mode)//'" is not true, nosync or false. Nothing is written.'
      err = 1
      return
    endif
    part = atomic_part_name(filename, mode)
    err = write_file(orion,varnames,part,Nvars,cycle,fldnames,fldvalues)
    if (err /= 0) then
      call atomic_abort(part, filename)
      return
    endif
    err = atomic_commit(part, filename, mode)
    if (err /= 0) then
      write(stderr,'(A,I0,A)') 'TECPLOT WRITE ERROR: the file written cannot take its name (errno = ', err, ').'
      write(stderr,'(A)') 'File: '//trim(filename)
    endif
  endfunction tec_write_structured_multiblock


  !> Write the file of tec_write_structured_multiblock (same arguments) under the name filename, and close it.
  function write_file(orion,varnames,filename,Nvars,cycle,fldnames,fldvalues) result(err)
    implicit none
    type(orion_data), intent(in)              :: orion
    character(len=*), intent(in), optional    :: varnames
    character(len=*), intent(in)              :: filename !< File name of the output file.
    integer, intent(in), optional             :: Nvars    !< Input number of variables saved.
    integer(I4P), intent(in), optional        :: cycle    !< Step number, written as the data set auxiliary data CYCLE.
    character(len=*), intent(in), optional    :: fldnames(:)  !< Names of real scalars, written as data set auxiliary data.
    real(R8P), intent(in), optional           :: fldvalues(:) !< Values of the scalars of fldnames.
    logical :: meshonly, time_accurate
    integer :: err
# if defined(TECIO)
    integer, external::               tecini142,    &     ! |
                                      tecauxstr142, &     ! |
                                      teczne142,    &     ! | Tecplot external functions.
                                      tecdatd142,   &     ! |
                                      tecend142           ! |
    character(1), parameter:: tecendrec = char(0) !< End-character for binary-record end.
    integer::                 fileFormat          !< 0 == PLT, 1 == SZPLT
# endif
    character(32768)::        tecvarname          !< Variables name for tecplot header file.
    character(len=:), allocatable:: teczoneheader !< Tecplot string of zone header, of any length: the block name is in it.
    character(500)::          tecvarform          !< Format for variables for tecplot file.
    integer, allocatable::    tecvarloc(:)        !< Tecplot array of variables location.
    character(500)::          tecvarlocstr        !< Tecplot string of variables location.
    integer, allocatable::    tecnull(:)          !< Tecplot null array.
    integer::                 tecunit             !< Free logic unit of tecplot file.
    integer(I8P)::            length              !< Size of the file before and after a long record.
    integer::                 Debug      = 0
    integer::                 VIsDouble  = 0
    integer::                 FileType   = 0
    integer::                 Nvar                !< Internal number of variables saved.
    integer::                 nv1                 !< Number of the variables of block 1 (0 when it has no vars).
    integer::                 ndir                !< Internal number of dimensions.
    integer::                 Nblocks             !< Number of blocks.
    integer::                 b                   !< Counter.
    integer::                 d, n                !< Counters of the directions of the mesh, and nodes in one.
    integer::                 nvb                 !< Number of the variables of a block.
    integer::                 ncb                 !< Number of the coordinates of a block.
    integer::                 NvarTot
    integer::                 gc
    real(R8P)::               time_
    integer::                 ifld                !< Counter of the named scalars.
    character(DR_P)::         auxvalue            !< Value of a data set auxiliary data item.

    ! The named scalars go with their values, and their names must be ones that the auxiliary data can hold: otherwise
    ! nothing is written
    if (present(fldnames) .neqv. present(fldvalues)) then
      err = 1
      return
    endif
    if (present(fldnames)) then
      if (size(fldnames) /= size(fldvalues) .or. .not.aux_names_valid(fldnames)) then
        err = 1
        return
      endif
    endif

    ! Preliminary operations
    FileType   = 0
    Debug      = 0
    VIsDouble  = 0
    if (orion%tec%double) VIsDouble = 1   ! 64-bit storage in .plt/.szplt (the data are handed to TecIO as double anyway)
    if (allocated(orion%block(1)%vars) .and. .not.present(Nvars)) then
      meshonly = .false.
      Nvar = size(orion%block(1)%vars,1)
    elseif (allocated(orion%block(1)%vars) .and. present(Nvars)) then
      meshonly = .false.
      Nvar = Nvars
    elseif (.not.allocated(orion%block(1)%vars)) then
      meshonly = .true.
      Nvar = 0
    endif
    ! Nvars is a number of the variables that vars holds: the writer takes the first Nvars of them, and a larger Nvars read
    ! past the end of vars, a negative one wrote past the end of the locations of the variables of a binary file (tecvarloc).
    ! A block 1 without vars holds none, so Nvars is 0 there: another value was taken for a write of the mesh only
    if (present(Nvars)) then
      nv1 = 0
      if (allocated(orion%block(1)%vars)) nv1 = size(orion%block(1)%vars,1)
      if (Nvars < 0 .or. Nvars > nv1) then
        write(stderr,'(A,I0,A,I0,A)') 'TECPLOT WRITE ERROR: Nvars = ', Nvars, ', not a number of the variables of vars (0 to ', &
          nv1, '). Nothing is written.'
        write(stderr,'(A)') 'File: '//trim(filename)
        err = 1
        return
      endif
    endif
    ! Every block holds the variables written: the writer takes vars(1:Nvar,...) of each block, so a block with fewer variables
    ! (or none) than block 1, or than Nvars, was read past the end of its vars
    if (.not.meshonly) then
      do b = 2, size(orion%block)
        nvb = 0
        if (allocated(orion%block(b)%vars)) nvb = size(orion%block(b)%vars,1)
        if (nvb < Nvar) then
          write(stderr,'(A,I0,A,I0,A,I0,A)') 'TECPLOT WRITE ERROR: block ', b, ': number of variables in vars: ', nvb, &
            '; number of variables written: ', Nvar, '. Nothing is written.'
          write(stderr,'(A)') 'File: '//trim(filename)
          err = 1
          return
        endif
      enddo
    endif
    ! Every block holds the coordinates of block 1: the writer takes their number from block 1 and writes mesh(1:ndir,...) of
    ! each block, so a block with fewer coordinates was read past the end of its mesh, and one with more lost the others
    do b = 2, size(orion%block)
      ncb = 0
      if (allocated(orion%block(b)%mesh)) ncb = size(orion%block(b)%mesh,1)
      if (ncb /= size(orion%block(1)%mesh,1)) then
        write(stderr,'(A,I0,A,I0,A,I0,A)') 'TECPLOT WRITE ERROR: block ', b, ': number of coordinates in mesh: ', ncb, &
          '; number of coordinates written: ', size(orion%block(1)%mesh,1), '. Nothing is written.'
        write(stderr,'(A)') 'File: '//trim(filename)
        err = 1
        return
      endif
    enddo
    ! The names given are as many as the variables written: TecIO takes the number of names (with the coordinates) as that of
    ! the values of each zone, and in a .plt file it writes the values beyond them past the end of its buffers. A write of the
    ! mesh only writes no variable (Nvar is 0): names given to it were left out
    if (present(varnames)) then
      if (names_in(varnames) /= Nvar) then
        write(stderr,'(A,I0,A,I0,A)') 'TECPLOT WRITE ERROR: number of names in varnames: ', names_in(varnames), &
          '; number of variables written: ', Nvar, '. Nothing is written.'
        write(stderr,'(A)') 'File: '//trim(filename)
        err = 1
        return
      endif
    endif
    Nblocks = size(orion%block)
    ndir = size(orion%block(1)%mesh, 1)
    gc = 1
    ! Boundary condition cells (variables at the cells only): the mesh of each block holds the layer of gc cells around the
    ! block, from index -gc, in each direction in which it has more than one plane of nodes; the writer writes it whole, so that
    ! a mesh without the layer would be read past its bounds
    if (orion%tec%bc .and. .not.orion%tec%node) then
      do b = 1, Nblocks
        do d = 2, 4
          n = size(orion%block(b)%mesh,d)
          if (n > 1) then
            if (n < 2*gc+2 .or. lbound(orion%block(b)%mesh,d) /= -gc) then
              write(stderr,'(A,I0,A,I0,A)') 'TECPLOT WRITE ERROR: block ', b, ': orion%tec%bc is set, and index ', d-1, &
                ' of its mesh does not hold the layer of boundary condition cells:'
              write(stderr,'(A)') 'it must run from -1 over 4 nodes or more.'
              write(stderr,'(A)') 'Nothing is written.'
              write(stderr,'(A)') 'File: '//trim(filename)
              err = 1
              return
            endif
          endif
        enddo
      enddo
    endif
    ! allocating dynamic arrays
    allocate(tecvarloc(1:ndir+Nvar))
    allocate(tecnull(1:ndir+Nvar))
    ! initializing tecplot variables
    call tec_init()
    ! time: written with its sign. A negative solutiontime marks a steady solution (minus the iteration count of the run, for
    ! instance), whose zones are static; the zones of a time-accurate solution (solutiontime >= 0) belong to the strand of
    ! their block
    time_ = orion%solutiontime
    time_accurate = (time_ >= 0._R8P)
    ! initializing tecplot file
    select case(orion%tec%format)
    case('binary')
#   if defined(TECIO)
      ! The format is that of the extension of the name (file_extension)
      select case(file_extension(filename))
      case('plt')
        fileFormat = 0
      case('szplt')
        fileFormat = 1
      case default
        ! A name whose extension is neither .plt nor .szplt is refused, with the return value 1, before a file is opened
        write(stderr,'(A)')'File name to be written = "'//trim(filename)//'"'
        write(stderr,'(A)')'Tecplot binary file must end with ".plt" or ".szplt"'
        err = 1
        return
      end select
      ! Each TecIO call is checked: the first that fails ends the write (tec_failed)
      err = tecini142(tecendrec,trim(tecvarname)//tecendrec,trim(filename)//tecendrec,'.'//tecendrec,fileFormat,FileType,Debug,VIsDouble)
      if (tec_failed(err, 'tecini142', close_file=.false.)) return
      ! The data set auxiliary data Time keeps the absolute value of the time, as before
      err = tecauxstr142("Time"//tecendrec,trim(str(n=abs(time_)))//tecendrec)
      if (tec_failed(err, 'tecauxstr142')) return
      ! The step number and the named scalars, each a data set auxiliary data item, the scalars with 17 significant digits
      if (present(cycle)) then
        write(auxvalue,'(I0)') cycle
        err = tecauxstr142("CYCLE"//tecendrec,trim(auxvalue)//tecendrec)
        if (tec_failed(err, 'tecauxstr142')) return
      endif
      if (present(fldnames)) then
        do ifld = 1, size(fldnames)
          write(auxvalue,FR_P) fldvalues(ifld)
          err = tecauxstr142(trim(adjustl(fldnames(ifld)))//tecendrec,trim(adjustl(auxvalue))//tecendrec)
          if (tec_failed(err, 'tecauxstr142')) return
        enddo
      endif
#   else
      error stop "You can not write in binary format without compiling against TecIO"
#   endif
    case('ascii')
      ! A file that cannot be opened (a directory that does not exist, no permission) is an error of the call, not of the program
      open(newunit=tecunit,file=trim(filename),iostat=err)
      if (err /= 0) then
        write(stderr,'(A,I0,A)') 'TECPLOT WRITE ERROR: cannot open the file (iostat = ', err, '). Nothing is written.'
        write(stderr,'(A)') 'File: '//trim(filename)
        return
      endif
      ! The names of the variables are one record, which can be long. It begins the file, whatever a previous one holds
      length = 0_I8P
      write(tecunit,'(A)',iostat=err)trim(tecvarname)
      if (err == 0) err = atomic_took(tecunit,length)
      if (err /= 0) then
        call ascii_failed()
        return
      endif
    end select
    ! writing data blocks
    do b=1,Nblocks
      err = tec_blk_data(b = b)
      ! The TecIO call of the block that failed has ended the write of a binary file and closed it
      if (err /= 0 .and. orion%tec%format == 'binary') return
      if (err /= 0) then
        call ascii_failed()
        return
      endif
    enddo
    ! finalizing tecplot file
    select case(orion%tec%format)
    case('binary')
# if defined(TECIO)
      err = tecend142()
      if (tec_failed(err, 'tecend142', close_file=.false.)) return
# endif
    case('ascii')
      ! The step number and the named scalars, each a data set auxiliary data record, after the zones: the records of a file
      ! come in any order
      if (present(cycle)) then
        write(auxvalue,'(I0)') cycle
        write(tecunit,'(A)',iostat=err)'DATASETAUXDATA CYCLE = "'//trim(auxvalue)//'"'
        if (err /= 0) then
          call ascii_failed()
          return
        endif
      endif
      if (present(fldnames)) then
        do ifld = 1, size(fldnames)
          write(auxvalue,FR_P) fldvalues(ifld)
          write(tecunit,'(A)',iostat=err)'DATASETAUXDATA '//trim(adjustl(fldnames(ifld)))//' = "'//trim(adjustl(auxvalue))//'"'
          if (err /= 0) then
            call ascii_failed()
            return
          endif
        enddo
      endif
      ! The last buffered data reach the file when it is closed: a full disk shows here
      err = atomic_close(tecunit)
      if (err /= 0) then
        write(stderr,'(A,I0,A)') 'TECPLOT WRITE ERROR: the file does not hold all the data (status ', err, ').'
        write(stderr,'(A)') 'File: '//trim(filename)
        return
      endif
    end select
    ! deallocating dynamic arrays
    deallocate(tecvarloc)
    deallocate(tecnull)

  contains
    ! A WRITE to the ASCII file failed (err is its iostat): say so, and close the file
    subroutine ascii_failed()
      write(stderr,'(A,I0,A)') 'TECPLOT WRITE ERROR: cannot write to the file (iostat = ', err, '). The file is incomplete.'
      write(stderr,'(A)') 'File: '//trim(filename)
      close(tecunit)
    end subroutine ascii_failed

    subroutine tec_init()
      implicit none
      integer  :: s ! Counter.
      if (.not.meshonly) then
        NvarTot = ndir + Nvar
      else
        NvarTot = ndir
      endif
      select case(orion%tec%format)
      case('binary')
#     if defined(TECIO)
        ! header variables names
        tecvarname = 'x'
        if (ndir>=2) tecvarname = trim(tecvarname)//' y'
        if (ndir==3) tecvarname = trim(tecvarname)//' z'
        if (.not.meshonly) then
          if (present(varnames)) then
            tecvarname = trim(tecvarname)//' '//unquote(trim(varnames))
          else
            do s = 1, Nvar
              tecvarname = trim(tecvarname)//' var'//trim(str(.true.,s))
            enddo
          endif
        endif
        ! variables location
        if (orion%tec%node) then
          tecvarloc = 1
        else
          tecvarloc(1:ndir) = 1 ; tecvarloc(ndir+1:ndir+Nvar)= 0
        endif
        ! null array
        tecnull = 0
#     else
        ! Error termination: a program that asks for a binary file without TecIO ends with a nonzero exit status
        error stop "You can not write in binary format without compiling against TecIO"
#     endif
      case('ascii')
        ! header variables names
        tecvarname = ' VARIABLES = x'
        if (ndir>=2) tecvarname = trim(tecvarname)//' y'
        if (ndir==3) tecvarname = trim(tecvarname)//' z'
        if (.not.meshonly) then
          if (present(varnames)) then
            tecvarname = trim(tecvarname)//' '//unquote(trim(varnames))
          else
            do s = 1, Nvar
              tecvarname = trim(tecvarname)//' var'//trim(str(.true.,s))
            enddo
          endif
        endif
        ! variables output format
        if (.not.meshonly) then
          write(tecvarform,'(A)')'('//trim(str(no_sign=.true.,n=Nvar))//'('//FR_P//',1X))'
        else
          write(tecvarform,'(A)')'('//trim(str(no_sign=.true.,n=3))//'('//FR_P//',1X))'
        endif
        ! variables location: the coordinates alone when no variable is written (Nvars = 0), whose range of cell-centered
        ! variables would be the reversed [ndir+1-ndir], a form that the ranges of the Data Format Guide do not have
        if (.not.meshonly .and. Nvar > 0) then
          if (orion%tec%node) then
            tecvarlocstr = ', VARLOCATION=([1-'//trim(str(.true.,NvarTot))//']=NODAL)'
          else
            if (Nvar==1) then
              tecvarlocstr = ', VARLOCATION=([1-'//trim(str(.true.,ndir))//']=NODAL,['//trim(str(.true.,ndir+1))//']=CELLCENTERED)'
            else
              tecvarlocstr = ', VARLOCATION=([1-'//trim(str(.true.,ndir))//']=NODAL,['//trim(str(.true.,ndir+1))//'-'//trim(str(.true.,NvarTot))//']=CELLCENTERED)'
            endif
          endif
        else
          tecvarlocstr = ', VARLOCATION=([1-'//trim(str(.true.,ndir))//']=NODAL)'
        endif
      end select
    endsubroutine tec_init

    function tec_blk_data(b) result(err)
      implicit none
      integer, intent(IN):: b           ! Block number.
      integer:: err                     ! Error trapping flag: 0 no errors, >0 error occurs.
      integer:: ni1,ni2,nj1,nj2,nk1,nk2 ! Bounds of dimensions of node-centered data.
      integer:: ci1,ci2,cj1,cj2,ck1,ck2 ! Bounds of dimensions of cell-centered data.
      integer:: vi1,vi2,vj1,vj2,vk1,vk2 ! Bounds of the variables as they are written (vars(s,vi1+start:vi2,...)).
      integer:: nnode,ncell             ! Number of nodes and cells.
      integer:: i,j,k,s,d               ! Counters.
      integer:: Nx, Ny, Nz
      integer:: start
      character(DR_P):: timestr          ! The solution time as written in an ASCII zone header.

      Nx = size(orion%block(b)%mesh,2)-1; Ny = size(orion%block(b)%mesh,3)-1; Nz = size(orion%block(b)%mesh,4)-1
      ! With boundary condition cells the arrays hold their layer around the block, in each direction in which they have more
      ! than one plane of nodes: the block is what the layer encloses
      if (orion%tec%bc .and. .not.orion%tec%node) then
        if (Nx > 0) Nx = Nx - 2*gc
        if (Ny > 0) Ny = Ny - 2*gc
        if (Nz > 0) Nz = Nz - 2*gc
      endif
      ! initialize the zone dimensions
      call compute_dimensions(node=orion%tec%node,bc=orion%tec%bc,             &
                              Nx=Nx,Ny=Ny,Nz=Nz,gc=gc,                         &
                              ni1=ni1,ni2=ni2,nj1=nj1,nj2=nj2,nk1=nk1,nk2=nk2, &
                              ci1=ci1,ci2=ci2,cj1=cj1,cj2=cj2,ck1=ck1,ck2=ck2)
      nnode = (ni2-ni1+1)*(nj2-nj1+1)*(nk2-nk1+1)
      ! Cell data: a direction with one plane of nodes (a surface block, such as a face of a volume block) has one layer of
      ! cells, as the variables are written below and as an ordered zone stores its cell-centered values
      ncell = max(ci2-ci1+1,1)*max(cj2-cj1+1,1)*max(ck2-ck1+1,1)
      ! The bounds of the variables, the same in the binary and the ASCII file: the nodes, or the cells from start = 1
      if (.not.meshonly) then
        start = 1
        if (orion%tec%node) start = 0
        vi1 = ni1; vi2 = ni2; vj1 = nj1; vj2 = nj2; vk1 = nk1; vk2 = nk2
        ! Cell data: one layer of cells where a direction has one plane of nodes. Data at the nodes keep that plane
        if (.not.orion%tec%node) then
          if (vi2==0) vi2 = 1
          if (vj2==0) vj2 = 1
          if (vk2==0) vk2 = 1
        endif
        ! Force values if 2D
        if (ndir==2) then
          vk1 = 1-start; vk2 = 1
        endif
        ! Variables whose index range in a direction has the length of the values there but other bounds are taken where
        ! they are, such as the node plane vars(:,:,:,0:0) of a two-dimensional block as the Tecplot readers return it
        call var_range(b, 2, start, vi1, vi2)
        call var_range(b, 3, start, vj1, vj2)
        call var_range(b, 4, start, vk1, vk2)
      endif
      ! writing the block data
      select case(orion%tec%format)
      case('binary')
#     if defined(TECIO)
        ! StrandID: the number of the block for a time-accurate solution, 0 (a static zone) for a steady one
        err = teczne142(trim(orion%block(b)%name)//tecendrec,         &
                        0,                                            &
                        ni2-ni1+1,                                    &
                        nj2-nj1+1,                                    &
                        nk2-nk1+1,                                    &
                        0,                                            &
                        0,                                            &
                        0,                                            &
                        time_,                                        &
                        merge(b, 0, time_accurate),                   &
                        0,                                            &
                        1,                                            & !1=>block,0=>point
                        0,                                            &
                        0,                                            &
                        0,                                            &
                        0,                                            &
                        0,                                            &
                        tecnull(1:NvarTot),                           &
                        tecvarloc(1:NvarTot),                         &
                        tecnull(1:NvarTot),                           &
                        0)
        if (tec_failed(err, 'teczne142')) return
        err=tec_dat(N=nnode,dat=orion%block(b)%mesh(1,ni1:ni2,nj1:nj2,nk1:nk2))
        if (tec_failed(err, 'tecdatd142')) return
        if (ndir>=2) then
          err=tec_dat(N=nnode,dat=orion%block(b)%mesh(2,ni1:ni2,nj1:nj2,nk1:nk2))
          if (tec_failed(err, 'tecdatd142')) return
        endif
        if (ndir==3) then
          err=tec_dat(N=nnode,dat=orion%block(b)%mesh(3,ni1:ni2,nj1:nj2,nk1:nk2))
          if (tec_failed(err, 'tecdatd142')) return
        endif
        if (.not.meshonly) then
          do s=1,Nvar
            err=tec_dat(N=ncell,dat=orion%block(b)%vars(s,vi1+start:vi2,vj1+start:vj2,vk1+start:vk2))
            if (tec_failed(err, 'tecdatd142')) return
          enddo
        endif
#     endif
      case('ascii')
        ! tecplot zone header
        teczoneheader = ' ZONE  T = '//trim(orion%block(b)%name)//            &
                        ', I='//trim(str(no_sign=.true.,n=ni2-ni1+1))//       &
                        ', J='//trim(str(no_sign=.true.,n=nj2-nj1+1))//       &
                        ', K='//trim(str(no_sign=.true.,n=nk2-nk1+1))//       &
                        ', DATAPACKING=BLOCK'//adjustl(trim(tecvarlocstr))
        
        ! The solution time with its sign, and the strand of the block for a time-accurate solution (STRANDID >= 1); the zones
        ! of a steady solution have none: they are static
        write(timestr,FR_P) time_
        teczoneheader = trim(teczoneheader)//', SOLUTIONTIME='//trim(adjustl(timestr))
        if (time_accurate) teczoneheader = trim(teczoneheader)//', STRANDID='//trim(str(.true.,b))
        length = atomic_size(tecunit)
        write(tecunit,'(A)',iostat=err)trim(teczoneheader)
        if (err == 0) err = atomic_took(tecunit,length)
        if (err /= 0) return
        do d=1,ndir
          write(tecunit,FR_P,iostat=err)(((orion%block(b)%mesh(d,i,j,k),i=ni1,ni2),j=nj1,nj2),k=nk1,nk2)
          if (err /= 0) return
        enddo
        if (.not.meshonly) then
          do s=1,Nvar
            write(tecunit,FR_P,iostat=err)(((orion%block(b)%vars(s,i,j,k),i=vi1+start,vi2),j=vj1+start,vj2),k=vk1+start,vk2)
            if (err /= 0) return
          enddo
        endif
      end select
    endfunction tec_blk_data

    !> The index range n1+start:n2 of the variables of block b in direction d (2 for i, 3 for j, 4 for k), as tec_blk_data
    !> computes it, becomes the range the variables have in that direction when it has the same length: the node plane of a
    !> two-dimensional block may be vars(:,:,:,0:0), as the Tecplot readers return it, or vars(:,:,:,1:1). A range of another
    !> length, such as that of variables with ghost cells, is kept: the values taken from variables that the range fitted are
    !> those taken before.
    subroutine var_range(b, d, start, n1, n2)
      implicit none
      integer, intent(in)    :: b, d, start ! Block, dimension of vars, first index of the values (0 nodes, 1 cells).
      integer, intent(inout) :: n1, n2      ! The range n1+start:n2.
      if (size(orion%block(b)%vars,d) == n2-n1-start+1) then
        n1 = lbound(orion%block(b)%vars,d) - start
        n2 = ubound(orion%block(b)%vars,d)
      endif
    endsubroutine var_range

    !> `"a""b"` -> ` a  b `, `a,b` -> `a b`: double quotes, commas, tabs and line ends become blanks, so that the list holds
    !> its names separated by blanks, as TecIO takes them: TecIO splits a list at its line ends, or else at its commas, or else
    !> at its blanks (lib/TecIO/teciosrc/TecioPLT.cpp and TecioData.cpp), and the coordinate names come first in the list.
    pure function unquote(sin) result(sout)
      implicit none
      character(len=*), intent(in) :: sin
      character(len=len(sin))      :: sout
      integer :: i
      do i = 1, len(sin)
        if (scan(sin(i:i), '",'//achar(9)//achar(10)//achar(13)) > 0) then
          sout(i:i) = ' '
        else
          sout(i:i) = sin(i:i)
        endif
      enddo
    endfunction unquote

    !> The number of names of a list, its words once unquote has made its separators blanks.
    pure integer function names_in(list)
      implicit none
      character(len=*), intent(in) :: list
      character(len=len(list))     :: l
      integer :: i
      l = unquote(list)
      names_in = 0
      do i = 1, len(l)
        if (l(i:i) /= ' ' .and. (i == 1 .or. l(max(i-1,1):max(i-1,1)) == ' ')) names_in = names_in + 1
      enddo
    endfunction names_in

#   if defined(TECIO)
    ! Function interface for using "tecdat" function.
    !
    ! The callers hand over a section with a FIXED first index of a rank-4 array
    ! (mesh(1,...), vars(s,...)), which is strided, not contiguous. Declaring
    ! `dat` with an explicit shape would therefore make the compiler pack it
    ! into a temporary at the call -- and ifort puts array temporaries on the
    ! STACK, so any block above ~350k points blew the default 8 MB limit and the
    ! writer died with SIGSEGV. The dummy is assumed-shape (and deliberately NOT
    ! contiguous) so the section arrives as a descriptor with no copy, and the
    ! contiguous buffer TecIO needs is built here, on the heap.
    function tec_dat(N,dat) result(err)
      implicit none
      integer,   intent(IN)  :: N          ! Number of data to save.
      real(R8P), intent(IN)  :: dat(:,:,:) ! Data to save.
      real(R8P), allocatable :: buff(:)    ! Contiguous copy handed to TecIO.
      integer :: err                       ! Error trapping flag: 0 no errors, >0 error occurs.
      integer :: i,j,k,n_                  ! Counters.
      allocate(buff(1:N))
      ! Array element order: i fastest, then j, then k -- the order tecdat expects.
      n_ = 0
      do k=1,size(dat,3); do j=1,size(dat,2); do i=1,size(dat,1)
        n_ = n_ + 1
        buff(n_) = dat(i,j,k)
      enddo; enddo; enddo
      err = tecdatd142(N,buff)
      deallocate(buff)
    endfunction tec_dat

    ! A TecIO call returns a nonzero status when it fails, as for a file that cannot be opened, an auxiliary data name that
    ! TecIO does not take or values that do not fit the zone: the write ends there, as the Data Format Guide advises for the
    ! TecIO writing API (2023 R1, section 6-1.3, p. 175: "writing cannot proceed further and should be aborted"). The status
    ! is the return value (the caller sets it), a message names the call and the file, and the file is closed (one TECEND142
    ! for each TECINI142) unless the call that failed is the one that opens or closes it; what TecIO leaves on disk may be
    ! an incomplete file.
    logical function tec_failed(status, what, close_file)
      implicit none
      integer,          intent(in)           :: status     ! Status of the call: 0 when it did not fail.
      character(len=*), intent(in)           :: what       ! Name of the call.
      logical,          intent(in), optional :: close_file ! Close the file after a failure (default .true.).
      integer :: closed
      tec_failed = (status /= 0)
      if (.not.tec_failed) return
      write(stderr,'(A,I0,A)') 'TECPLOT WRITE ERROR: '//what//' failed (status ', status, ').'
      write(stderr,'(A)') 'File: '//trim(filename)
      if (present(close_file)) then
        if (.not.close_file) return
      endif
      closed = tecend142()
    endfunction tec_failed
#   endif

  endfunction write_file


  !> \brief Read ORION structured multiblock data from Tecplot file.
  !> \details Reads Tecplot structured format files (ASCII or binary) into ORION data structure.
  !> Automatically detects file format based on extension.
  !> \param[inout] orion ORION data structure to fill with data
  !> \param[in] filename Input file name (.dat, .tec, or .szplt); another name, such as that of a .plt file, is refused (1)
  !> \param[in] zone_mask Optional per-zone selector: variable data is read only
  !>            for zones whose entry is .true.  Coordinates are always read.
  !> \param[in] dims_only Optional; if .true. read only the zone headers.
  !> \param[out] cycle Optional; the data set auxiliary data CYCLE, 0 when the file holds none
  !> \param[in] fldnames Optional; names of real scalars, read from the data set auxiliary data of the same names (any case)
  !> \param[out] fldvalues Optional; their values, 0 when the file holds none
  !> \param[out] fldfound Optional; whether the file holds them. fldnames and fldvalues, and fldfound, go together and have the
  !>            same size, and no name is blank, as in vtk_read_structured_multiblock: otherwise the function returns 1 and
  !>            reads nothing.
  !> \return err Error code (0 if successful)
  !> \note Only the .szplt path honours zone_mask and dims_only -- the ASCII
  !>       format has no per-zone index, so a caller cannot learn a zone's
  !>       dimensions without reading it.  The ASCII reader therefore ignores
  !>       both arguments and performs a full read, which is correct but not
  !>       lean; callers that care must check the extension first.
  function tec_read_structured_multiblock(orion,filename,zone_mask,dims_only,cycle,fldnames,fldvalues,fldfound) result(err)
    implicit none
    type(orion_data), intent(inout)                        :: orion
    character(len=*), intent(in)                           :: filename
    logical,          intent(in), optional                 :: zone_mask(:)
    logical,          intent(in), optional                 :: dims_only
    integer(I4P),     intent(out), optional                :: cycle
    character(len=*), intent(in), optional                 :: fldnames(:)
    real(R8P),        intent(out), optional                :: fldvalues(:)
    logical,          intent(out), optional                :: fldfound(:)
    integer :: err

    ! The named scalars go with their values (and fldfound), of the same size: otherwise nothing is read
    if ((present(fldnames) .neqv. present(fldvalues)) .or. (present(fldfound) .and. .not.present(fldnames))) then
      err = 1
      return
    endif
    if (present(fldnames)) then
      if (size(fldvalues) /= size(fldnames)) then
        err = 1
        return
      endif
      if (present(fldfound)) then
        if (size(fldfound) /= size(fldnames)) then
          err = 1
          return
        endif
      endif
      ! No name is blank, as in vtk_read_structured_multiblock: no item of the auxiliary data has a blank name (TECAUXSTR142
      ! refuses one, and the ASCII reader takes a record only with a name before its equal sign), so a blank name could never
      ! be found
      if (any(len_trim(fldnames) == 0)) then
        err = 1
        return
      endif
    endif
    ! Absent from the file: 0 and not found
    if (present(cycle)) cycle = 0
    if (present(fldvalues)) fldvalues = 0._R8P
    if (present(fldfound)) fldfound = .false.

    ! The format is that of the extension of the name (file_extension)
    select case(file_extension(filename))
    case('dat', 'tec')
      err = tec_read_ascii(orion,filename,cycle,fldnames,fldvalues,fldfound)
    case('szplt')
#     if defined(TECIO)
      err = tec_read_szplt(orion,filename,zone_mask,dims_only,cycle,fldnames,fldvalues,fldfound)
#     else
      ! Error termination: a program that asks for a binary file without TecIO ends with a nonzero exit status
      error stop "You can not read in binary format without compiling against TecIO"
#     endif
    case default
      ! A name whose extension is none of those read, such as that of a .plt file (which the writer writes), is refused: the
      ! function result is defined on every path
      write(stderr,'(A)') 'TECPLOT READ ERROR: '//trim(filename)//': the extension of the name is none of .dat, .tec and'// &
        ' .szplt (.plt files are not read).'
      err = 1
    end select

  end function tec_read_structured_multiblock


  !> \brief Read ORION structured multiblock data from Tecplot ASCII file.
  !> \details Parses Tecplot ASCII format files and populates ORION data structure.
  !> Handles variable extraction, block dimensions, and solution time.
  !> \param[inout] orion ORION data structure to fill with data
  !> \param[in] filename Input file name (.dat or .tec)
  !> \return err Error code (0 if successful)
  !> \brief Read ORION structured multiblock data from Tecplot ASCII file.
  !> \details Parses Tecplot ASCII structured zones using whitespace-separated numeric tokens.
  !> Supports both BLOCK and POINT data packing; physical line breaks are irrelevant to the
  !> numerical data stream. Nodal and cell-centered variables are supported for BLOCK data.
  !> POINT data is supported when all variables are nodal.
  !> Every zone is read with the number of coordinates of the file: three when a zone has
  !> more than one node plane in K, or when the header declares a third coordinate, the first
  !> three variables named x, y, z and z nodal in every zone (single node planes or lines of
  !> a 3-D field, such as a slice); otherwise two when a zone has more than one node line in
  !> J, or when the first two variables are named x and y and y is nodal in every zone (lines
  !> of a 2-D field); otherwise one (a file of lines).
  !> The coordinates are at the nodes and the solution variables all at the nodes or all at the
  !> cells (orion%tec%node): a file with a coordinate at the cells, or with solution variables
  !> at the nodes and at the cells, in a zone or between zones, is refused (return value 1, with
  !> a message).
  !> The data set auxiliary data records (DATASETAUXDATA name = "value") between and after the zones give cyc (CYCLE) and the
  !> named scalars asked for (aux_item), which are left as they are when the file does not hold them.
  function tec_read_ascii(orion,filename,cyc,fldnames,fldvalues,fldfound) result(err)
    use, intrinsic :: iso_fortran_env, only : iostat_end
    implicit none
    type(orion_data), intent(inout) :: orion
    character(len=*), intent(in)    :: filename
    integer(I4P),     intent(inout), optional :: cyc          ! data set auxiliary data CYCLE
    character(len=*), intent(in),    optional :: fldnames(:)  ! names of real scalars of the data set auxiliary data
    real(R8P),        intent(inout), optional :: fldvalues(:) ! their values
    logical,          intent(inout), optional :: fldfound(:)  ! whether the file holds them

    real(R8P) :: solutiontime, value
    logical   :: meshonly, zone_node
    integer   :: err
    integer   :: strandid                    ! STRANDID of the last zone header, -1 when absent
    integer   :: tecunit, ios
    integer   :: i, j, k, d, b, s
    integer   :: Nblocks, nvar, ndir
    integer   :: Imax, Jmax, Kmax
    integer   :: start
    logical, allocatable :: zone_point(:), zone_node_arr(:)
    logical, allocatable :: zone_cc(:,:)     ! variable v listed as CELLCENTERED in the header of zone b
    logical   :: plane_xyz                   ! the header declares x, y and z as coordinates (a slice)
    logical   :: line_xy                     ! the header declares x and y as coordinates (lines of a 2-D field)
    integer, allocatable :: Ni(:), Nj(:), Nk(:)
    ! A line and a zone header of any length (read with read_whole_line): the title of a zone is as long as its block name
    character(len=:), allocatable :: line
    character(len=:), allocatable :: header
    character(len=:), allocatable :: uheader ! the zone header in upper case
    character(32768) :: hline               ! header lines only (VARIABLES and what precedes it)
    character(32768) :: variables_header
    character(32768) :: vline
    logical :: found_variables

    ! Persistent tokenizer state. This is deliberately line-based only at the lexical
    ! level: next_value() returns the next numeric token, irrespective of line breaks.
    ! The data line being read is held whole, whatever its length (read with read_whole_line).
    character(len=:), allocatable :: data_line
    integer :: data_pos
    integer :: physical_line_number
    integer :: data_line_number
    integer(kind=8) :: data_value_number
    integer(kind=8) :: zone_first_value      ! data_value_number before the first value of the zone being read
    logical :: have_data_line
    logical :: next_zone                     ! line holds the header of the next zone, read after the data of a zone

    meshonly = .false.
    orion%tec%node = .true.
    ! A file whose zone headers give no SOLUTIONTIME reads with the most negative real, a time that no solution has: -10, as
    ! before, is the time of a steady solution at iteration 10
    solutiontime = -huge(1._R8P)
    strandid = -1
    err = 0
    ! data_line is allocated before any use: next_value may evaluate len_trim(data_line) also when have_data_line
    ! is false, as Fortran does not fix which operands of .or. are evaluated (by ALLOCATE: an assignment here makes
    ! gfortran -Wall warn that its length may be used uninitialized)
    allocate(character(len=0) :: data_line)

    ! Open file
    open(newunit=tecunit,file=trim(filename),status='old',action='read',iostat=err)
    if (err/=0) return

    ! -----------------------------------------------------------------------------
    ! Read variable names from the VARIABLES header. Tecplot permits the
    ! variable declarations to span multiple physical lines, e.g.
    !
    !   VARIABLES = "x"
    !   "y"
    !   "z"
    !
    ! Collect the complete header up to the first ZONE line before parsing it.
    ! -----------------------------------------------------------------------------
    variables_header = ''
    found_variables = .false.
    ios = 0
    do while (ios==0)
      read(tecunit,'(A)',iostat=ios) hline
      if (ios/=0) exit

      if (index(upper_case(hline),'VARIABLES')>0) then
        variables_header = trim(hline)
        found_variables = .true.

        ! Continue through subsequent header lines until the first ZONE.
        do
          read(tecunit,'(A)',iostat=ios) vline
          if (ios/=0) exit
          if (is_zone_header(vline)) exit
          if (len_trim(vline)>0) then
            variables_header = trim(variables_header)//' '//trim(vline)
          endif
        enddo
        exit
      endif
    enddo

    if (.not.found_variables) then
      write(stderr,'(A)') 'TECPLOT ASCII READ ERROR: VARIABLES header not found.'
      err = 1
      close(tecunit)
      return
    endif

    call read_variables(variables_header,orion%varnames)
    if (.not.allocated(orion%varnames)) then
      write(stderr,'(A)') 'TECPLOT ASCII READ ERROR: no variables found in VARIABLES header.'
      write(stderr,'(A)') 'Header collected as:'
      write(stderr,'(A)') trim(variables_header)
      err = 1
      close(tecunit)
      return
    endif

    rewind(tecunit)

    ! -----------------------------------------------------------------------------
    ! First pass: locate all structured zones and read their dimensions/packing.
    ! A zone header may span several physical lines. We regard the first subsequent
    ! line whose first token is numeric as the beginning of the data section.
    ! -----------------------------------------------------------------------------
    Nblocks = 0
    ios = 0
    do while (ios==0)
      call read_whole_line(tecunit,line,ios)
      if (ios/=0) exit
      if (is_zone_header(line)) Nblocks = Nblocks + 1
    enddo

    if (Nblocks<=0) then
      err = 1
      close(tecunit)
      return
    endif

    allocate(Ni(Nblocks),Nj(Nblocks),Nk(Nblocks),zone_point(Nblocks),zone_node_arr(Nblocks))
    allocate(zone_cc(size(orion%varnames),Nblocks))
    Ni = 0; Nj = 0; Nk = 1
    zone_point = .false.
    zone_node_arr = .true.
    zone_cc = .false.

    rewind(tecunit)
    b = 0
    ios = 0
    physical_line_number = 0
    do while (ios==0)
      call read_whole_line(tecunit,line,ios)
      if (ios/=0) exit
      physical_line_number = physical_line_number + 1
      ! A data set auxiliary data record, between the zones or after them
      if (present(cyc) .or. present(fldnames)) call aux_record(line, cyc, fldnames, fldvalues, fldfound)
      if (.not.is_zone_header(line)) cycle

      b = b + 1
      header = trim(line)
      data_value_number = 0_8
      data_line_number = 0

      ! Gather continuation header lines until the first numeric data line.
      do
        call read_whole_line(tecunit,line,ios)
        if (ios/=0) exit
        physical_line_number = physical_line_number + 1
        if (line_is_numeric_start(line)) then
          data_line = line
          data_pos = 1
          have_data_line = .true.
          data_line_number = physical_line_number
          exit
        endif
        header = trim(header)//' '//trim(line)
      enddo

      call parse_zone_header(header,Ni(b),Nj(b),Nk(b),zone_point(b),zone_node_arr(b),solutiontime,strandid)
      uheader = upper_case(header)
      do s = 1, size(orion%varnames)
        zone_cc(s,b) = var_cellcentered(uheader,s)
      enddo
      if (Ni(b)<=0 .or. Nj(b)<=0 .or. Nk(b)<=0) then
        write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: invalid zone dimensions.'
        write(stderr,'(A,I0)') 'Zone : ', b
        write(stderr,'(A,I0,A,I0,A,I0)') 'I=',Ni(b),' J=',Nj(b),' K=',Nk(b)
        write(stderr,'(A)') 'Zone header:'
        write(stderr,'(A)') trim(header)
        err = 1
        exit
      endif
      if (err/=0) exit

      ! We have already consumed the first data line. Consume its tokens below
      ! only through the second pass; the first pass does not need the values.
      have_data_line = .false.
    enddo

    if (err/=0 .or. b/=Nblocks) then
      if (err==0) err = 1
      close(tecunit)
      return
    endif

    orion%solutiontime = solutiontime
    orion%strandid = strandid

    ! The number of coordinates is that of the file, the same for every zone (the variables are those
    ! of the file): three when a zone has more than one node plane in K, or when the header declares a
    ! third coordinate: the first three variables are named x, y and z (any case) and z is NODAL in
    ! every zone (not listed as CELLCENTERED in VARLOCATION), so that a file of single node planes or
    ! lines is part of a 3-D field (a slice): z is read as the third coordinate, not as the first
    ! solution variable, so every variable keeps its own band. Otherwise two when a zone has more than
    ! one node line in J (a pure 2-D file, x and y); otherwise one (a file of lines, I-ordered zones).
    ! A zone with one node plane or line in a direction holds one layer of cells there.
    plane_xyz = .false.
    if (size(orion%varnames)>=3) then
      plane_xyz = is_coordinate_name(orion%varnames(1),'X') .and. &
                  is_coordinate_name(orion%varnames(2),'Y') .and. &
                  is_coordinate_name(orion%varnames(3),'Z') .and. .not.any(zone_cc(3,:))
    endif
    ! The same rule for two coordinates: the first two variables named x and y (any case), y NODAL in every zone, are the
    ! coordinates also of a file of single node lines, the lines of a 2-D field
    line_xy = .false.
    if (size(orion%varnames)>=2) then
      line_xy = is_coordinate_name(orion%varnames(1),'X') .and. &
                is_coordinate_name(orion%varnames(2),'Y') .and. .not.any(zone_cc(2,:))
    endif
    if (any(Nk>1) .or. plane_xyz) then
      ndir = 3
    elseif (any(Nj>1) .or. line_xy) then
      ndir = 2
    else
      ndir = 1
      ! A file of lines only does not tell a 1-D field from lines of a 2-D or 3-D one
      if (size(orion%varnames)>=2) then
        if (is_coordinate_name(orion%varnames(2),'Y')) write(stderr,'(A)') &
          'TECPLOT ASCII READ WARNING: every zone is a line of nodes (J = K = 1); the file is read with one coordinate '// &
          'and its variable '//trim(orion%varnames(2))//' as a solution variable (x and y are the coordinates of a file of '// &
          'lines when they are its first two variables and y is NODAL).'
      endif
    endif

    if (size(orion%varnames)<ndir) then
      err = 1
      close(tecunit)
      return
    endif
    nvar = size(orion%varnames) - ndir
    if (nvar==0) meshonly = .true.

    ! ORION holds the coordinates at the nodes and one location for all solution variables of a file (orion%tec%node): at the
    ! nodes when the zone headers list no variable as CELLCENTERED, at the cells otherwise. A file with a coordinate at the
    ! cells, or with solution variables at the nodes and at the cells, in a zone or between zones, cannot be held and is
    ! refused with a message: a zone of both was read as if every solution variable were at the cells, its values shifted.
    do b = 1, Nblocks
      if (any(zone_cc(1:ndir,b))) then
        write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: a coordinate at the cells; ORION reads the coordinates at the nodes.'
        write(stderr,'(A,I0)') 'Zone : ', b
        err = 1
        close(tecunit)
        return
      endif
      if (any(zone_cc(ndir+1:,b)) .and. .not.all(zone_cc(ndir+1:,b))) then
        write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: solution variables at the nodes and at the cells in one zone; '// &
          'ORION reads files whose solution variables are all at the nodes or all at the cells.'
        write(stderr,'(A,I0)') 'Zone : ', b
        err = 1
        close(tecunit)
        return
      endif
    enddo
    if (any(zone_node_arr .neqv. zone_node_arr(1))) then
      write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: solution variables at the nodes in some zones and at the cells in '// &
        'others; ORION reads files whose solution variables are all at the nodes or all at the cells.'
      err = 1
      close(tecunit)
      return
    endif
    zone_node = zone_node_arr(1)
    orion%tec%node = zone_node
    if (orion%tec%node) then
      start = 0
    else
      start = 1
    endif

    ! POINT packing with mixed nodal/cell-centered variables has no single common
    ! point count for all variables. The current ORION representation assumes a
    ! common storage location, so require nodal data for POINT zones.
    if (any(zone_point) .and. .not.orion%tec%node) then
      write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: variables at the cells in POINT data packing; cell-centered '// &
        'variables are written in BLOCK packing.'
      err = 1
      close(tecunit)
      return
    endif

    ! Allocate ORION blocks once the zone geometry is known.
    ! The blocks of an earlier read into the same object give way to those of the file, as in the .szplt and VTK readers
    if (allocated(orion%block)) deallocate(orion%block)
    allocate(orion%block(1:Nblocks))
    do b = 1, Nblocks
      orion%block(b)%Ni = Ni(b)-1
      orion%block(b)%Nj = Nj(b)-1
      orion%block(b)%Nk = Nk(b)-1
    enddo

    ! -----------------------------------------------------------------------------
    ! Second pass: read the numerical stream. No line counting is used here.
    ! next_value() lexes whitespace/comma-separated values from arbitrary physical
    ! lines, so both of these are equivalent:
    !
    !   X1 X2 X3 X4 ...
    !
    ! and
    !
    !   X1
    !   X2
    !   X3
    !   X4
    !
    ! After the values that its header announces, a zone is followed only by blank lines, the next ZONE record, data set
    ! auxiliary data records or the end of the file (end_of_zone_data); anything else is refused.
    ! -----------------------------------------------------------------------------
    rewind(tecunit)
    have_data_line = .false.
    next_zone = .false.
    data_pos = 1
    physical_line_number = 0
    data_line_number = 0
    data_value_number = 0_8
    b = 0
    ios = 0

    do while (ios==0 .and. b<Nblocks)
      ! The header of the next zone may have been read already, after the data of the previous one
      if (next_zone) then
        next_zone = .false.
      else
        call read_whole_line(tecunit,line,ios)
        if (ios/=0) exit
        physical_line_number = physical_line_number + 1
      endif
      if (.not.is_zone_header(line)) cycle

      b = b + 1
      header = trim(line)
      zone_first_value = data_value_number

      ! Find the first data line for this zone while collecting continuation header lines.
      do
        call read_whole_line(tecunit,line,ios)
        if (ios/=0) exit
        physical_line_number = physical_line_number + 1
        if (line_is_numeric_start(line)) then
          data_line = line
          data_pos = 1
          have_data_line = .true.
          data_line_number = physical_line_number
          exit
        endif
        header = trim(header)//' '//trim(line)
      enddo

      ! Header was already parsed in the first pass. Use the stored dimensions/packing.
      Imax = Ni(b)
      Jmax = Nj(b)
      Kmax = Nk(b)
      ! The block takes the title of its zone as its name, as in tec_read_szplt
      orion%block(b)%name = zone_title(header)

      allocate(orion%block(b)%mesh(1:ndir,0:Imax-1,0:Jmax-1,0:Kmax-1))
      if (.not.meshonly) then
        allocate(orion%block(b)%vars(1:nvar,start:max(start,Imax-1), &
                                     start:max(start,Jmax-1),start:max(start,Kmax-1)))
      endif

      if (zone_point(b)) then
        ! Tecplot POINT: one complete variable tuple per node.
        do k = 0, Kmax-1
          do j = 0, Jmax-1
            do i = 0, Imax-1
              do d = 1, ndir
                call next_value(tecunit,value,err)
                if (err/=0) exit
                orion%block(b)%mesh(d,i,j,k) = value
              enddo
              if (err/=0) exit
              d = ndir + 1
              do s = 1, nvar
                call next_value(tecunit,value,err)
                if (err/=0) exit
                orion%block(b)%vars(s,i,j,k) = value
              enddo
              if (err/=0) exit
            enddo
            if (err/=0) exit
          enddo
          if (err/=0) exit
        enddo
      else
        ! Tecplot BLOCK: one complete field after another.
        do d = 1, ndir
          do k = 0, Kmax-1
            do j = 0, Jmax-1
              do i = 0, Imax-1
                call next_value(tecunit,value,err)
                if (err/=0) exit
                orion%block(b)%mesh(d,i,j,k) = value
              enddo
              if (err/=0) exit
            enddo
            if (err/=0) exit
          enddo
          if (err/=0) exit
        enddo
        if (err/=0) exit

        if (.not.meshonly) then
          d = ndir + 1
          do s = 1, nvar
            do k = start, max(start,Kmax-1)
              do j = start, max(start,Jmax-1)
                do i = start, max(start,Imax-1)
                  call next_value(tecunit,value,err)
                  if (err/=0) exit
                  orion%block(b)%vars(s,i,j,k) = value
                enddo
                if (err/=0) exit
              enddo
              if (err/=0) exit
            enddo
            if (err/=0) exit
          enddo
        endif
      endif

      if (err/=0) exit

      ! Nothing but blank lines, the next ZONE record, data set auxiliary data records or the end of the file after the values
      ! of the zone
      call end_of_zone_data(err)
      if (err/=0) exit

      ! Reset lexical state before the next ZONE header.
      have_data_line = .false.
      data_pos = 1
    enddo

    if (err==0 .and. b/=Nblocks) err = 1

    close(tecunit)

  contains

    ! A zone record starts with the keyword ZONE as a whole word: a name that merely begins with
    ! it (zone_velocity, in a continuation line of the VARIABLES list) is not one.
    logical function is_zone_header(text)
      character(len=*), intent(in) :: text
      character(len=len(text)) :: u
      u = adjustl(upper_case(text))
      is_zone_header = (index(u,'ZONE')==1)
      if (is_zone_header .and. len(u)>4) &
        is_zone_header = .not.(scan(u(5:5),'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_')>0)
    endfunction is_zone_header

    logical function line_is_numeric_start(text)
      character(len=*), intent(in) :: text
      character(len=:), allocatable :: t   ! the line, of any length
      character(100) :: tok
      integer :: p, q, ios_
      t = adjustl(text)
      if (len_trim(t)==0) then
        line_is_numeric_start = .false.
        return
      endif
      p = 1
      do while (p<=len_trim(t))
        if (t(p:p)/=' ' .and. t(p:p)/=char(9) .and. t(p:p)/=',') exit
        p = p+1
      enddo
      if (p>len_trim(t)) then
        line_is_numeric_start = .false.
        return
      endif
      q = p
      do while (q<=len_trim(t))
        if (t(q:q)==' ' .or. t(q:q)==char(9) .or. t(q:q)==',') exit
        q = q+1
      enddo
      tok = ' '
      tok(1:min(len(tok),q-p)) = t(p:q-1)
      read(tok,*,iostat=ios_) value
      line_is_numeric_start = (ios_==0)
    endfunction line_is_numeric_start

    subroutine parse_zone_header(text,I_,J_,K_,point_,node_,time_,strand_)
      character(len=*), intent(in) :: text
      integer, intent(out) :: I_,J_,K_
      logical, intent(out) :: point_,node_
      real(R8P), intent(inout) :: time_
      integer, intent(out) :: strand_   ! STRANDID of this zone, -1 when absent
      character(len=:), allocatable :: work   ! the zone header, of any length
      character(100) :: token
      integer :: ios_
      real(R8P) :: t_
      logical :: found

      I_ = 0; J_ = 0; K_ = 1
      point_ = .false.
      node_ = .true.

      work = upper_case(text)

      call get_integer_keyword(work,'I',I_)
      call get_integer_keyword(work,'J',J_)
      ! J omitted: one node line, an I-ordered zone (I only, as in the examples of Tecplot); a J that is not a whole number
      ! stays 0, and the zone is refused
      if (keyword_value_pos(work,'J')==0) J_ = 1
      call get_integer_keyword(work,'K',K_,found)
      if (.not.found) K_ = 1   ! K omitted: one node plane (Tecplot's default K = 1)

      ! DATAPACKING=POINT|BLOCK, or the older F=POINT|BLOCK
      call get_word_keyword(work,'DATAPACKING',token,found)
      if (.not.found) call get_word_keyword(work,'F',token,found)
      ! Tecplot's default is POINT for some contexts; for structured zones the
      ! writer in this library emits BLOCK, so retain BLOCK as the safe default.
      point_ = found .and. trim(token)=='POINT'

      ! Cell-centred data can only be declared inside VARLOCATION=(...)
      node_ = (index(varlocation_value(work),'CELLCENTERED')==0)

      call get_word_keyword(work,'SOLUTIONTIME',token,found)
      if (found) then
        read(token,*,iostat=ios_) t_
        if (ios_==0) time_ = t_
      endif

      ! STRANDID as written, -1 when absent: a static zone, as tec_write_structured_multiblock writes those of a steady solution
      ! (before it wrote the sign of the time it marked them with STRANDID = 0)
      call get_integer_keyword(work,'STRANDID',strand_,found)
      if (.not.found) strand_ = -1
    endsubroutine parse_zone_header

    ! Value of `key` up to the next separator (comma, blank, tab or ')').
    subroutine get_word_keyword(text,key,out,found)
      character(len=*), intent(in) :: text,key
      character(len=*), intent(out) :: out
      logical, intent(out) :: found
      integer :: q, r, n, lt

      out = ' '
      q = keyword_value_pos(text,key)
      found = (q>0)
      if (.not.found) return

      lt = len_trim(text)
      n = 0
      do r = q, lt
        if (index(', )'//char(9),text(r:r))>0 .or. n>=len(out)) exit
        n = n + 1
        out(n:n) = text(r:r)
      enddo
      found = (n>0)
    endsubroutine get_word_keyword

    ! Integer value of `key`. `found` is true only if the key is present and its
    ! value parses.
    subroutine get_integer_keyword(text,key,out,found)
      character(len=*), intent(in) :: text,key
      integer, intent(out) :: out
      logical, intent(out), optional :: found
      character(100) :: token
      integer :: ios_
      logical :: ok

      out = 0
      call get_word_keyword(text,key,token,ok)
      if (ok) then
        read(token,*,iostat=ios_) out
        ok = (ios_==0)
        if (.not.ok) out = 0
      endif
      if (present(found)) found = ok
    endsubroutine get_integer_keyword

    ! The parenthesised value of VARLOCATION=(...), or blank if absent.
    function varlocation_value(text) result(out)
      character(len=*), intent(in) :: text
      character(len=len(text)) :: out
      integer :: q, r

      out = ' '
      q = keyword_value_pos(text,'VARLOCATION')
      if (q<=0) return
      if (text(q:q)/='(') return
      r = index(text(q:),')')
      if (r<=0) then
        r = len_trim(text)
      else
        r = q + r - 1
      endif
      out = text(q:r)
    endfunction varlocation_value

    subroutine next_value(unit,x,istat)
      use, intrinsic :: iso_fortran_env, only : iostat_end
      integer, intent(in) :: unit
      real(R8P), intent(out) :: x
      integer, intent(out) :: istat

      character(100)  :: tok
      integer :: p, q, L, ios_, token_len

      istat = 0

      do
        ! -----------------------------------------------------------------------
        ! Fetch another physical line only when the current line has no more
        ! numeric tokens. Tecplot ASCII data are whitespace-separated; line
        ! breaks have no semantic meaning for the numerical data stream. The
        ! line is read whole, whatever its length.
        ! -----------------------------------------------------------------------
        if (.not.have_data_line .or. data_pos > len_trim(data_line)) then
          call read_whole_line(unit,data_line,ios_)

          if (ios_ == iostat_end) then
            write(stderr,'(/,A)') &
              '=============================================================='
            write(stderr,'(A)') &
              'TECPLOT ASCII READ ERROR: unexpected end of file.'
            write(stderr,'(A,I0)') 'Zone               : ', b
            write(stderr,'(A,A)') 'Packing            : ', &
              merge('POINT','BLOCK',zone_point(b))
            write(stderr,'(A,I0)') 'Physical line      : ', data_line_number
            write(stderr,'(A,I0)') 'Numeric value #    : ', data_value_number + 1_8
            if (d <= ndir) then
              write(stderr,'(A,I0)') 'Coordinate variable: ', d
            else
              write(stderr,'(A,I0)') 'Solution variable  : ', s
            endif
            write(stderr,'(A,I0)') 'i                  : ', i
            write(stderr,'(A,I0)') 'j                  : ', j
            write(stderr,'(A,I0)') 'k                  : ', k
            write(stderr,'(A)') &
              'Expected another numeric value, but EOF was reached.'
            write(stderr,'(A)') &
              '=============================================================='
            istat = 1
            return

          elseif (ios_ /= 0) then
            write(stderr,'(/,A)') &
              '=============================================================='
            write(stderr,'(A)') &
              'TECPLOT ASCII READ ERROR: failure reading a data line.'
            write(stderr,'(A,I0)') 'Zone               : ', b
            write(stderr,'(A,I0)') 'Physical line      : ', physical_line_number + 1
            write(stderr,'(A,I0)') 'Fortran IOSTAT     : ', ios_
            write(stderr,'(A,I0)') 'Numeric value #    : ', data_value_number + 1_8
            write(stderr,'(A,I0)') 'i                  : ', i
            write(stderr,'(A,I0)') 'j                  : ', j
            write(stderr,'(A,I0)') 'k                  : ', k
            write(stderr,'(A)') &
              '=============================================================='
            istat = ios_
            return
          endif

          physical_line_number = physical_line_number + 1
          data_line_number = physical_line_number
          data_pos = 1
          have_data_line = .true.
        endif

        ! -----------------------------------------------------------------------
        ! Skip whitespace and commas.
        ! -----------------------------------------------------------------------
        L = len_trim(data_line)
        do while (data_pos <= L)
          if (data_line(data_pos:data_pos) /= ' ' .and. &
              data_line(data_pos:data_pos) /= char(9) .and. &
              data_line(data_pos:data_pos) /= ',') exit
          data_pos = data_pos + 1
        enddo

        if (data_pos > L) then
          have_data_line = .false.
          cycle
        endif

        ! -----------------------------------------------------------------------
        ! Extract one whitespace/comma-delimited token.
        ! -----------------------------------------------------------------------
        p = data_pos
        q = p
        do while (q <= L)
          if (data_line(q:q) == ' ' .or. &
              data_line(q:q) == char(9) .or. &
              data_line(q:q) == ',') exit
          q = q + 1
        enddo

        token_len = q - p
        if (token_len <= 0) then
          data_pos = q + 1
          cycle
        endif

        if (token_len > len(tok)) then
          write(stderr,'(/,A)') &
            '=============================================================='
          write(stderr,'(A)') &
            'TECPLOT ASCII READ ERROR: numeric token is too long.'
          write(stderr,'(A,I0)') 'Zone               : ', b
          write(stderr,'(A,A)') 'Packing            : ', &
            merge('POINT','BLOCK',zone_point(b))
          write(stderr,'(A,I0)') 'Physical line      : ', data_line_number
          write(stderr,'(A,I0)') 'Numeric value #    : ', data_value_number + 1_8
          write(stderr,'(A,I0)') 'i                  : ', i
          write(stderr,'(A,I0)') 'j                  : ', j
          write(stderr,'(A,I0)') 'k                  : ', k
          if (d <= ndir) then
            write(stderr,'(A,I0)') 'Coordinate variable: ', d
          else
            write(stderr,'(A,I0)') 'Solution variable  : ', s
          endif
          write(stderr,'(A,I0)') 'Token length       : ', token_len
          write(stderr,'(A)') 'Complete line      : '//trim(data_line)
          write(stderr,'(A)') &
            '=============================================================='
          istat = 1
          return
        endif

        tok = ' '
        tok(1:token_len) = data_line(p:q-1)
        data_pos = q

        read(tok,*,iostat=ios_) x
        if (ios_ == 0) then
          data_value_number = data_value_number + 1_8
          return
        endif

        ! -----------------------------------------------------------------------
        ! Non-numeric token in the data stream.
        ! -----------------------------------------------------------------------
        write(stderr,'(/,A)') &
          '=============================================================='
        write(stderr,'(A)') &
          'TECPLOT ASCII READ ERROR: invalid numeric token.'
        write(stderr,'(A,I0)') 'Zone               : ', b
        write(stderr,'(A,A)') 'Packing            : ', &
          merge('POINT','BLOCK',zone_point(b))
        write(stderr,'(A,I0)') 'Physical line      : ', data_line_number
        write(stderr,'(A,I0)') 'Numeric value #    : ', data_value_number + 1_8
        write(stderr,'(A,I0)') 'i                  : ', i
        write(stderr,'(A,I0)') 'j                  : ', j
        write(stderr,'(A,I0)') 'k                  : ', k
        if (d <= ndir) then
          write(stderr,'(A,I0)') 'Coordinate variable: ', d
        else
          write(stderr,'(A,I0)') 'Solution variable  : ', s
        endif
        write(stderr,'(A)') 'Bad token          : "'//trim(tok)//'"'
        write(stderr,'(A,I0)') 'Column             : ', p
        write(stderr,'(A)') 'Complete line      : '//trim(data_line)
        write(stderr,'(A)') &
          '=============================================================='
        istat = 1
        return
      enddo
    endsubroutine next_value

    ! After the values that the header of zone b announces, the rest of the last data line holds only separators (blanks, tabs,
    ! commas) and the lines that follow are blank or data set auxiliary data records, up to the next ZONE record (left in line,
    ! with next_zone set) or the end of the file. Anything else is data that the header does not announce: text after the last
    ! row, more rows than I, J and K give, a row with more values than the variables. It is refused (istat = 1) with a message
    ! that gives the file, the zone, the line and what was found. A row may wrap onto several lines: only the count of the
    ! values matters, not where the lines break.
    subroutine end_of_zone_data(istat)
      use, intrinsic :: iso_fortran_env, only : iostat_end
      integer, intent(out) :: istat
      character(len=*), parameter :: separators = ' ,'//char(9)//char(13)
      integer :: p, ios_
      istat = 0
      if (have_data_line) then
        p = verify(data_line(min(data_pos,len(data_line)+1):), separators)
        if (p > 0) then
          call extra_data(data_line_number, data_line(data_pos+p-1:))
          istat = 1
          return
        endif
      endif
      have_data_line = .false.
      do
        call read_whole_line(tecunit,line,ios_)
        if (ios_ == iostat_end) return
        if (ios_ /= 0) then
          write(stderr,'(/,A)') 'TECPLOT ASCII READ ERROR: failure reading a line after the data of a zone.'
          write(stderr,'(A)')   'File               : '//trim(filename)
          write(stderr,'(A,I0)') 'Zone               : ', b
          write(stderr,'(A,I0)') 'Physical line      : ', physical_line_number + 1
          write(stderr,'(A,I0)') 'Fortran IOSTAT     : ', ios_
          istat = 1
          return
        endif
        physical_line_number = physical_line_number + 1
        if (verify(line, separators) == 0) cycle
        if (is_zone_header(line)) then
          next_zone = .true.
          return
        endif
        if (is_aux_record(line)) cycle
        call extra_data(physical_line_number, adjustl(line))
        istat = 1
        return
      enddo
    endsubroutine end_of_zone_data

    ! The message of end_of_zone_data: found is the text from the first character that is not part of zone b, on line n.
    subroutine extra_data(n, found)
      integer,          intent(in) :: n
      character(len=*), intent(in) :: found
      integer, parameter :: shown = 80   ! characters of found in the message
      write(stderr,'(/,A)') &
        '=============================================================='
      write(stderr,'(A)') &
        'TECPLOT ASCII READ ERROR: data that the zone header does not announce.'
      write(stderr,'(A)')   'File               : '//trim(filename)
      write(stderr,'(A,I0)') 'Zone               : ', b
      write(stderr,'(A,A)') 'Packing            : ', merge('POINT','BLOCK',zone_point(b))
      write(stderr,'(A,I0,A,I0,A,I0)') 'Header             : I=', Ni(b), ' J=', Nj(b), ' K=', Nk(b)
      write(stderr,'(A,I0)') 'Values announced   : ', data_value_number - zone_first_value
      write(stderr,'(A,I0)') 'Physical line      : ', n
      if (len_trim(found) > shown) then
        write(stderr,'(A)') 'Found              : "'//found(1:shown)//'..."'
      else
        write(stderr,'(A)') 'Found              : "'//trim(found)//'"'
      endif
      write(stderr,'(A)') &
        'After the values of a zone only blank lines, a ZONE record, DATASETAUXDATA records or the end of the file may'
      write(stderr,'(A)') &
        'follow: the zone holds more values than I, J, K and the variables give (more rows, or a row with more values).'
      write(stderr,'(A)') &
        '=============================================================='
    endsubroutine extra_data

    ! A data set auxiliary data record: a line whose first word is DATASETAUXDATA (any case)
    logical function is_aux_record(text)
      character(len=*), intent(in) :: text
      character(len=:), allocatable :: u
      u = adjustl(upper_case(text))
      is_aux_record = .false.
      if (len(u) < 14) return
      if (u(1:14) /= 'DATASETAUXDATA') return
      if (len(u) > 14) is_aux_record = .not.is_word_char(u(15:15))
      if (len(u) == 14) is_aux_record = .true.
    endfunction is_aux_record

    ! Is text (a variable name) the coordinate name c ('X', 'Y' or 'Z'), in any case?
    logical function is_coordinate_name(text,c)
      character(len=*), intent(in) :: text, c
      is_coordinate_name = (trim(adjustl(upper_case(text)))==c)
    endfunction is_coordinate_name

    ! Is variable iv listed in a [list]=CELLCENTERED group of the zone header text
    ! (upper case)? A list holds numbers and ranges: [4-7], [4,5,6,7], [4-5,7].
    logical function var_cellcentered(text,iv)
      character(len=*), intent(in) :: text
      integer,          intent(in) :: iv
      integer :: p, q, r, c
      character(len=len(text)) :: vl
      var_cellcentered = .false.
      vl = varlocation_value(text)
      p = 1
      do
        q = index(vl(p:),'[')
        if (q<=0) return
        q = p + q - 1
        r = index(vl(q:),']')
        if (r<=0) return
        r = q + r - 1
        p = r + 1
        if (p>len(vl)) return
        c = verify(vl(p:),' =')
        if (c<=0) return
        c = p + c - 1
        if (c+11<=len(vl)) then
          if (vl(c:c+11)=='CELLCENTERED') then
            if (in_var_list(vl(q+1:r-1),iv)) then
              var_cellcentered = .true.
              return
            endif
          endif
        endif
      enddo
    endfunction var_cellcentered

    ! Is iv in a comma-separated list of numbers and ranges (a-b)?
    logical function in_var_list(list,iv)
      character(len=*), intent(in) :: list
      integer,          intent(in) :: iv
      integer :: s, e, d, lo, hi, ios1, ios2
      in_var_list = .false.
      s = 1
      do while (s<=len(list))
        e = index(list(s:),',')
        if (e==0) then
          e = len(list) + 1
        else
          e = s + e - 1
        endif
        if (e>s) then
          d = index(list(s:e-1),'-')
          if (d>0) then
            read(list(s:s+d-2),*,iostat=ios1) lo
            read(list(s+d:e-1),*,iostat=ios2) hi
          else
            read(list(s:e-1),*,iostat=ios1) lo
            ios2 = ios1
            hi = lo
          endif
          if (ios1==0 .and. ios2==0) then
            if (iv>=lo .and. iv<=hi) then
              in_var_list = .true.
              return
            endif
          endif
        endif
        s = e + 1
      enddo
    endfunction in_var_list

  end function tec_read_ascii

  ! Keywords and titles of a zone header: tec_read_ascii

  ! Position of the value of `key` (name without '=') in a header line, or 0 if
  ! absent. The key must be a whole word outside quoted strings, followed by
  ! '='; whitespace is allowed on both sides of '=', e.g.
  !   K=2
  !   K=  2
  !   K = 2
  ! so 'K' does not match inside 'BLOCK=' nor in a title such as T="K=99".
  integer function keyword_value_pos(text,key) result(pos)
    character(len=*), intent(in) :: text,key
    integer :: p, q, lt, lk
    logical :: in_quotes

    pos = 0
    lt = len_trim(text)
    lk = len_trim(key)
    in_quotes = .false.

    do p = 1, lt-lk+1
      if (text(p:p)=='"') then
        in_quotes = .not.in_quotes
        cycle
      endif
      if (in_quotes .or. text(p:p+lk-1)/=key(1:lk)) cycle
      if (p>1) then
        if (is_word_char(text(p-1:p-1))) cycle
      endif
      q = skip_blanks(text,p+lk,lt)
      if (q>lt) return
      if (text(q:q)/='=') cycle
      q = skip_blanks(text,q+1,lt)
      if (q<=lt) pos = q
      return
    enddo
  endfunction keyword_value_pos

  pure integer function skip_blanks(text,start,last) result(q)
    character(len=*), intent(in) :: text
    integer, intent(in) :: start, last
    q = start
    do while (q<=last)
      if (text(q:q)/=' ' .and. text(q:q)/=char(9)) exit
      q = q + 1
    enddo
  endfunction skip_blanks

  pure logical function is_word_char(c)
    character(1), intent(in) :: c
    is_word_char = (c>='A' .and. c<='Z') .or. (c>='a' .and. c<='z') .or. &
                   (c>='0' .and. c<='9') .or. c=='_'
  endfunction is_word_char

  function upper_case(text) result(out)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: out
    integer :: q, code
    out = text
    do q = 1, len(text)
      code = iachar(out(q:q))
      if (code>=iachar('a') .and. code<=iachar('z')) &
        out(q:q) = achar(code-iachar('a')+iachar('A'))
    enddo
  endfunction upper_case

  ! The title of a zone, the value of T in its header (the keyword in any case, found as the others): the text between double
  ! quotes, which the next quote closes, as it closes a variable name; or, without quotes, a word up to the next blank, comma,
  ! tab or ')' (Tecplot puts a string with blanks in quotes). Blank when the header has no T.
  function zone_title(text) result(title)
    character(len=*), intent(in)  :: text
    character(len=:), allocatable :: title
    integer :: q, r

    title = ''
    q = keyword_value_pos(upper_case(text),'T')
    if (q<=0) return
    if (text(q:q)=='"') then
      r = index(text(q+1:),'"')
      if (r==0) then
        title = trim(text(q+1:))
      else
        title = text(q+1:q+r-1)
      endif
    else
      r = scan(text(q:),', )'//char(9))
      if (r==0) then
        title = trim(text(q:))
      else
        title = text(q:q+r-2)
      endif
    endif
  endfunction zone_title

  ! The extension of a file name, by which the Tecplot reader and the binary writer take the format: the text after the last dot
  ! of the last component of the name (after its last /), '' when that component holds no dot. A dot elsewhere, as in the
  ! directory of cases.data/f.szplt or in a.dat.szplt, does not count.
  pure function file_extension(filename) result(ext)
    character(len=*), intent(in)  :: filename
    character(len=:), allocatable :: ext
    integer :: n, slash, dot
    n = len_trim(filename)
    slash = index(filename(1:n), '/', back=.true.)
    dot = index(filename(1:n), '.', back=.true.)
    if (dot > slash) then
      ext = filename(dot+1:n)
    else
      ext = ''
    endif
  endfunction file_extension

  ! Data set auxiliary data: the step number (CYCLE) and the named real scalars that tec_write_structured_multiblock writes and
  ! tec_read_structured_multiblock reads, as the field data of the VTK files (Tecplot 360 EX 2023 R1 Data Format Guide,
  ! section 4-3.6, p. 135: "DATASETAUXDATA name = "value"", "name is a unique character string with no spaces";
  ! TECAUXSTR142, pp. 29-30)

  ! Can the names be those of data set auxiliary data items? Each one not blank, without blanks, equal signs or double quotes,
  ! which the record cannot hold, given once and other than CYCLE and Time, the items of the writer (in any case).
  logical function aux_names_valid(names) result(valid)
    character(len=*), intent(in) :: names(:)
    integer :: i, j
    valid = .false.
    do i = 1, size(names)
      if (len_trim(names(i)) == 0) return
      if (scan(trim(adjustl(names(i))), ' ="'//char(9)) > 0) return
      if (upper_case(trim(adjustl(names(i)))) == 'CYCLE' .or. upper_case(trim(adjustl(names(i)))) == 'TIME') return
      do j = 1, i-1
        if (upper_case(trim(adjustl(names(i)))) == upper_case(trim(adjustl(names(j))))) return
      enddo
    enddo
    valid = .true.
  endfunction aux_names_valid

  ! A line of an ASCII file that is a data set auxiliary data record, DATASETAUXDATA name = "value", gives its item to aux_item;
  ! any other line is left alone.
  subroutine aux_record(line, cyc, fldnames, fldvalues, fldfound)
    character(len=*), intent(in)              :: line
    integer(I4P),     intent(inout), optional :: cyc
    character(len=*), intent(in),    optional :: fldnames(:)
    real(R8P),        intent(inout), optional :: fldvalues(:)
    logical,          intent(inout), optional :: fldfound(:)
    character(len=:), allocatable :: rest
    integer :: e, q1, q2
    rest = adjustl(line)
    if (len_trim(rest) < 15) return
    if (upper_case(rest(1:14)) /= 'DATASETAUXDATA' .or. is_word_char(rest(15:15))) return
    rest = adjustl(rest(15:))
    e = index(rest, '=')
    if (e < 2) return
    q1 = index(rest(e+1:), '"')
    if (q1 == 0) return
    q1 = e + q1
    q2 = index(rest(q1+1:), '"')
    if (q2 == 0) return
    q2 = q1 + q2
    call aux_item(trim(rest(1:e-1)), rest(q1+1:q2-1), cyc, fldnames, fldvalues, fldfound)
  end subroutine aux_record

  ! An item of the data set auxiliary data, its name and its value as text: CYCLE (any case) gives cyc, a name of fldnames (any
  ! case) the value of that scalar, with fldfound set; an item whose value does not read as a number of its kind is left out,
  ! as an item not asked for.
  subroutine aux_item(name, value, cyc, fldnames, fldvalues, fldfound)
    character(len=*), intent(in)              :: name, value
    integer(I4P),     intent(inout), optional :: cyc
    character(len=*), intent(in),    optional :: fldnames(:)
    real(R8P),        intent(inout), optional :: fldvalues(:)
    logical,          intent(inout), optional :: fldfound(:)
    integer      :: i, ios
    integer(I4P) :: c
    real(R8P)    :: v
    if (present(cyc) .and. upper_case(trim(adjustl(name))) == 'CYCLE') then
      read(value,*,iostat=ios) c
      if (ios == 0) cyc = c
    endif
    if (.not.present(fldnames)) return
    do i = 1, size(fldnames)
      if (upper_case(trim(adjustl(name))) /= upper_case(trim(adjustl(fldnames(i))))) cycle
      read(value,*,iostat=ios) v
      if (ios /= 0) cycle
      fldvalues(i) = v
      if (present(fldfound)) fldfound(i) = .true.
    enddo
  end subroutine aux_item


  !> \\brief Extract variable names from a Tecplot VARIABLES declaration.
  !> \\details Robust parser for quoted and unquoted variable names.
  !> Supports both single and double quotes, comma/blank/tab separators,
  !> adjacent quoted names, and names containing spaces when quoted.
  !> Examples accepted include:
  !>   VARIABLES = "x", "y", "z"
  !>   VARIABLES = "x" "y" "z"
  !>   VARIABLES = "x" "y" "z" "a""b"     (the last two are the names a and b)
  !>   VARIABLES = 'x' 'y' 'z'
  !>   VARIABLES = x, y, z
  !>   VARIABLES = x y z
  !>   VARIABLES = "velocity magnitude" 'pressure'
  subroutine read_variables(line,variables)
    implicit none
    character(len=*), intent(inout) :: line
    character(len=32), allocatable, intent(out) :: variables(:)

    integer, parameter :: MAX_VARIABLES = 512
    character(len=32) :: names(MAX_VARIABLES)
    character(len=len(line)) :: name
    character(len=len(line)) :: work
    character(len=len(line)) :: upper
    integer :: nvar
    integer :: i, p, q, L, n, c
    character :: quote
    logical :: quoted
    logical :: quote_closed

    nvar = 0
    names = ' '

    work  = adjustl(line)
    upper = work
    do c = 1, len_trim(upper)
      if (iachar(upper(c:c)) >= iachar('a') .and. &
          iachar(upper(c:c)) <= iachar('z')) then
        upper(c:c) = achar(iachar(upper(c:c)) - iachar('a') + iachar('A'))
      endif
    enddo

    ! Require VARIABLES as the first keyword in the collected declaration.
    if (index(adjustl(upper),'VARIABLES') /= 1) return

    p = index(work,'=')
    if (p <= 0) then
      write(stderr,'(A)') &
        'TECPLOT ASCII READ ERROR: VARIABLES header has no "=".'
      write(stderr,'(A)') 'Header: '//trim(work)
      return
    endif

    L = len_trim(work)
    i = p + 1

    do while (i <= L)

      ! Skip separators: spaces, tabs, commas.
      do while (i <= L)
        if (work(i:i) /= ' ' .and. work(i:i) /= char(9) .and. work(i:i) /= ',') exit
        i = i + 1
      enddo
      if (i > L) exit

      ! -------------------------------------------------------------------------
      ! Quoted variable name. Both single and double quotes are accepted.
      ! Quoted names may contain blanks and commas. A quote closes the name:
      ! two quoted names with nothing between them ("a""b") are two names, the
      ! form that the varnames argument of the writers takes.
      ! -------------------------------------------------------------------------
      if (work(i:i) == '"' .or. work(i:i) == "'") then
        quoted = .true.
        quote = work(i:i)
        i = i + 1
        name = ' '
        n = 0
        quote_closed = .false.

        do while (i <= L)
          if (work(i:i) == quote) then
            i = i + 1
            quote_closed = .true.
            exit
          endif

          if (n < len(name)) then
            n = n + 1
            name(n:n) = work(i:i)
          endif
          i = i + 1
        enddo

        if (.not.quote_closed) then
          write(stderr,'(A)') &
            'TECPLOT ASCII READ ERROR: unterminated quoted variable name.'
          write(stderr,'(A)') 'VARIABLES header: '//trim(work)
          return
        endif

        if (n > 0) then
          call append_variable_name(names,nvar,MAX_VARIABLES,trim(name))
          if (nvar >= MAX_VARIABLES .and. i <= L) return
        endif

      else
        ! -----------------------------------------------------------------------
        ! Unquoted variable name. Blanks/tabs/commas delimit the token, so a name
        ! containing blanks must be quoted.
        ! -----------------------------------------------------------------------
        quoted = .false.
        q = i
        do while (q <= L)
          if (work(q:q) == ' ' .or. work(q:q) == char(9) .or. work(q:q) == ',') exit
          q = q + 1
        enddo

        if (q > i) then
          name = ' '
          name(1:min(len(name),q-i)) = work(i:q-1)
          call append_variable_name(names,nvar,MAX_VARIABLES,trim(name))
          if (nvar >= MAX_VARIABLES .and. q < L) return
        endif
        i = q
      endif

      if (quoted .and. i <= L) cycle
    enddo

    if (nvar <= 0) return

    allocate(character(32)::variables(1:nvar))
    variables = names(1:nvar)

  end subroutine read_variables


  !> \\brief Append one variable name to the temporary name array.
  subroutine append_variable_name(names,nvar,max_variables,value)
    implicit none
    character(len=32), intent(inout) :: names(:)
    integer, intent(inout) :: nvar
    integer, intent(in) :: max_variables
    character(len=*), intent(in) :: value

    if (len_trim(value) == 0) return

    if (nvar >= max_variables) then
      write(stderr,'(A,I0)') &
        'TECPLOT ASCII READ ERROR: more than MAX_VARIABLES=',max_variables
      return
    endif

    nvar = nvar + 1
    if (len_trim(value) > len(names(nvar))) then
      write(stderr,'(A)') &
        'TECPLOT ASCII READ WARNING: variable name exceeds 32 characters; truncating.'
      write(stderr,'(A)') 'Variable: '//trim(value)
    endif
    names(nvar) = value(1:min(len(value),len(names(nvar))))
  end subroutine append_variable_name


# if defined(TECIO)
  !> \brief Convert C character array to Fortran string.
  !> \details Convenience routine for converting C pointers to Fortran strings in TecIO operations.
  !> The string has the length of the array and its characters only, with no C_NULL_CHAR after them: it is kept as a
  !> Fortran string (a block name), not handed back to a C function as in the TecIO example rewriteszlf90.f90.
  !> \param[in] charArray C pointer to character array
  !> \param[in] length Length of character array
  !> \param[out] string Output Fortran string, of that length
  subroutine copyCharArrayToString(charArray, length, string)
    use iso_c_binding, only : c_ptr, c_f_pointer
    implicit none
    type(c_ptr) :: charArray
    integer length
    character(len=:), allocatable, intent(out) :: string

    character, pointer :: charPointer(:)
    integer i

    call c_f_pointer(charArray, charPointer, [length])

    allocate(character(len=length) :: string)
    do i = 1, length
        string(i:i) = charPointer(i)
    enddo

  end subroutine copyCharArrayToString

  !> \brief Read ORION structured multiblock data from Tecplot binary file (SZplt format).
  !> \details Uses TecIO library to read compressed Tecplot binary format (.szplt).
  !> Only compiled if TECIO is defined.
  !> Every zone is read with the number of coordinates of the file: three when a zone has
  !> more than one node plane in K, or when the file declares a third coordinate with the rule
  !> of the ASCII reader, the first three variables named x, y, z and z nodal in every zone
  !> (single node planes or lines of a 3-D field, such as a slice); otherwise two when a zone
  !> has more than one node line in J, or when the first two variables are named x and y and y is
  !> nodal in every zone (lines of a 2-D field); otherwise one (a file of lines).
  !> The coordinates are at the nodes, and the solution variables of a zone all at the nodes or all at the cells: a zone with a
  !> coordinate at the cells, or with solution variables at the nodes and at the cells, is refused (return value 1, with a
  !> message). Each block takes the location of its zone (vars from 0 at the nodes, from 1 at the cells), so the zones of a file
  !> may differ. orion%tec%node is set when the solution variables of every zone are at the nodes, cleared when those of every
  !> zone are at the cells, and left as it is when the zones differ or the file has no solution variables.
  !> The solution time and the StrandID of the last zone go to orion%solutiontime and orion%strandid (-1 for a static zone,
  !> StrandID 0 for TecIO), as the ASCII reader stores those of the last zone header; also with dims_only.
  !> \param[inout] orion ORION data structure to fill with data
  !> \param[in] filename Input file name (.szplt)
  !> \param[in] zone_mask Optional per-zone selector, indexed by zone number.
  !>            Where .false., the zone's %vars is left with the correct
  !>            variable count and no cells, and its variable data is never
  !>            read.  Coordinates are read for every zone regardless.
  !> \param[in] dims_only Optional; if .true. only zone headers are read --
  !>            names, dimensions and the variable count.  No %mesh is
  !>            allocated and no data of any kind is read.
  !> \details The two optional arguments exist so that an MPI caller can size
  !>          and partition the domain before committing memory to it: call once
  !>          with dims_only to learn every zone's extent, decide which zones
  !>          this rank owns, then call again with zone_mask.  Without them
  !>          every rank materialises the whole file, which costs O(nranks x
  !>          filesize) of read traffic and O(full domain) of memory per rank.
  !>          %vars is kept allocated with zero cells rather than deallocated
  !>          so that size(...,1) queries for the variable count keep working
  !>          on every zone; an empty allocatable costs nothing.
  !> \details The data set auxiliary data of the file give cyc (CYCLE) and the named scalars asked for (aux_item), which are
  !>          left as they are when the file does not hold them; also with dims_only.
  !> \return err 0 if successful; the status of the TecIO call that failed (the read ends there); 1 for a file refused
  function tec_read_szplt(orion,filename,zone_mask,dims_only,cyc,fldnames,fldvalues,fldfound) result(err)
    use iso_c_binding
    implicit none
    type(orion_data), intent(inout)                        :: orion
    character(len=*), intent(in)                           :: filename
    logical,          intent(in), optional                 :: zone_mask(:)
    logical,          intent(in), optional                 :: dims_only
    integer(I4P),     intent(inout), optional              :: cyc          ! data set auxiliary data CYCLE
    character(len=*), intent(in),    optional              :: fldnames(:)  ! names of real scalars of the auxiliary data
    real(R8P),        intent(inout), optional              :: fldvalues(:) ! their values
    logical,          intent(inout), optional              :: fldfound(:)  ! whether the file holds them

    integer :: err                          ! 0, or the status of the TecIO call that failed (or 1)
    integer i, j, k, cnt
    character(len=:), allocatable :: inputFileName           ! the path, of any length, and C_NULL_CHAR for TecIO
    character(len=:), allocatable :: dataSetTitle, zoneTitle  ! of the length that TecIO gives
    character(32768) varNames
    character, pointer :: stringPtr(:)
    integer nameLen, strLen, q0, q1
    integer(c_int8_t), allocatable :: int8Values(:)
    integer(c_int16_t), allocatable :: int16Values(:)
    integer(c_int32_t) :: numVars, var
    integer(c_int32_t) :: fileType
    integer(c_int32_t) :: vstart
    integer(c_int32_t) :: inputZone, numZones
    integer(c_int32_t) :: zoneType
    ! The finite-element zone types of TECZNE142, 1 to 7 (Tecplot 360 EX 2023 R1 Data Format Guide, p. 61; 0 is ORDERED)
    character(len=15), parameter :: fe_type(7) = [character(len=15) :: 'FELINESEG', 'FETRIANGLE', 'FEQUADRILATERAL', &
                                                  'FETETRAHEDRON', 'FEBRICK', 'FEPOLYGON', 'FEPOLYHEDRON']
    integer(c_int32_t) :: strandID
    integer(c_int32_t), allocatable :: int32Values(:)
    integer(c_int64_t) :: numValues
    integer(c_int64_t) :: layer, first     ! values read by one call (all, a layer of cells in K or a row in I) and the first
    integer(c_int64_t) :: iMax, jMax, kMax, ndir
    integer(c_int64_t) :: ndir_file         ! number of coordinates of the file, the same for every zone
    integer :: nnodal, ncellc, ncoordc      ! solution variables at the nodes and at the cells, coordinates at the cells, of a zone
    integer :: nzonen, nzonec               ! zones with their solution variables at the nodes, at the cells
    integer(c_int32_t) :: ispassive         ! a variable without values in a zone
    integer(c_int32_t), allocatable :: varTypes(:)
    integer(c_int32_t), allocatable :: passiveVarList(:)
    integer(c_int32_t), allocatable :: valueLocation(:)
    integer(c_int32_t), allocatable :: shareVarFromZone(:)
    real(c_float), allocatable :: floatValues(:)
    real(c_double) :: solutionTime
    real(c_double), allocatable :: doubleValues(:)
    type(c_ptr) :: inputFileHandle = C_NULL_PTR
    type(c_ptr) :: stringCPtr = C_NULL_PTR
    logical :: onlyNode, hasValues     ! the block at the nodes; a solution variable of the zone holds values
    logical :: headers_only, want_data, is_coord
    logical :: plane_xyz                    ! the file declares x, y and z as coordinates (a slice)
    logical :: line_xy                      ! the file declares x and y as coordinates (lines of a 2-D field)
    integer(c_int32_t) :: zloc              ! value location of variable 3 in a zone (1 = nodal)
    integer(c_int32_t) :: numItems, item    ! data set auxiliary data items
    type(c_ptr) :: auxNamePtr, auxValuePtr  ! name and value of an item, as TecIO hands them over
    character(len=:), allocatable :: auxName, auxValue
    ! tecDataSetAuxDataGetItem refuses an item unless its name and value pointers point to NULL when it is called
    ! (lib/TecIO/teciosrc/tecio.cpp), so they are input too; the interface of tecio.f90 declares them intent(out), and a
    ! compiler may then drop the NULL stored before the call (gfortran 13 does in a release build). This interface to the
    ! same function declares them intent(inout).
    interface
      integer(c_int32_t) function aux_data_get_item(fileHandle, whichItem, name, value) bind(c, name="tecDataSetAuxDataGetItem")
        use iso_c_binding, only: c_ptr, c_int32_t
        implicit none
        type(c_ptr), value, intent(in)        :: fileHandle
        integer(c_int32_t), value, intent(in) :: whichItem
        type(c_ptr), intent(inout)            :: name
        type(c_ptr), intent(inout)            :: value
      end function aux_data_get_item
    end interface

    headers_only = .false.
    if (present(dims_only)) headers_only = dims_only

    inputFileName = trim(filename) // C_NULL_CHAR

    ! Open the input file for reading: a file that TecIO cannot open, such as one that is not there or not a .szplt file,
    ! gives the status of the call with the message of the reader, as the calls that follow (no file to close)
    err = tecFileReaderOpen(inputFileName, inputFileHandle)
    if (err/=0) then
      write(stderr,'(A,I0,A)') 'TECPLOT SZPLT READ ERROR: tecFileReaderOpen failed (status ', err, ').'
      write(stderr,'(A)') 'File: '//trim(filename)
      return
    endif

    ! Read info about the data set
    if (failed(tecDataSetGetTitle(inputFileHandle, stringCPtr), 'tecDataSetGetTitle')) return
    call copyCharArrayToString(stringCPtr, &
        tecStringLength(stringCPtr), dataSetTitle)
    call tecStringFree(stringCPtr)
    if (failed(tecDataSetGetNumVars(inputFileHandle, numVars), 'tecDataSetGetNumVars')) return

    ! Export the variable names to the caller, coordinates included, with the
    ! same convention as the ASCII reader (size(orion%varnames) = ndir + nvar),
    ! so that the bands of a .szplt file can be identified by name.
    if (allocated(orion%varnames)) deallocate(orion%varnames)
    allocate(orion%varnames(numVars))
    orion%varnames = ' '
    strLen = 0
    do var = 1, numVars
        if (failed(tecVarGetName(inputFileHandle, var, stringCPtr), 'tecVarGetName')) return
        nameLen = tecStringLength(stringCPtr)
        call c_f_pointer(stringCPtr, stringPtr, [nameLen])
        ! a name written from a quoted list keeps its quotes in the file: drop one
        ! enclosing pair, as the ASCII reader does
        q0 = 1
        q1 = nameLen
        if (nameLen >= 2) then
            if (stringPtr(1) == '"' .and. stringPtr(nameLen) == '"') then
                q0 = 2
                q1 = nameLen - 1
            endif
        endif
        do j = q0, min(q1, q0 + len(orion%varnames(var)) - 1)
            orion%varnames(var)(j-q0+1:j-q0+1) = stringPtr(j)
        enddo
        if (var .gt. 1) then
            strLen = strLen + 1
            if (strLen <= len(varNames)) varNames(strLen : strLen) = ','
        endif
        do j = 1, nameLen
            if (strLen + j <= len(varNames)) varNames(strLen + j : strLen + j) = stringPtr(j)
        enddo
        strLen = strLen + nameLen
        call tecStringFree(stringCPtr)
    enddo
    if (strLen + 1 <= len(varNames)) varNames(strLen + 1 : strlen + 1) = C_NULL_CHAR

    if (failed(tecFileGetType(inputFileHandle, fileType), 'tecFileGetType')) return
    if (failed(tecDataSetGetNumZones(inputFileHandle, numZones), 'tecDataSetGetNumZones')) return

    ! ORION reads ordered zones only: a finite-element zone has its nodes, elements and faces where an ordered zone has the
    ! nodes in I, J and K (TECZNE142, p. 61; tecZoneGetIJK, p. 166), so a file with one is refused, with a message, before
    ! any zone is read
    do inputZone = 1, numZones
      if (failed(tecZoneGetType(inputFileHandle, inputZone, zoneType), 'tecZoneGetType')) return
      if (zoneType == 0) cycle
      if (zoneType >= 1 .and. zoneType <= 7) then
        write(stderr,'(A,I0,A)') 'TECPLOT SZPLT READ ERROR: zone ', inputZone, ' is a '//trim(fe_type(zoneType))// &
          ' zone; ORION reads ordered zones only.'
      else
        write(stderr,'(A,I0,A,I0,A)') 'TECPLOT SZPLT READ ERROR: zone ', inputZone, ' is of zone type ', zoneType, &
          '; ORION reads ordered zones only.'
      endif
      write(stderr,'(A)') 'File: '//trim(filename)
      i = tecFileReaderClose(inputFileHandle)
      err = 1
      return
    enddo

    ! The data set auxiliary data: CYCLE and the named scalars asked for. TecIO hands over the name and the value of an item
    ! as strings it allocates, through pointers that must point to NULL when it is called (it refuses the item otherwise), and
    ! that tecStringFree frees
    if (present(cyc) .or. present(fldnames)) then
      if (tecDataSetAuxDataGetNumItems(inputFileHandle, numItems) /= 0) numItems = 0
      do item = 1, numItems
        auxNamePtr = C_NULL_PTR
        auxValuePtr = C_NULL_PTR
        if (aux_data_get_item(inputFileHandle, item, auxNamePtr, auxValuePtr) /= 0) cycle
        call copyCharArrayToString(auxNamePtr, tecStringLength(auxNamePtr), auxName)
        call copyCharArrayToString(auxValuePtr, tecStringLength(auxValuePtr), auxValue)
        call tecStringFree(auxNamePtr)
        call tecStringFree(auxValuePtr)
        call aux_item(auxName, auxValue, cyc, fldnames, fldvalues, fldfound)
      enddo
    endif

    ! The file declares a third coordinate, with the rule of the ASCII reader, when the first
    ! three variables are named x, y and z (any case) and z is nodal in every zone: its zones
    ! of single node planes or lines are part of a 3-D field (a slice), and z is read as the
    ! third coordinate, not as the first solution variable, so every variable keeps its own band.
    plane_xyz = .false.
    if (numVars >= 3) then
      plane_xyz = is_coordinate_name(orion%varnames(1),'X') .and. &
                  is_coordinate_name(orion%varnames(2),'Y') .and. &
                  is_coordinate_name(orion%varnames(3),'Z')
      do inputZone = 1, numZones
        if (.not. plane_xyz) exit
        if (failed(tecZoneVarGetValueLocation(inputFileHandle, inputZone, 3_c_int32_t, zloc), 'tecZoneVarGetValueLocation')) return
        if (zloc /= 1) plane_xyz = .false.
      enddo
    endif

    ! The number of coordinates is that of the file (its variables are the same in every zone):
    ! three when a zone has more than one node plane in K, or when the file declares x, y and z as
    ! above (a file of single node planes or lines that is part of a 3-D field); otherwise two when
    ! a zone has more than one node line in J; otherwise one (a file of lines). Every zone is read
    ! with it: no zone takes it from the zone before it.
    ndir_file = 1
    do inputZone = 1, numZones
      if (failed(tecZoneGetIJK(inputFileHandle, inputZone, iMax, jMax, kMax), 'tecZoneGetIJK')) return
      if (kMax > 1) ndir_file = 3
      if (jMax > 1 .and. ndir_file < 2) ndir_file = 2
    enddo
    if (plane_xyz) ndir_file = 3
    ! The same rule for two coordinates: the first two variables named x and y (any case), y nodal in every zone, are the
    ! coordinates also of a file of single node lines, the lines of a 2-D field
    line_xy = .false.
    if (numVars >= 2) then
      line_xy = is_coordinate_name(orion%varnames(1),'X') .and. is_coordinate_name(orion%varnames(2),'Y')
      do inputZone = 1, numZones
        if (.not. line_xy) exit
        if (failed(tecZoneVarGetValueLocation(inputFileHandle, inputZone, 2_c_int32_t, zloc), 'tecZoneVarGetValueLocation')) return
        if (zloc /= 1) line_xy = .false.
      enddo
    endif
    if (line_xy .and. ndir_file < 2) ndir_file = 2

    ! A file with fewer variables than the coordinates of its zones, such as a zone with more than one node line in J and the
    ! variable x only, cannot be held: it is refused, as the ASCII reader refuses it
    if (numVars < ndir_file) then
      write(stderr,'(A,I0,A,I0,A)') 'TECPLOT SZPLT READ ERROR: ', numVars, ' variables for ', ndir_file, ' coordinates.'
      write(stderr,'(A)') 'File: '//trim(filename)
      i = tecFileReaderClose(inputFileHandle)
      err = 1
      return
    endif

    ! ORION holds the coordinates at the nodes, and one location for all solution variables of a block: a zone with a coordinate
    ! at the cells, or with solution variables at the nodes and at the cells, is refused with a message (passive variables,
    ! which hold no values, do not count). Each block takes the location of its zone, so the zones of a file may differ;
    ! orion%tec%node is set when every zone has its solution variables at the nodes, cleared when every zone has them at the
    ! cells, and left as it is when the zones differ or the file has no solution variables.
    nzonen = 0; nzonec = 0
    do inputZone = 1, numZones
      nnodal = 0; ncellc = 0; ncoordc = 0
      do var = 1, numVars
        if (failed(tecZoneVarIsPassive(inputFileHandle, inputZone, var, ispassive), 'tecZoneVarIsPassive')) return
        if (ispassive /= 0) cycle
        if (failed(tecZoneVarGetValueLocation(inputFileHandle, inputZone, var, zloc), 'tecZoneVarGetValueLocation')) return
        if (var <= ndir_file) then
          if (zloc /= 1) ncoordc = ncoordc + 1
        elseif (zloc == 1) then
          nnodal = nnodal + 1
        else
          ncellc = ncellc + 1
        endif
      enddo
      if (ncoordc > 0) then
        write(stderr,'(A,I0,A)') 'TECPLOT SZPLT READ ERROR: a coordinate at the cells in zone ', inputZone, &
          '; ORION reads the coordinates at the nodes.'
        write(stderr,'(A)') 'File: '//trim(filename)
        i = tecFileReaderClose(inputFileHandle)
        err = 1
        return
      endif
      if (nnodal > 0 .and. ncellc > 0) then
        write(stderr,'(A,I0,A)') 'TECPLOT SZPLT READ ERROR: solution variables at the nodes and at the cells in zone ', &
          inputZone, '; ORION reads zones whose solution variables are all at the nodes or all at the cells.'
        write(stderr,'(A)') 'File: '//trim(filename)
        i = tecFileReaderClose(inputFileHandle)
        err = 1
        return
      endif
      if (nnodal > 0) nzonen = nzonen + 1
      if (ncellc > 0) nzonec = nzonec + 1
    enddo
    if (nzonen > 0 .and. nzonec == 0) orion%tec%node = .true.
    if (nzonec > 0 .and. nzonen == 0) orion%tec%node = .false.

    ! A caller doing the two-pass dims-then-data read arrives here a second
    ! time with %block already allocated from the header pass.
    if (allocated(orion%block)) deallocate(orion%block)
    allocate(orion%block(1:numZones))

    ! Zones
    do inputZone = 1, numZones
        want_data = .true.
        if (present(zone_mask)) then
          if (inputZone <= size(zone_mask)) want_data = zone_mask(inputZone)
        endif

        ! Retrieve info about the inputZone
        if (failed(tecZoneGetTitle(inputFileHandle, inputZone, stringCPtr), 'tecZoneGetTitle')) return
        call copyCharArrayToString(stringCPtr, &
            tecStringLength(stringCPtr), zoneTitle)
        call tecStringFree(stringCPtr)

        orion%block(inputZone)%name = zoneTitle
        
        if (failed(tecZoneGetIJK(inputFileHandle, inputZone, &
            iMax, jMax, kMax), 'tecZoneGetIJK')) return

        ! The solution time and the StrandID of the zone, also in a pass with dims_only: the last zone gives those of the file
        if (failed(tecZoneGetSolutionTime(inputFileHandle, inputZone, &
            solutionTime), 'tecZoneGetSolutionTime')) return
        if (failed(tecZoneGetStrandID(inputFileHandle, inputZone, strandID), 'tecZoneGetStrandID')) return

        orion%block(inputZone)%Ni = iMax-1
        orion%block(inputZone)%Nj = jMax-1
        orion%block(inputZone)%Nk = kMax-1

        ndir = ndir_file

        allocate(valueLocation(numVars))
        do var = 1, numVars
            if (failed(tecZoneVarGetValueLocation(inputFileHandle, inputZone, &
                var, valueLocation(var)), 'tecZoneVarGetValueLocation')) return
        enddo

        ! The location of the block is that of the solution variables of its zone: a passive variable, which holds no values,
        ! does not count, as in the check of the locations above. A zone whose solution variables are all passive (a zone of
        ! coordinates only) takes the location of the file, orion%tec%node, at which tec_write_structured_multiblock writes
        ! every block
        onlyNode = .false.; hasValues = .false.
        do var = ndir+1, numVars
          if (failed(tecZoneVarIsPassive(inputFileHandle, inputZone, var, ispassive), 'tecZoneVarIsPassive')) return
          if (ispassive /= 0) cycle
          hasValues = .true.
          if (valueLocation(var)==1) onlyNode = .true.
        enddo
        if (numVars > ndir .and. .not.hasValues) onlyNode = orion%tec%node

        if (onlyNode) then
          vstart = 0
        else
          vstart = 1
        endif

        if (.not. headers_only) &
          allocate(orion%block(inputZone)%mesh(1:ndir,0:iMax-1,0:jMax-1,0:kMax-1))

        if (want_data .and. .not. headers_only) then
          allocate(orion%block(inputZone)%vars(1:numVars-ndir,vstart:max(vstart,iMax-1),vstart:max(vstart,jMax-1),vstart:max(vstart,kMax-1)))
        else
          ! Variable count only
          allocate(orion%block(inputZone)%vars(1:numVars-ndir,1:0,1:0,1:0))
        endif

        if (headers_only) then
          deallocate(valueLocation)
          cycle
        endif


        allocate(varTypes(numVars))
        allocate(passiveVarList(numVars))
        allocate(shareVarFromZone(numVars))
        do var = 1, numVars
            if (failed(tecZoneVarGetType(inputFileHandle, inputZone, &
                var, varTypes(var)), 'tecZoneVarGetType')) return
            if (failed(tecZoneVarIsPassive(inputFileHandle, inputZone, &
                var, passiveVarList(var)), 'tecZoneVarIsPassive')) return
            if (failed(tecZoneVarGetSharedZone(inputFileHandle, inputZone, &
                var, shareVarFromZone(var)), 'tecZoneVarGetSharedZone')) return
        enddo

        ! i = tecZoneConnectivityGetSharedZone(inputFileHandle, &
        !     inputZone, shareConnectivityFromZone)
        ! i = tecZoneFaceNbrGetMode(inputFileHandle, inputZone, &
        !     faceNeighborMode)
        ! if (faceNeighborMode > 4) faceNeighborMode = 1
        ! i = tecZoneFaceNbrGetNumConnections(inputfileHandle, &
        !     inputZone, numFaceConnections)

        ! if (solutionTime /= 0.0 .or. strandID /= 0) &
        !     i = tecZoneSetUnsteadyOptions(outputFileHandle, &
        !         outputZone, solutionTime, strandID)

        ! Read and write inputZone data
        do var = 1, numVars
            ! Coordinates land in %mesh and are needed on every rank
            is_coord = (valueLocation(var)==1 .and. var<=ndir)
            if (.not. want_data .and. .not. is_coord) cycle

            ! A passive variable holds no values in its zone: it reads as zero, the value Tecplot gives it
            if (passiveVarList(var) /= 0 .and. var > ndir) orion%block(inputZone)%vars(var-ndir,:,:,:) = 0.0_R8P

            if (passiveVarList(var) == 0 .and. &
                  shareVarFromZone(var) == 0) then
                if (failed(tecZoneVarGetNumValues(inputFileHandle, &
                          inputZone, var, numValues), 'tecZoneVarGetNumValues')) return
                ! The TecIO reader of this repository (lib/TecIO, TecVersionId 2018.3.0.94816) does not give right, in one call,
                ! the values at the cells of some zones with one node plane or line in a direction (such as the faces i, j and k
                ! of a volume block); it gives them right one layer of cells in K at a time when KMax > 1, and one row of cells
                ! in I at a time when KMax = 1, where a layer in K is the whole zone. So a variable at the cells of a zone with
                ! IMax, JMax or KMax = 1 is read so; the variables at the nodes, and those of zones with more than one node
                ! plane in each direction, are read with one call.
                layer = max(numValues, 1_c_int64_t)
                if (valueLocation(var) /= 1 .and. (iMax == 1 .or. jMax == 1 .or. kMax == 1)) then
                  if (kMax > 1) then
                    layer = max(iMax-1, 1_c_int64_t)*max(jMax-1, 1_c_int64_t)
                  else
                    layer = max(iMax-1, 1_c_int64_t)
                  endif
                endif
                select case (varTypes(var))
                case (1) ! float
                    allocate(floatValues(numValues))
                    do first = 1, numValues, layer
                      if (failed(tecZoneVarGetFloatValues(inputFileHandle, &
                          inputZone, var, first, min(layer, numValues-first+1), &
                          floatValues(first:)), 'tecZoneVarGetFloatValues')) return
                    enddo
                    if (valueLocation(var)==1 .and. var<=ndir) then
                      cnt = 1
                      do k = 0, kMax-1; do j = 0, jMax-1; do i = 0, iMax-1
                            orion%block(inputZone)%mesh(var,i,j,k) = floatValues(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    else
                      cnt = 1
                      do k = vstart, max(vstart,kMax-1); do j = vstart, max(vstart,jMax-1); do i = vstart, max(vstart,iMax-1)
                            orion%block(inputZone)%vars(var-ndir,i,j,k) = floatValues(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    endif
                    deallocate(floatValues)
                case (2) ! double
                    allocate(doubleValues(numValues))
                    do first = 1, numValues, layer
                      if (failed(tecZoneVarGetDoubleValues(inputFileHandle, &
                          inputZone, var, first, min(layer, numValues-first+1), &
                          doubleValues(first:)), 'tecZoneVarGetDoubleValues')) return
                    enddo
                    if (is_coord) then
                      cnt = 1
                      do k = 0, kMax-1; do j = 0, jMax-1; do i = 0, iMax-1
                            orion%block(inputZone)%mesh(var,i,j,k) = doubleValues(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    else
                      cnt = 1
                       do k = vstart, max(vstart,kMax-1); do j = vstart, max(vstart,jMax-1); do i = vstart, max(vstart,iMax-1)
                            orion%block(inputZone)%vars(var-ndir,i,j,k) = doubleValues(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    endif
                    deallocate(doubleValues)
                case (3) ! int32_t
                    allocate(int32Values(numValues))
                    do first = 1, numValues, layer
                      if (failed(tecZoneVarGetInt32Values(inputFileHandle, &
                          inputZone, var, first, min(layer, numValues-first+1), &
                          int32Values(first:)), 'tecZoneVarGetInt32Values')) return
                    enddo
                    if (is_coord) then
                      cnt = 1
                      do k = 0, kMax-1; do j = 0, jMax-1; do i = 0, iMax-1
                            orion%block(inputZone)%mesh(var,i,j,k) = int32Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    else
                      cnt = 1
                       do k = vstart, max(vstart,kMax-1); do j = vstart, max(vstart,jMax-1); do i = vstart, max(vstart,iMax-1)
                            orion%block(inputZone)%vars(var-ndir,i,j,k) = int32Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    endif
                    deallocate(int32Values)
                case (4) ! int16_t
                    allocate(int16Values(numValues))
                    do first = 1, numValues, layer
                      if (failed(tecZoneVarGetInt16Values(inputFileHandle, &
                          inputZone, var, first, min(layer, numValues-first+1), &
                          int16Values(first:)), 'tecZoneVarGetInt16Values')) return
                    enddo
                    if (is_coord) then
                      cnt = 1
                      do k = 0, kMax-1; do j = 0, jMax-1; do i = 0, iMax-1
                            orion%block(inputZone)%mesh(var,i,j,k) = int16Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    else
                      cnt = 1
                       do k = vstart, max(vstart,kMax-1); do j = vstart, max(vstart,jMax-1); do i = vstart, max(vstart,iMax-1)
                            orion%block(inputZone)%vars(var-ndir,i,j,k) = int16Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    endif
                    deallocate(int16Values)
                case (5) ! uint8_t
                    allocate(int8Values(numValues))
                    do first = 1, numValues, layer
                      if (failed(tecZoneVarGetUInt8Values(inputFileHandle, &
                          inputZone, var, first, min(layer, numValues-first+1), &
                          int8Values(first:)), 'tecZoneVarGetUInt8Values')) return
                    enddo
                    if (is_coord) then
                      cnt = 1
                      do k = 0, max(1,kMax-1); do j = 0, jMax-1; do i = 0, iMax-1
                            orion%block(inputZone)%mesh(var,i,j,k) = int8Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    else
                      cnt = 1
                       do k = vstart, max(vstart,kMax-1); do j = vstart, max(vstart,jMax-1); do i = vstart, max(vstart,iMax-1)
                            orion%block(inputZone)%vars(var-ndir,i,j,k) = int8Values(cnt)
                            cnt = cnt + 1
                      enddo; enddo; enddo
                    endif
                    deallocate(int8Values)
                endselect
            endif
        enddo
        
        deallocate(varTypes)
        deallocate(passiveVarList)
        deallocate(valueLocation)
        deallocate(shareVarFromZone)
                  
    enddo ! inputZone loop

    ! The solution time and the StrandID of the last zone, as the ASCII reader returns those of the last zone header: every zone
    ! of a binary file has a solution time, and a static zone, StrandID 0 for TecIO, gets -1, as a zone header without STRANDID.
    ! A file without zones has no time: the most negative real, as for an ASCII file without SOLUTIONTIME
    if (numZones > 0) then
      orion%solutiontime = solutionTime
      orion%strandid = strandID
      if (strandID == 0) orion%strandid = -1
    else
      orion%solutiontime = -huge(1._R8P)
      orion%strandid = -1
    endif

    ! Close old and new files
    err = tecFileReaderClose(inputFileHandle)

  contains

    ! A TecIO call returns a nonzero status when it fails, for instance on a damaged or truncated file: the read ends there,
    ! since what the call returns, the counts that size the arrays among them, is not that of the file. The status is the
    ! return value, a message names the call and the file, and the file is closed.
    logical function failed(status, what)
      integer, intent(in)          :: status
      character(len=*), intent(in) :: what
      integer :: closed
      failed = (status /= 0)
      if (.not. failed) return
      err = status
      write(stderr,'(A,I0,A)') 'TECPLOT SZPLT READ ERROR: '//what//' failed (status ', status, ').'
      write(stderr,'(A)') 'File: '//trim(filename)
      closed = tecFileReaderClose(inputFileHandle)
    endfunction failed

    ! Is text (a variable name) the coordinate name c ('X', 'Y' or 'Z'), in any case?
    ! The same test as in tec_read_ascii.
    logical function is_coordinate_name(text,c)
      character(len=*), intent(in) :: text, c
      character(len=len(text)) :: t
      integer :: n
      t = adjustl(text)
      do n = 1, len(t)
        if (t(n:n) >= 'a' .and. t(n:n) <= 'z') t(n:n) = achar(iachar(t(n:n)) - 32)
      enddo
      is_coordinate_name = (trim(t) == c)
    endfunction is_coordinate_name

  end function tec_read_szplt
# endif


  end module Lib_Tecplot
