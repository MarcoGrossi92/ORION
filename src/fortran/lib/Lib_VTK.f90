!> @ingroup Library
!> @{
!> @defgroup Lib_VTKLibrary Lib_VTK
!> @}

!> Pure Fortran (2003+) library to write and read data conforming the VTK standard
!> @ingroup Lib_TecplotLibrary
module Lib_VTK
!-----------------------------------------------------------------------------------------------------------------------------------
USE IR_Precision                                                                ! Integers and reals precision definition.
USE Lib_Base64                                                                  ! Base64 encoding/decoding procedures.
USE, intrinsic:: ISO_FORTRAN_ENV, only: stdout=>OUTPUT_UNIT, stderr=>ERROR_UNIT ! Standard output/error logical units.
!-----------------------------------------------------------------------------------------------------------------------------------

!-----------------------------------------------------------------------------------------------------------------------------------
implicit none
private
save
! functions for VTK XML
public:: VTK_INI_XML
public:: VTK_FLD_XML
public:: VTK_GEO_XML
public:: VTK_DAT_XML
public:: VTK_VAR_XML
public:: VTK_END_XML
! functions for VTK XML READ
public:: VTK_INI_XML_READ
public:: VTK_FLD_XML_READ
public:: VTK_GEO_XML_READ
public:: VTK_VAR_XML_READ
public:: VTK_END_XML_READ
! functions for VTM XML
public:: VTM_INI_XML
public:: VTM_BLK_XML
public:: VTM_WRF_XML
public:: VTM_END_XML
! functions for VTK LEGACY
public:: VTK_INI
public:: VTK_GEO
public:: VTK_DAT
public:: VTK_VAR
public:: VTK_END
! wrapper
public:: vtk_read_structured_multiblock
public:: vtk_write_structured_multiblock
! 
public:: read_variables_name
!-----------------------------------------------------------------------------------------------------------------------------------

!-----------------------------------------------------------------------------------------------------------------------------------
interface VTK_FLD_XML
  !> Procedure for saving field data (global auxiliary data, eg time, step number, dataset name, etc).
  !>
  !> VTK_FLD_XML is an interface to 7 different functions, there are 2 functions for real field data, 4 functions for integer one
  !> and one function for open and close field data tag.
  !> VTK_FLD_XML must be called after VTK_INI_XML and before VTK_GEO_XML. It must always called three times at least:
  !>
  !> 1. for opening the FieldData tag;
  !> 2. for saving at least one FieldData entry;
  !> 3. for closing the FieldData tag.
  !>
  !> Example of usage:
  !>
  !>```fortran
  !>...
  !>real(R8P)::    time
  !>integer(I4P):: step
  !>...
  !>E_IO=VTK_FLD_XML(fld_action='open')
  !>E_IO=VTK_FLD_XML(fld=time,fname='TIME')
  !>E_IO=VTK_FLD_XML(fld=step,fname='CYCLE')
  !>E_IO=VTK_FLD_XML(fld_action='close')
  !>...
  !>```
  module procedure VTK_FLD_XML_OC, & ! open/close field data tag
                   VTK_FLD_XML_R8, & ! real(R8P)    scalar
                   VTK_FLD_XML_R4, & ! real(R4P)    scalar
                   VTK_FLD_XML_I8, & ! integer(I8P) scalar
                   VTK_FLD_XML_I4, & ! integer(I4P) scalar
                   VTK_FLD_XML_I2, & ! integer(I2P) scalar
                   VTK_FLD_XML_I1    ! integer(I1P) scalar
endinterface
interface VTK_GEO_XML
  !> Procedure for saving mesh with different topologies in VTK-XML standard.
  !>
  !> VTK_GEO_XML is an interface to 15 different functions; there are 2 functions for each of 3 topologies supported and a function
  !> for closing XML pieces: one function for mesh coordinates with R8P precision and one for mesh coordinates with R4P precision.
  !> 1D/3D-rank arrays and packed API for any kinds
  !>
  !>- For StructuredGrid there are 4 functions for each real kinds:
  !>    - inputs are 1D-rank arrays: X[1:NN],Y[1:NN],Z[1:NN];
  !>    - inputs are 3D-rank arrays: X[nx1:nx2,ny1:ny2,nz1:nz2],Y[nx1:nx2,ny1:ny2,nz1:nz2],Z[nx1:nx2,ny1:ny2,nz1:nz2];
  !>    - input is 1D-rank array (packed API): XYZ[1:3,1:NN];
  !>    - input is 3D-rank array (packed API): XYZ[1:3,nx1:nx2,ny1:ny2,nz1:nz2].
  !>
  !> VTK_GEO_XML must be called after VTK_INI_XML. It saves the mesh geometry. The inputs that must be passed
  !> change depending on the topologies chosen. Not all VTK topologies have been implemented (*polydata* topologies are absent).
  !>
  !> @note The XML standard is more powerful than legacy. XML file can contain more than 1 mesh with its
  !> associated variables. Thus there is the necessity to close each *pieces* that compose the data-set saved in the
  !> XML file. The VTK_GEO_XML called in the *close piece* format is used just to close the
  !> current piece before saving another piece or closing the file.
  !>
  !>### Examples of usage
  !>
  !>#### Structured grid calling
  !>```fortran
  !> integer(I4P):: nx1,nx2,ny1,ny2,nz1,nz2,NN
  !> real(R8P)::    X(1:NN),Y(1:NN),Z(1:NN)
  !> ...
  !> E_IO=VTK_GEO_XML(nx1,nx2,ny1,ny2,nz1,nz2,Nn,X,Y,Z)
  !>```
  !>
  !>#### Rectilinear grid calling
  !>```fortran
  !> integer(I4P):: nx1,nx2,ny1,ny2,nz1,nz2
  !> real(R8P)::    X(nx1:nx2),Y(ny1:ny2),Z(nz1:nz2)
  !> ...
  !> E_IO=VTK_GEO_XML(nx1,nx2,ny1,ny2,nz1,nz2,X,Y,Z)
  !>```
  !>
  !>#### Closing piece calling
  !>```fortran
  !> E_IO=VTK_GEO_XML()
  !>```
  module procedure VTK_GEO_XML_STRG_1DA_R8, VTK_GEO_XML_STRG_3DA_R8,  & ! real(R8P) StructuredGrid, 1D/3D Arrays
                   VTK_GEO_XML_STRG_1DAP_R8,VTK_GEO_XML_STRG_3DAP_R8, & ! real(R8P) StructuredGrid, 1D/3D Arrays packed API
                   VTK_GEO_XML_STRG_1DA_R4, VTK_GEO_XML_STRG_3DA_R4,  & ! real(R4P) StructuredGrid, 1D/3D Arrays
                   VTK_GEO_XML_STRG_1DAP_R4,VTK_GEO_XML_STRG_3DAP_R4, & ! real(R4P) StructuredGrid, 1D/3D Arrays packed API
                   VTK_GEO_XML_RECT_R8,                               & ! real(R8P) RectilinearGrid
                   VTK_GEO_XML_RECT_R4,                               & ! real(R4P) RectilinearGrid
                   VTK_GEO_XML_CLOSEP                                   ! closing tag "Piece" function
endinterface
interface VTK_VAR_XML
  !> Procedure for saving data variable(s) in VTK-XML standard.
  !>
  !> VTK_VAR_XML is an interface to 36 different functions, there are 6 functions for scalar variables, 6 functions for vectorial
  !> variables and 6 functions for 3D(or higher) vectorial variables: for all of types the precision can be R8P, R4P, I8P, I4P, I2P
  !> and I1P. This function saves the data variables related (cell-centered or node-centered) to geometric mesh.
  !> 1D/3D-rank arrays and packed API for any kinds
  !> The inputs arrays can be passed as 1D-rank or 3D-rank and the vectorial variables can be component-separated (one for each of
  !> the 3 components) or packed into one multidimensional array:
  !>
  !>- scalar input:
  !>    - input is 1D-rank array: var[1:NC_NN];
  !>    - input is 3D-rank array: var[nx1:nx2,ny1:ny2,nz1:nz2];
  !>- vectorial inputs:
  !>    - inputs are 1D-rank arrays: varX[1:NC_NN],varY[1:NC_NN],varZ[1:NC_NN];
  !>    - inputs are 3D-rank arrays: varX[nx1:nx2,ny1:ny2,nz1:nz2],varY[nx1:nx2,ny1:ny2,nz1:nz2],varX[nx1:nx2,ny1:ny2,nz1:nz2];
  !>- 3D(or higher) vectorial inputs:
  !>    - input is 1D-rank (packed API): var[1:N_COL,1:NC_NN];
  !>    - input is 3D-rank (packed API): var[1:N_COL,nx1:nx2,ny1:ny2,nz1:nz2].
  !>
  !> @note Note that the inputs that must be passed change depending on the data variables type.
  !>
  !>### Examples of usage
  !>
  !>#### Scalar data calling
  !>```fortran
  !> integer(I4P):: NN
  !> real(R8P)::    var(1:NN)
  !> ...
  !> E_IO=VTK_VAR_XML(NN,'Sca',var)
  !> ...
  !>```
  !>
  !>#### Vectorial data calling
  !>```fortran
  !> integer(I4P):: NN
  !> real(R8P)::    varX(1:NN),varY(1:NN),varZ(1:NN),
  !> ...
  !> E_IO=VTK_VAR_XML(NN,'Vec',varX,varY,varZ)
  !> ...
  !>```
  module procedure VTK_VAR_XML_SCAL_1DA_R8,VTK_VAR_XML_SCAL_3DA_R8, & ! real(R8P)    scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_R4,VTK_VAR_XML_SCAL_3DA_R4, & ! real(R4P)    scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I8,VTK_VAR_XML_SCAL_3DA_I8, & ! integer(I8P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I4,VTK_VAR_XML_SCAL_3DA_I4, & ! integer(I4P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I2,VTK_VAR_XML_SCAL_3DA_I2, & ! integer(I2P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I1,VTK_VAR_XML_SCAL_3DA_I1, & ! integer(I1P) scalar    1D/3D array
                   VTK_VAR_XML_VECT_1DA_R8,VTK_VAR_XML_VECT_3DA_R8, & ! real(R8P)    vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_R4,VTK_VAR_XML_VECT_3DA_R4, & ! real(R4P)    vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I8,VTK_VAR_XML_VECT_3DA_I8, & ! integer(I8P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I4,VTK_VAR_XML_VECT_3DA_I4, & ! integer(I4P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I2,VTK_VAR_XML_VECT_3DA_I2, & ! integer(I2P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I1,VTK_VAR_XML_VECT_3DA_I1, & ! integer(I1P) vectorial 1D/3D arrays
                   VTK_VAR_XML_LIST_1DA_R8,VTK_VAR_XML_LIST_3DA_R8, & ! real(R8P)    list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_R4,VTK_VAR_XML_LIST_3DA_R4, & ! real(R4P)    list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I8,VTK_VAR_XML_LIST_3DA_I8, & ! integer(I4P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I4,VTK_VAR_XML_LIST_3DA_I4, & ! integer(I4P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I2,VTK_VAR_XML_LIST_3DA_I2, & ! integer(I2P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I1,VTK_VAR_XML_LIST_3DA_I1    ! integer(I1P) list      1D/3D array
endinterface
interface VTM_WRF_XML
  !> Procedure for saving the list of VTK-XML wrapped files by a mutliblock VTM file.
  !>
  !> VTK_WRF_XML is an interface to 2 different functions, one for files list passed as an array and one for files list passed
  !> a single string. If a single string is used, the delimiter of each file can be customized, while the default values is '&'.
  !>### Examples of usage
  !>
  !>#### Example with array files list: 3 files block with default delimiter
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist=['file_1.vts','file_2.vts','file_3.vtu'])
  !>```
  !>#### Example with single string files list: 3 files block with default delimiter
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist='file_1.vts&file_2.vts&file_3.vtu')
  !>```
  !>#### Example with single string files list: 2 files block with custom delimiter (!!)
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist='file_1.vts!!file_2.vts',delimiter='!!')
  !>```
  module procedure VTM_WRF_XML_array,VTM_WRF_XML_string
endinterface
interface VTK_GEO
  !> Procedure for saving mesh with different topologies in VTK-legacy standard.
  !>
  !> VTK_GEO is an interface to 16 different functions, there are 2 functions for each of 4 different topologies actually supported:
  !> one function for mesh coordinates with R8P precision and one for mesh coordinates with R4P precision.
  !>
  !> @note This function must be called after VTK_INI. It saves the mesh geometry. The inputs that must be passed change depending
  !> on the topologies chosen. Not all VTK topologies have been implemented (*polydata* topologies are absent).
  !>
  !>### Examples of usage
  !>
  !>#### Structured points calling
  !>```fortran
  !> integer(I4P):: Nx,Ny,Nz
  !> real(I8P)::    X0,Y0,Z0,Dx,Dy,Dz
  !> ...
  !> E_IO=VTK_GEO(Nx,Ny,Nz,X0,Y0,Z0,Dx,Dy,Dz)
  !> ...
  !>```
  !>
  !>#### Structured grid calling
  !>```fortran
  !> integer(I4P):: Nx,Ny,Nz,Nnodes
  !> real(R8P)::    X(1:Nnodes),Y(1:Nnodes),Z(1:Nnodes)
  !> ...
  !> E_IO=VTK_GEO(Nx,Ny,Nz,Nnodes,X,Y,Z)
  !> ...
  !>```
  !>
  !>#### Rectilinear grid calling
  !>```fortran
  !> integer(I4P):: Nx,Ny,Nz
  !> real(R8P)::    X(1:Nx),Y(1:Ny),Z(1:Nz)
  !> ...
  !> E_IO=VTK_GEO(Nx,Ny,Nz,X,Y,Z)
  !> ...
  !>```
  module procedure VTK_GEO_STRP_R8,                           & ! real(R8P) STRUCTURED_POINTS
                   VTK_GEO_STRP_R4,                           & ! real(R4P) STRUCTURED_POINTS
                   VTK_GEO_STRG_1DA_R8, VTK_GEO_STRG_3DA_R8,  & ! real(R8P) STRUCTURED_GRID 1D/3D arrays
                   VTK_GEO_STRG_1DAP_R8,VTK_GEO_STRG_3DAP_R8, & ! real(R8P) STRUCTURED_GRID 1D/3D arrays, packed API
                   VTK_GEO_STRG_1DA_R4, VTK_GEO_STRG_3DA_R4,  & ! real(R4P) STRUCTURED_GRID 1D/3D arrays
                   VTK_GEO_STRG_1DAP_R4,VTK_GEO_STRG_3DAP_R4    ! real(R4P) STRUCTURED_GRID 1D/3D arrays, packed API
endinterface
interface VTK_VAR
  !> Procedure for saving data variable(s) in VTK-legacy standard.
  !>
  !> VTK_VAR is an interface to 8 different functions, there are 3 functions for scalar variables, 3 functions for vectorial
  !> variables and 2 functions texture variables: scalar and vectorial data can be R8P, R4P and I4P data while texture variables can
  !> be only R8P or R4P. This function saves the data variables related to geometric mesh.
  !> @note The inputs that must be passed change depending on the data
  !> variables type.
  !>
  !>### Examples of usage
  !>
  !>#### Scalar data calling
  !>```fortran
  !> integer(I4P):: NN
  !> real(R4P)::    var(1:NN)
  !> ...
  !> E_IO=VTK_VAR(NN,'Sca',var)
  !> ...
  !>```
  !>
  !>#### Vectorial data calling
  !>```fortran
  !> integer(I4P):: NN
  !> real(R4P)::    varX(1:NN),varY(1:NN),varZ(1:NN)
  !> ...
  !> E_IO=VTK_VAR('vect',NN,'Vec',varX,varY,varZ)
  !> ...
  !>```
  module procedure VTK_VAR_SCAL_R8, & ! real(R8P)    scalar
                   VTK_VAR_SCAL_R4, & ! real(R4P)    scalar
                   VTK_VAR_SCAL_I4, & ! integer(I4P) scalar
                   VTK_VAR_VECT_R8, & ! real(R8P)    vectorial
                   VTK_VAR_VECT_R4, & ! real(R4P)    vectorial
                   VTK_VAR_VECT_I4, & ! integer(I4P) vectorial
                   VTK_VAR_TEXT_R8, & ! real(R8P)    vectorial (texture)
                   VTK_VAR_TEXT_R4    ! real(R4P)    vectorial (texture)
endinterface
interface VTK_GEO_XML_READ
  !> Procedure for reading mesh with different topologies in VTK-XML standard.
  !>
  !> VTK_GEO_XML_READ is an interface to 15 different functions; there are 2 functions for each of 3 topologies supported and a function
  !> for closing XML pieces: one function for mesh coordinates with R8P (Ok!) precision and one for mesh coordinates with R4P (Not tested!) precision.
  !> 1D/3D-rank arrays and packed API for ascii and raw data, binary is not implemented yet!
  !>
  !>- For StructuredGrid there are 4 functions for each real kinds:
  !>    - inputs are 1D-rank arrays: X[1:NN],Y[1:NN],Z[1:NN]; (Not tested!)
  !>    - inputs are 3D-rank arrays: X[nx1:nx2,ny1:ny2,nz1:nz2],Y[nx1:nx2,ny1:ny2,nz1:nz2],Z[nx1:nx2,ny1:ny2,nz1:nz2]; (Not tested!)
  !>    - input is 1D-rank array (packed API): XYZ[1:3,1:NN]; (Not tested!)
  !>    - input is 3D-rank array (packed API): XYZ[1:3,nx1:nx2,ny1:ny2,nz1:nz2]. (Not tested!)
  !>
  !> VTK_GEO_XML_READ must be called after VTK_INI_XML_READ. It reads the mesh geometry. The inputs that must be passed
  !> change depending on the topologies chosen. Not all VTK topologies have been implemented (*polydata* topologies are absent).
  !>
  !> @note The XML standard is more powerful than legacy. XML file can contain more than 1 mesh with its
  !> associated variables. Thus there is the necessity to close each *pieces* that compose the data-set saved in the
  !> XML file. The VTK_GEO_XML_READ uses the *close piece* format is used just to close the
  !> current piece before saving another piece or closing the file.
  !>
  !>### Examples of usage

  module procedure &
                   VTK_GEO_XML_STRG_1DA_R8_READ, VTK_GEO_XML_STRG_3DA_R8_READ, &! real(R8P) StructuredGrid, 1D/3D Arrays
                   VTK_GEO_XML_STRG_1DAP_R8_READ,VTK_GEO_XML_STRG_3DAP_R8_READ,&! real(R8P) StructuredGrid, 1D/3D Arrays packed API
                   VTK_GEO_XML_STRG_1DA_R4_READ, VTK_GEO_XML_STRG_3DA_R4_READ, &! real(R4P) StructuredGrid, 1D/3D Arrays
                   VTK_GEO_XML_STRG_1DAP_R4_READ,VTK_GEO_XML_STRG_3DAP_R4_READ,&! real(R4P) StructuredGrid, 1D/3D Arrays packed API
                   VTK_GEO_XML_RECT_R8_READ,                                   &! real(R8P) RectilinearGrid
                   VTK_GEO_XML_RECT_R4_READ                                     ! real(R4P) RectilinearGrid
endinterface


interface VTK_VAR_XML_READ
  !> Procedure for reading data variable(s) in VTK-XML standard.
  !>
  !> VTK_VAR_XML is an interface to 36 different functions, there are 6 functions for scalar variables, 6 functions for vectorial
  !> variables and 6 functions for 3D(or higher) vectorial variables: for all of types the precision can be R8P, R4P, I8P, I4P, I2P
  !> and I1P. This function saves the data variables related (cell-centered or node-centered) to geometric mesh.
  !> 1D/3D-rank arrays and packed API for any kinds
  !> The output arrays can be passed as 1D-rank or 3D-rank and the vectorial variables can be component-separated (one for each of
  !> the 3 components) or packed into one multidimensional array:
  !>
  !>- scalar output:
  !>    - output is 1D-rank array: var[1:NC_NN];
  !>    - output is 3D-rank array: var[nx1:nx2,ny1:ny2,nz1:nz2];
  !>- vectorial output:
  !>    - output are 1D-rank arrays: varX[1:NC_NN],varY[1:NC_NN],varZ[1:NC_NN];
  !>    - output are 3D-rank arrays: varX[nx1:nx2,ny1:ny2,nz1:nz2],varY[nx1:nx2,ny1:ny2,nz1:nz2],varX[nx1:nx2,ny1:ny2,nz1:nz2];
  !>- 3D(or higher) vectorial inputs:
  !>    - output is 1D-rank (packed API): var[1:N_COL,1:NC_NN];
  !>    - output is 3D-rank (packed API): var[1:N_COL,nx1:nx2,ny1:ny2,nz1:nz2].
  !>
  !> @note Note that the output that must be passed change depending on the data variables type.
  module procedure VTK_VAR_XML_SCAL_1DA_R8_READ,VTK_VAR_XML_SCAL_3DA_R8_READ, & ! real(R8P)    scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_R4_READ,VTK_VAR_XML_SCAL_3DA_R4_READ, & ! real(R4P)    scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I8_READ,VTK_VAR_XML_SCAL_3DA_I8_READ, & ! integer(I8P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I4_READ,VTK_VAR_XML_SCAL_3DA_I4_READ, & ! integer(I4P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I2_READ,VTK_VAR_XML_SCAL_3DA_I2_READ, & ! integer(I2P) scalar    1D/3D array
                   VTK_VAR_XML_SCAL_1DA_I1_READ,VTK_VAR_XML_SCAL_3DA_I1_READ, & ! integer(I1P) scalar    1D/3D array
                   VTK_VAR_XML_VECT_1DA_R8_READ,VTK_VAR_XML_VECT_3DA_R8_READ, & ! real(R8P)    vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_R4_READ,VTK_VAR_XML_VECT_3DA_R4_READ, & ! real(R4P)    vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I8_READ,VTK_VAR_XML_VECT_3DA_I8_READ, & ! integer(I8P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I4_READ,VTK_VAR_XML_VECT_3DA_I4_READ, & ! integer(I4P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I2_READ,VTK_VAR_XML_VECT_3DA_I2_READ, & ! integer(I2P) vectorial 1D/3D arrays
                   VTK_VAR_XML_VECT_1DA_I1_READ,VTK_VAR_XML_VECT_3DA_I1_READ, & ! integer(I1P) vectorial 1D/3D arrays
                   VTK_VAR_XML_LIST_1DA_R8_READ,VTK_VAR_XML_LIST_3DA_R8_READ, & ! real(R8P)    list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_R4_READ,VTK_VAR_XML_LIST_3DA_R4_READ, & ! real(R4P)    list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I8_READ,VTK_VAR_XML_LIST_3DA_I8_READ, & ! integer(I4P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I4_READ,VTK_VAR_XML_LIST_3DA_I4_READ, & ! integer(I4P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I2_READ,VTK_VAR_XML_LIST_3DA_I2_READ, & ! integer(I2P) list      1D/3D array
                   VTK_VAR_XML_LIST_1DA_I1_READ,VTK_VAR_XML_LIST_3DA_I1_READ    ! integer(I1P) list      1D/3D array
endinterface

interface VTK_FLD_XML_READ
  !> Procedure for saving field data (global auxiliary data, eg time, step number, dataset name, etc).
  !>
  !> VTK_FLD_XML_READ is an interface to 6 different functions, there are 2 functions for real field data and 4 functions for integer.
  !> VTK_FLD_XML_READ must be called after VTK_INI_XML_READ.
  !>
  !> Example of usage:
  !>
  !>```fortran
  !>...
  !>real(R8P)::    time
  !>integer(I4P):: step
  !>...
  !>E_IO=VTK_FLD_XML_READ(fname='TIME',fld=time)
  !>E_IO=VTK_FLD_XML_READ(fname='CYCLE',fld=step)
  !>...
  !>```
  module procedure VTK_FLD_XML_R8_READ, & ! real(R8P)    scalar
                   VTK_FLD_XML_R4_READ, & ! real(R4P)    scalar
                   VTK_FLD_XML_I8_READ, & ! integer(I8P) scalar
                   VTK_FLD_XML_I4_READ, & ! integer(I4P) scalar
                   VTK_FLD_XML_I2_READ, & ! integer(I2P) scalar
                   VTK_FLD_XML_I1_READ    ! integer(I1P) scalar
endinterface


!-----------------------------------------------------------------------------------------------------------------------------------

!-----------------------------------------------------------------------------------------------------------------------------------
! The library uses a small set of internal variables that are private (not accessible from the outside).
integer(I4P), parameter:: maxlen  = 500      !> Max number of characters of static string.
character(1), parameter:: end_rec = char(10) !> End-character for binary-record finalize.
integer(I4P), parameter:: ascii   = 0        !> Ascii-output-format parameter identifier.
integer(I4P), parameter:: binary  = 1        !> Base64-output-format parameter identifier.
integer(I4P), parameter:: raw     = 2        !> Raw-appended-binary-output-format parameter identifier.
integer(I4P), parameter:: bin_app = 3        !> Base64-appended-output-format parameter identifier.
type:: Type_VTK_File
  !> Derived type for handling VTK files.
  !>
  !> @note The OOP encapsulation allows safe use of parallel paradigms.
  integer(I4P)::          f        = ascii !> Current output-format (initialized to ascii format).
  character(len=maxlen):: topology = ''    !> Mesh topology.
  integer(I4P)::          u        = 0_I4P !> Logical unit.
  integer(I4P)::          ua       = 0_I4P !> Logical unit for raw binary XML append file.
#ifdef HUGE
  integer(I8P)::          N_Byte   = 0_I8P !> Number of byte to be written/read.
#else
  integer(I4P)::          N_Byte   = 0_I4P !> Number of byte to be written/read.
#endif
  integer(I8P)::          ioffset  = 0_I8P !> Offset pointer.
  integer(I4P)::          indent   = 0_I4P !> Indent pointer.
  contains
    procedure:: byte_update !> Procedure for updating N_Byte and ioffset pointer.
endtype Type_VTK_File
type(Type_VTK_File), allocatable:: vtk(:)       !> Global data of VTK files [1:Nvtk].
integer(I4P)::                     Nvtk = 0_I4P !> Number of (concurrent) VTK files.
integer(I4P)::                     f    = 0_I4P !> Current VTK file index.
! VTM file data:
type:: Type_VTM_File
  !> Derived type for handling VTM files.
  integer(I4P):: u        = 0_I4P         !> Logical unit.
  integer(I4P):: blk(1:2) = [0_I4P,0_I4P] !> Block indexes.
  integer(I4P):: indent   = 0_I4P         !> Indent pointer.
endtype Type_VTM_File
type(Type_VTM_File):: vtm !> Global data of VTM files.
!> @}
!-----------------------------------------------------------------------------------------------------------------------------------
contains
  ! The library uses five auxiliary procedures that are private thus they cannot be called outside the library.
  function Get_Unit(Free_Unit) result(funit)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for getting a free logic unit.
  !>
  !> The users of does not know which is the logical unit: the library uses this information without boring the users. The logical
  !> unit used is safe-free: if the program calling the library has others logical units used the libary will never use these units,
  !> but it will choice one that is free.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer::                        funit     !> Free logic unit.
  integer, intent(OUT), optional:: Free_Unit !> Free logic unit.
  integer::                        n1        !> Counter.
  integer::                        ios       !> Inquiring flag.
  logical::                        lopen     !> Inquiring flag.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  funit = -1
  if (present(Free_Unit)) Free_Unit = funit
  n1=1
  do
    if ((n1/=stdout).AND.(n1/=stderr)) then
      inquire(unit=n1,opened=lopen,iostat=ios)
      if (ios==0) then
        if (.NOT.lopen) then
          funit = n1 ; if (present(Free_Unit)) Free_Unit = funit
          return
        endif
      endif
    endif
    n1=n1+1
  enddo
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction Get_Unit

! XLF error : "The result of an elemental function must be a nonpointer, nonallocatable scalar, and its type parameters must be constant expressions."
  function Upper_Case(string)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for converting lower case characters of a string to upper case ones.
  !>
  !> The library uses this function in order to achieve case-insensitivty: all character variables used within the libary functions
  !> are pre-processed by Uppper_Case function before these variables are used. So the users can call the library functions without
  !> pay attention of the case of the keywords passed to the functions: calling the function VTK_INI with the string
  !> `E_IO = VTK_INI('Ascii',...)` is equivalent to `E_IO = VTK_INI('ASCII',...)`.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(len=*), intent(IN):: string     !> String to be converted.
  character(len=len(string))::   Upper_Case !> Converted string.
  integer::                      n1         !> Characters counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  Upper_Case = string
  do n1=1,len(string)
    select case(ichar(string(n1:n1)))
    case(97:122)
      Upper_Case(n1:n1)=char(ichar(string(n1:n1))-32) ! Upper case conversion
    endselect
  enddo
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction Upper_Case

  elemental subroutine byte_update(vtk,N_Byte)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Subroutine for updating N_Byte and ioffset pointer.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  class(Type_VTK_File), intent(INOUT):: vtk    !> Global data of VTK file.
#ifdef HUGE
  integer(I8P),         intent(IN)::    N_Byte !> Number of bytes saved.
#else
  integer(I4P),         intent(IN)::    N_Byte !> Number of bytes saved.
#endif
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  vtk%N_Byte = N_Byte
  if (vtk%f==raw) then
#ifdef HUGE
    vtk%ioffset = vtk%ioffset + BYI8P + N_Byte
#else
    vtk%ioffset = vtk%ioffset + BYI4P + N_Byte
#endif
  else
#ifdef HUGE
    vtk%ioffset = vtk%ioffset + ((N_Byte + BYI8P + 2_I8P)/3_I8P)*4_I8P
#else
    vtk%ioffset = vtk%ioffset + ((N_Byte + BYI4P + 2_I4P)/3_I4P)*4_I4P
#endif
  endif
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endsubroutine byte_update

! XLF error: 1516-106 (S) A pure subprogram must not contain references to procedures which are not pure.
  subroutine vtk_update(act,cf,Nvtk,vtk)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Subroutine for updating (adding and removing elements into) vtk array.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),                     intent(IN)::    act        !> Action: 'ADD' one more element, 'REMOVE' current element file.
  integer(I4P),                     intent(INOUT):: cf         !> Current file index (for concurrent files IO).
  integer(I4P),                     intent(INOUT):: Nvtk       !> Number of (concurrent) VTK files.
  type(Type_VTK_File), allocatable, intent(INOUT):: vtk(:)     !> VTK files data.
  type(Type_VTK_File), allocatable               :: vtk_tmp(:) !> Temporary array of VTK files data.
  character(len=len(act))                        :: upper_act !> Converted string.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
! XLF error: 1511-051 (S) The type of the SELECT CASE expression is invalid.
  upper_act = Upper_Case(trim(act))
  select case(upper_act)
  case('ADD')
    if (Nvtk>0_I4P) then
      allocate(vtk_tmp(1:Nvtk))
      vtk_tmp = vtk
      deallocate(vtk)
      Nvtk = Nvtk + 1
      allocate(vtk(1:Nvtk))
      vtk(1:Nvtk-1) = vtk_tmp
      deallocate(vtk_tmp)
      cf = Nvtk
    else
      Nvtk = 1_I4P
      allocate(vtk(1:Nvtk))
      cf = Nvtk
    endif
  case default
    if (Nvtk>1_I4P) then
      allocate(vtk_tmp(1:Nvtk-1))
      if (cf==Nvtk) then
        vtk_tmp = vtk(1:Nvtk-1)
      else
        vtk_tmp(1 :cf-1) = vtk(1   :cf-1)
        vtk_tmp(cf:    ) = vtk(cf+1:    )
      endif
      deallocate(vtk)
      Nvtk = Nvtk - 1
      allocate(vtk(1:Nvtk))
      vtk = vtk_tmp
      deallocate(vtk_tmp)
      cf = 1_I4P
    else
      Nvtk = 0_I4P
      if (allocated(vtk)) deallocate(vtk)
      cf = Nvtk
    endif
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endsubroutine vtk_update



!***********************************************************************************************************************************
! PRIVATE PROCEDURES
!***********************************************************************************************************************************
  function adjustlt(string) result(res)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> adjustlt: extension of adjustl to remove tab characters (char(9))
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=*), intent(in) :: string !> Input String
  character(len=len(string)) :: res      !> Output string with tab characters or blanks removed
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  res = string
  if(len_trim(res)>0) then
    do while ((res(1:1) == char(9) .or. res(1:1) == ' ') .and. len_trim(res)>0)
      res = res(2:)
    enddo
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function

  subroutine attribute_value(buffer, key, pos, po2, st)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> attribute_value: where the value of the attribute key is in the start tag buffer, as XML writes an attribute (XML 1.0,
  !> productions [40] and [41]: the attributes of a start tag, each after a white space; [25]: white space may stand around the
  !> equal sign; [10]: the value in double or in single quotes; [3]: a white space is a blank, a tab, a carriage return or a
  !> line feed). buffer is read from its start: a value in quotes is passed over to its closing quote, as tag_end does, so that
  !> what it holds is not taken for an attribute. st is 0 when the value is buffer(pos:po2), -1 when buffer holds no such
  !> attribute, 1 when the attribute is there and its value cannot be read (no quote, no closing quote, empty).
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=*), intent(IN)  :: buffer !> Start tag
  character(len=*), intent(IN)  :: key    !> Name of the attribute, as buffer writes it
  integer,          intent(OUT) :: pos    !> First character of the value
  integer,          intent(OUT) :: po2    !> Last character of the value
  integer,          intent(OUT) :: st     !> 0 read, -1 not there, 1 there and not readable
  integer                       :: i, j, n
  character(1)                  :: q, v
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  st = -1; pos = 0; po2 = 0
  n = len_trim(buffer)
  q = ' '
  i = 0
  do while (i < n)
    i = i + 1
    ! A value in quotes is passed over to its closing quote
    if (q /= ' ') then
      if (buffer(i:i) == q) q = ' '
      cycle
    endif
    if (buffer(i:i) == '"' .or. buffer(i:i) == "'") then
      q = buffer(i:i)
      cycle
    endif
    ! Outside the values, the name of an attribute follows a white space: otherwise it is the end of a longer name
    if (i > 1) then
      if (.not.blank(buffer(i-1:i-1))) cycle
    endif
    if (i + len(key) - 1 > n) return
    if (buffer(i:i+len(key)-1) /= key) cycle
    j = i + len(key)
    do while (j <= n)
      if (.not.blank(buffer(j:j))) exit
      j = j + 1
    enddo
    if (j > n) return
    if (buffer(j:j) /= '=') cycle
    ! The attribute is there: from here on a value that cannot be read gives 1
    st = 1
    j = j + 1
    do while (j <= n)
      if (.not.blank(buffer(j:j))) exit
      j = j + 1
    enddo
    if (j > n) return
    v = buffer(j:j)
    if (v /= '"' .and. v /= "'") return
    pos = j + 1
    i = index(buffer(pos:n), v)
    ! No closing quote (0), or an empty value (1)
    if (i <= 1) return
    po2 = pos + i - 2
    st = 0
    return
  enddo
  !---------------------------------------------------------------------------------------------------------------------------------
  contains
    pure logical function blank(c)
    character(1), intent(IN) :: c
    blank = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13)
    end function blank
  end subroutine attribute_value

  subroutine get_int(buffer, attrib, val, E_IO, case)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> get_int: get in buffer, the value of attribute 'attrib'
  !> The attribute as XML writes it (attribute_value): the value in double or in single quotes, white space around the equal
  !> sign. E_IO is 0 when the value is read, -1 when buffer holds no such attribute, 1 when the attribute is there and its value
  !> cannot be read (no closing quote, empty, not an integer). val is set only when E_IO = 0: use it only then.
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=*),           intent(IN)  :: buffer  !> String where to search the attrib
  character(len=*),           intent(IN)  :: attrib  !> XML attribute id
  integer(I4P),               intent(OUT) :: val     !> Returned integer value
  integer(I4P),     optional, intent(OUT) :: E_IO
  character(len=*), optional, intent(IN)  :: case
  character(len=:), allocatable           :: key     !> attrib as it is looked for
  integer :: pos, po2, ios, st
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  if(present(E_IO)) E_IO = -1_I4P
  key = trim(adjustlt(Upper_Case(attrib)))
  if(present(case)) then
    if(trim(case)=='lower') key = trim(adjustlt(attrib))
  endif
  call attribute_value(buffer, key, pos, po2, st)
  if (st == -1) return
  if(present(E_IO)) E_IO = 1_I4P
  if (st /= 0) return
  read(buffer(pos:po2),fmt=*,iostat=ios) val
  if (ios == 0 .and. present(E_IO)) E_IO = 0_I4P
  !---------------------------------------------------------------------------------------------------------------------------------
  end subroutine

 
  subroutine get_char(buffer, attrib, val, E_IO, case)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> get_char: get in buffer, the value of attribute 'attrib'
  !> The attribute as XML writes it (attribute_value): the value in double or in single quotes, white space around the equal
  !> sign. E_IO is 0 when the value is read, -1 when buffer holds no such attribute, 1 when the attribute is there and its value
  !> cannot be read (no closing quote, empty). val is allocated and set only when E_IO = 0: use it only then.
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=*),              intent(IN)  :: buffer !> String where to search the attrib
  character(len=*),              intent(IN)  :: attrib !> XML attribute id
  character(len=:), allocatable, intent(OUT) :: val    !> Returned string value
  integer(I4P)    , optional,    intent(OUT) :: E_IO
  character(len=*), optional,    intent(IN)  :: case
  character(len=:), allocatable              :: key    !> attrib as it is looked for
  integer :: pos, po2, ios, st
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  if(present(E_IO)) E_IO = -1_I4P
  key = trim(adjustlt(Upper_Case(attrib)))
  if(present(case)) then
    if(trim(case) == 'lower') key = trim(adjustlt(attrib))
  endif
  call attribute_value(buffer, key, pos, po2, st)
  if (st == -1) return
  if(present(E_IO)) E_IO = 1_I4P
  if (st /= 0) return
  allocate(character(po2-pos+1) :: val)
  read(buffer(pos:po2),fmt='(a)',iostat=ios) val
  if (ios == 0 .and. present(E_IO)) E_IO = 0_I4P
  !---------------------------------------------------------------------------------------------------------------------------------
  end subroutine




  function read_record(buffer, from, cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> read_record: read characters in the unit 'vtk(rf)%u' from position 'from' to read string 'buffer'
  !> The read action stops when finding a EOR character (char(10))
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=:), allocatable, intent(OUT) :: buffer   !> String containing the next record
  integer(I4P),     optional,    intent(IN)  :: from     !> Offset
  integer(I4P),     optional,    intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                               :: rf       !> Real file index.
  integer(i4P)                               :: E_IO
  character                                  :: c
  integer                                    :: n, p
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  n = 1
  buffer = ''
  if (present(from)) then
    p = from
  else
    inquire(unit=vtk(rf)%u, iostat=E_IO, pos=p)     
  end if
  read(unit=vtk(rf)%u, iostat=E_IO, pos=p) c
  do while (c /= end_rec)
!write (*,'(A)',advance="no") c
!    s_buffer(n:n) = c 
    buffer = buffer//c
    n = n + 1
    read(unit=vtk(rf)%u, iostat=E_IO) c; if(E_IO /= 0) exit
  enddo
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function move(inside, to_find, repeat, upper, cf, buffer) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> move: advance in VTK file inside the mark 'inside', until find the mark 'to_find', 'repeat' times
  !---------------------------------------------------------------------------------------------------------------------------------
  character(len=*),              intent(IN)  :: inside     !> XML element where to search 'to_find'
  character(len=*), optional,    intent(IN)  :: to_find    !> Searched XML element
  integer,          optional,    intent(IN)  :: repeat     !> Number of repetitions
  integer(I4P),     optional,    intent(IN)  :: cf         !> Current file index (for concurrent files IO).
  logical,          optional,    intent(IN)  :: upper      !> True if return buffer in upper case
  character(len=:), allocatable, intent(OUT) :: buffer     !> String 
  character(len=:), allocatable              :: buff       !> Auxiliary buffer
  integer(I4P)                               :: rf         !> Real file index
  logical                                    :: up         !> Readl upper case logical
  integer(I4P)                               :: E_IO 
  integer(I4P)                               :: n
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif

  up = .true.
  if(present(upper)) up = upper
  do !search the beginnig of the mark 'inside' 
    E_IO = read_record(buffer, cf=rf); if(E_IO /= 0) exit
    if(.not. up) buff = buffer
    buffer = trim(adjustlt(Upper_Case(buffer)))
    if (index(buffer, '<'//trim(adjustlt(Upper_Case(inside)))) > 0) exit !Mark 'inside' founded once
  enddo

  if(E_IO == 0 .and. present(to_find)) then
    n = 1; if(present(repeat)) n = repeat
    do !search 'repeat' times the mark 'to_find'
      E_IO = read_record(buffer, cf=rf); if(E_IO /= 0) exit
      if(.not. up) buff = buffer
      buffer = trim(adjustlt(Upper_Case(buffer)))
      if (index(buffer, '</'//trim(adjustlt(Upper_Case(inside)))) > 0) exit
      if (index(buffer, '<'//trim(adjustlt(Upper_Case(to_find)))) > 0) n = n - 1 !Mark 'to_find' founded once 
      if (n == 0) exit !Mark 'to_find' founded 'repeat' times
    enddo
    if(.not. up) buffer = buff
    if (n > 0 ) E_IO = -1_I4P
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function move


  function search(from, inside, to_find, with_attribute, of_value, cf, buffer, content) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> search: search in VTK file from position 'pos' inside the mark 'inside', until find the mark 'to_find', eventually, having 
  !> attribute 'with_attribute' matching the value 'of_value'
  !> The marks are found wherever they stand in the records of the file: a record may hold several start and end tags, as a
  !> FieldData element written on one line (XML puts no line break between elements). buffer returns the start tag found, in
  !> upper case, and content the text of the element up to its end tag, in the case of the file, from the record of the start
  !> tag to that of the end tag (the records between are joined as they are). An empty element 'inside' (<FieldData/>) holds
  !> no 'to_find'. A start tag is on one record. A start tag without with_attribute, or whose value of it cannot be read
  !> (get_char), does not match.
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),     optional,    intent(IN)    :: from           !> Offset. Start point
  character(len=*),              intent(IN)    :: inside         !> XML element where to search 'to_find'
  character(len=*),              intent(IN)    :: to_find        !> Searched XML element
  character(len=*),              intent(IN)    :: with_attribute !> XML attribute id
  character(len=*),              intent(IN)    :: of_value       !> Attribute value
  integer(I4P),     optional,    intent(IN)    :: cf             !> Current file index (for concurrent files IO).
  character(len=:), allocatable, intent(INOUT) :: buffer         !> String 
  character(len=:), allocatable, intent(OUT), optional :: content!> String with the content inside 'to_find' element
  integer(I4P)                                 :: rf             !> Real file index
  integer(I4P)                                 :: E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  character(len=:), allocatable                :: strng
  character(len=:), allocatable                :: line           !> A record of the file, as read
  character(len=:), allocatable                :: uline          !> The same record in upper case
  character(len=:), allocatable                :: mark_in        !> '<inside', in upper case
  character(len=:), allocatable                :: mark_find      !> '<to_find', in upper case
  integer(I4P)                                 :: pos
  integer(I4P)                                 :: c              !> Position of uline from which the search goes on
  integer(I4P)                                 :: p, q, r, e
  logical                                      :: match          !> The start tag gives with_attribute the value of_value
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  pos = 1; if (present(from)) pos = from
  if(present(content)) content = ''
  mark_in   = '<'//trim(adjustlt(Upper_Case(inside)))
  mark_find = '<'//trim(adjustlt(Upper_Case(to_find)))
  E_IO = read_record(line, from=pos, cf=rf); if(E_IO /= 0) return
  do !search the beginnig of the mark 'inside' from position 'pos'
    uline = Upper_Case(line)
    c = index(uline, mark_in)
    if (c > 0) exit !Mark 'inside' founded once
    E_IO = read_record(line, cf=rf); if(E_IO /= 0) return
  enddo
  ! An empty element 'inside' holds nothing
  r = tag_end(uline(c:))
  if (r > 1) then
    if (uline(c+r-2:c+r-2) == '/') then
      E_IO = -1_I4P; return
    endif
  endif
  c = c + len(mark_in)
  do !search the mark 'to_find' with the attribute value, after the mark 'inside', in its record and in the next ones
    p = index(uline(c:), mark_find)
    q = index(uline(c:), '</'//mark_in(2:))
    if (q > 0 .and. (p == 0 .or. q < p)) then
      E_IO = -1_I4P; return ! Not found: the end of 'inside' comes first
    endif
    if (p == 0) then ! no more marks in this record
      E_IO = read_record(line, cf=rf); if(E_IO /= 0) return
      uline = Upper_Case(line)
      c = 1
      cycle
    endif
    ! The start tag, from '<' to its '>' on this record, the first one outside the quotes of its attribute values
    p = c + p - 1
    r = tag_end(uline(p:))
    if (r == 0) then
      E_IO = -1_I4P; return
    endif
    r = p + r - 1
    c = r + 1
    buffer = uline(p:r)
    if (len_trim(of_value) == 0) exit !there is no attribute value to seach
    call get_char(buffer, with_attribute, strng, E_IO=E_IO)
    ! strng has a value only when get_char finds the attribute (E_IO = 0), and is compared only then: an .and. may
    ! evaluate both of its operands
    match = .false.
    if (E_IO == 0) match = trim(adjustlt(Upper_Case(strng))) == trim(adjustlt(Upper_Case(of_value)))
    if (match) then  !Attribute match the value
      if (present(content) .and. uline(r-1:r) /= '/>') then
        ! The text of the element up to its end tag, in the case of the file
        e = index(uline(c:), '</'//mark_find(2:))
        if (e > 0) then
          content = line(c:c+e-2)
        else
          content = line(c:)
          do
            E_IO = read_record(strng, cf=rf); if(E_IO /= 0) exit
            e = index(Upper_Case(strng), '</'//mark_find(2:))
            if (e > 0) then
              content = content//strng(1:e-1)
              exit
            endif
            content = content//strng
          enddo
        endif
      endif
      exit
    endif
  enddo
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  subroutine read_variables_name(filename,varname,nodal,split)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> look for and read variables name
  !> The names inside <FieldData> (TIME, CYCLE, ...) are global data, not variables: they are skipped. The file is read up to
  !> its AppendedData element, where the raw appended data begin: their bytes are not text.
  !> The variables are at the nodes when the file holds them as point data, in a PointData element and no CellData element; a
  !> mesh without variables, with neither element, has no variables at the nodes.
  !> A name is the Name attribute of a DataArray start tag (array_name), not any text with the four characters Name, such as
  !> the base64 code of the values of an array in the binary format. Every DataArray start tag outside FieldData gives a name,
  !> empty when the tag has no Name or its value cannot be read.
  !> A tag that does not end on its line (a start tag split over lines: start tags must be on one line) gives no names: split
  !> is true, and a message on the standard error gives the file, the line and the tag.
  !> A FieldData element on one line is read whole, whatever its length (read_line_start), so that its end is seen.
  !---------------------------------------------------------------------------------------------------------------------------------
  character(*), intent(IN)                     :: filename   !> File name.
  character(256), allocatable, intent(OUT)     :: varname(:) !> String with the variables name
  logical, intent(inout)                       :: nodal      !> Switch for variables position
  logical, intent(out), optional               :: split      !> A tag of the file does not end on its line
  integer(I4P)                                 :: E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P) :: unitfile, n, nline
  character(256) :: name, tag
  character(len=:), allocatable :: line
  logical :: complete
  logical :: field                                           !> Inside the FieldData element
  logical :: point, cell                                     !> The file holds a PointData, a CellData element
  !---------------------------------------------------------------------------------------------------------------------------------
  nodal = .false.
  if (present(split)) split = .false.
  open(newunit=unitfile,file=trim(filename),&
         access='SEQUENTIAL',action='READ',status='OLD',iostat=E_IO)
  ! A file that cannot be opened has no variable names (the reader then stops on it with an error)
  if (E_IO /= 0) then
    allocate(varname(0))
    return
  endif
  E_IO = 0; n = 0; field = .false.; nline = 0
  do while(E_IO==0)
    call read_line_start(unitfile, line, complete, E_IO)
    if (E_IO /= 0) exit
    nline = nline + 1
    if (index(line,'<AppendedData')>0) exit
    ! A tag that does not end on its line: no names
    if (unclosed_tag(line, tag)) then
      call unclosed_tag_message(filename, nline, complete, tag)
      if (present(split)) split = .true.
      close(unitfile)
      allocate(varname(0))
      return
    endif
    if (index(line,'<FieldData')>0) field = .not. empty_element(line)
    if (.not.field) then
      if (array_name(line, name)) n = n + 1
    endif
    if (index(line,'</FieldData')>0) field = .false.
  enddo
  allocate(varname(1:n))
  rewind(unitfile)
  E_IO = 0; n = 0; field = .false.; point = .false.; cell = .false.
  do while(E_IO==0)
    call read_line_start(unitfile, line, complete, E_IO)
    ! At the end of the file leave before using the line, as the first pass does
    if (E_IO /= 0) exit
    if (index(line,'<AppendedData')>0) exit
    if (index(line,'<PointData')>0) point = .true.
    if (index(line,'<CellData')>0) cell = .true.
    if (index(line,'<FieldData')>0) field = .not. empty_element(line)
    if (.not.field) then
      if (array_name(line, name)) then
        n = n + 1
        varname(n) = name
      endif
    endif
    if (index(line,'</FieldData')>0) field = .false.
  enddo
  close(unitfile)
  nodal = point .and. .not.cell
  !---------------------------------------------------------------------------------------------------------------------------------
  end subroutine

  subroutine first_array_name(filename,name,found,field_data,split)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> The first array name of a block file, as read_variables_name finds the names (the names inside <FieldData> skipped; empty
  !> for an array whose Name is not there or cannot be read): found is false when the file cannot be opened or holds no array.
  !> The file is read on to its end, or to its AppendedData element, for a tag that does not end on its line: split is true,
  !> with the message of read_variables_name.
  !> field_data tells whether a FieldData element that is not empty comes before that name, where
  !> vtk_write_structured_multiblock writes it.
  !> A FieldData element on one line is read whole, whatever its length (read_line_start), so that its end is seen.
  !---------------------------------------------------------------------------------------------------------------------------------
  character(*),   intent(IN)            :: filename   !> File name.
  character(256), intent(OUT)           :: name       !> The first array name.
  logical,        intent(OUT)           :: found      !> The file names an array.
  logical,        intent(OUT), optional :: field_data !> A FieldData element comes before the first array name.
  logical,        intent(OUT), optional :: split      !> A tag of the file does not end on its line.
  integer(I4P) :: unitfile, E_IO, nline
  character(256) :: tag
  character(len=:), allocatable :: line
  logical :: complete
  logical :: field                         !> Inside the FieldData element
  !---------------------------------------------------------------------------------------------------------------------------------
  name = ''
  found = .false.
  if (present(field_data)) field_data = .false.
  if (present(split)) split = .false.
  open(newunit=unitfile,file=trim(filename),access='SEQUENTIAL',action='READ',status='OLD',iostat=E_IO)
  if (E_IO /= 0) return
  field = .false.; nline = 0
  do
    call read_line_start(unitfile, line, complete, E_IO)
    if (E_IO /= 0) exit
    nline = nline + 1
    if (index(line,'<AppendedData')>0) exit
    if (unclosed_tag(line, tag)) then
      call unclosed_tag_message(filename, nline, complete, tag)
      if (present(split)) split = .true.
      exit
    endif
    ! After the first array name only the tags are looked at
    if (found) cycle
    if (index(line,'<FieldData')>0) then
      field = .not. empty_element(line)
      if (present(field_data)) field_data = field_data .or. field
    endif
    if (.not.field) then
      if (array_name(line, name)) then
        found = .true.
        cycle
      endif
    endif
    if (index(line,'</FieldData')>0) field = .false.
  enddo
  close(unitfile)
  !---------------------------------------------------------------------------------------------------------------------------------
  end subroutine first_array_name

  !> True when line holds the start tag of a DataArray element: name returns the value of its attribute Name as
  !> attribute_value reads it (the word Name after a blank and outside the values of the other attributes, then an equal
  !> sign, with blanks allowed around it, and the value in double or in single quotes: XML 1.0, productions [25] Eq and
  !> [10] AttValue), and is empty when the tag has no Name or its value cannot be read (empty, or without its closing quote).
  logical function array_name(line, name)
  character(*),   intent(IN)  :: line
  character(256), intent(OUT) :: name
  integer                     :: t, e, p1, p2, st
  array_name = .false.
  name = ''
  t = index(line,'<DataArray')
  if (t == 0) return
  array_name = .true.
  ! The start tag, up to its first '>' outside the values in quotes (a value may hold '>': XML 1.0, production [10]), or to the
  ! end of the line
  e = tag_end(line(t:))
  if (e == 0) then
    e = len(line)
  else
    e = t + e - 1
  endif
  call attribute_value(line(t:e), 'Name', p1, p2, st)
  if (st == 0) name = line(t+p1-1:t+p2-1)
  end function array_name

  !> The next line of a file as far as the reader needs it: its first 256 characters, or the whole line when they open a
  !> FieldData element and do not close it (a FieldData element on one line, which may be longer); the rest of any other line,
  !> such as the values of a data array, is passed over without being kept. complete is true when the line read ends there.
  !> ios is that of the read: 0, or the end of the file.
  subroutine read_line_start(u, line, complete, ios)
  integer(I4P),                  intent(IN)  :: u
  character(len=:), allocatable, intent(OUT) :: line
  logical,                       intent(OUT) :: complete
  integer(I4P),                  intent(OUT) :: ios
  character(256)                             :: chunk
  integer(I4P)                               :: sz
  complete = .false.
  read(u,'(A)',advance='no',size=sz,iostat=ios) chunk
  line = chunk(1:sz)
  if (is_iostat_eor(ios)) then
    ios = 0
    complete = .true.
    return
  endif
  if (ios /= 0) return
  if (index(line,'<FieldData')>0) then
    if (index(line,'</FieldData')==0 .and. .not.empty_element(line)) then
      do
        read(u,'(A)',advance='no',size=sz,iostat=ios) chunk
        line = line//chunk(1:sz)
        if (is_iostat_eor(ios)) then
          ios = 0
          complete = .true.
          return
        endif
        if (ios /= 0) return
      enddo
    endif
  endif
  read(u,'(A)',iostat=ios)
  end subroutine read_line_start

  !> The position in s of the '>' that ends the start tag that s begins with: the first '>' outside the quotes of its attribute
  !> values, which may hold '>' (XML 1.0, production [10] AttValue); 0 when s holds none.
  pure integer function tag_end(s)
  character(*), intent(IN) :: s
  integer                  :: i
  character(1)             :: q
  tag_end = 0
  q = ' '
  do i = 1, len(s)
    if (q /= ' ') then
      if (s(i:i) == q) q = ' '
    elseif (s(i:i) == '"' .or. s(i:i) == "'") then
      q = s(i:i)
    elseif (s(i:i) == '>') then
      tag_end = i
      return
    endif
  enddo
  end function tag_end

  !> True when line holds a tag that does not end on it: a '<' with no '>' after it on the line outside the values in quotes of
  !> its attributes, which may hold '>' (tag_end; XML 1.0, production [10]). tag returns the tag as far as the line holds it.
  !> XML allows a start tag over several lines (white space, line breaks included, may stand between its attributes); the
  !> reader takes each tag on its line.
  logical function unclosed_tag(line, tag)
  character(*), intent(IN)  :: line
  character(*), intent(OUT) :: tag
  integer                   :: p, q, e
  unclosed_tag = .false.
  tag = ''
  p = 1
  do
    q = index(line(p:), '<')
    if (q == 0) return
    p = p + q - 1
    e = tag_end(line(p:))
    if (e == 0) then
      unclosed_tag = .true.
      tag = line(p:)
      return
    endif
    ! The next tag is looked for after the end of this one
    p = p + e
  enddo
  end function unclosed_tag

  !> The message of a tag that does not end on its line, on the standard error: the file, the line and the tag; complete is
  !> false when the line is longer than the part of it that the reader reads.
  subroutine unclosed_tag_message(filename, nline, complete, tag)
  character(*), intent(IN) :: filename, tag
  integer(I4P), intent(IN) :: nline
  logical,      intent(IN) :: complete
  if (complete) then
    write(stderr,'(A)') 'VTK READ ERROR: '//trim(filename)//', line '//trim(str(no_sign=.true.,n=nline))// &
                        ': a tag that does not end on its line (start tags must be on one line): '//trim(tag)
  else
    write(stderr,'(A)') 'VTK READ ERROR: '//trim(filename)//', line '//trim(str(no_sign=.true.,n=nline))// &
                        ': a tag that does not end in the first '//trim(str(no_sign=.true.,n=len(tag)))// &
                        ' characters of its line: '//trim(tag)
  endif
  end subroutine unclosed_tag_message

  !> True when the FieldData start tag on line closes itself (<FieldData/>, <FieldData .../>): an empty element. The tag ends at
  !> its first '>' outside the values in quotes of its attributes, which may hold '>' (tag_end; XML 1.0, production [10]).
  logical function empty_element(line)
  character(*), intent(IN) :: line
  integer(I4P)             :: k, e
  k = index(line,'<FieldData')
  e = tag_end(line(k:))
  empty_element = .false.
  if (e > 1) empty_element = line(k+e-2:k+e-2) == '/'
  end function empty_element

  ! VTK functions
  function VTK_INI_XML(output_format,filename,mesh_topology,cf,nx1,nx2,ny1,ny2,nz1,nz2) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Procedure for initializing VTK-XML file.
  !>
  !> The XML standard is more powerful than legacy one. It is flexible but on the other hand is (but not so more using this library
  !> ...) complex than legacy standard. The output of XML functions is a well-formated valid XML file, at least for the
  !> ascii, binary and binary appended formats (in the raw-binary format the library uses raw-binary-appended format that is not a
  !> valid XML file).
  !> Note that the XML functions have the same name of legacy functions with the suffix *XML*.
  !> @note This function must be the first to be called.
  !>
  !> Supported output formats are (the passed specifier value is case insensitive):
  !>- ASCII: data are saved in ASCII format;
  !>- BINARY: data are saved in base64 encoded format;
  !>- RAW: data are saved in raw-binary format in the appended tag of the XML file;
  !>- BINARY-APPENDED: data are saved in base64 encoded format in the appended tag of the XML file.
  !> Supported topologies are:
  !>- RectilinearGrid;
  !>- StructuredGrid;
  !>### Example of usage
  !>```fortran
  !> integer(I4P):: nx1,nx2,ny1,ny2,nz1,nz2
  !> ...
  !> E_IO = VTK_INI_XML('BINARY','XML_RECT_BINARY.vtr','RectilinearGrid',nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2)
  !> ...
  !>```
  !> Note that the file extension is necessary in the file name. The XML standard has different extensions for each
  !> different topologies (e.g. *vtr* for rectilinear topology). See the VTK-standard file for more information.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::            output_format !> Output format: ASCII, BINARY, RAW or BINARY-APPENDED.
  character(*), intent(IN)::            filename      !> File name.
  character(*), intent(IN)::            mesh_topology !> Mesh topology.
  integer(I4P), intent(OUT), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P), intent(IN),  optional:: nx1           !> Initial node of x axis.
  integer(I4P), intent(IN),  optional:: nx2           !> Final node of x axis.
  integer(I4P), intent(IN),  optional:: ny1           !> Initial node of y axis.
  integer(I4P), intent(IN),  optional:: ny2           !> Final node of y axis.
  integer(I4P), intent(IN),  optional:: nz1           !> Initial node of z axis.
  integer(I4P), intent(IN),  optional:: nz2           !> Final node of z axis.
  integer(I4P)::                        E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::               s_buffer      !> Buffer string.
  integer(I4P)::                        rf            !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  if (.not.ir_initialized) call IR_Init
  if (.not.b64_initialized) call b64_init
  call vtk_update(act='add',cf=rf,Nvtk=Nvtk,vtk=vtk)
  f = rf
  if (present(cf)) cf = rf
  vtk(rf)%topology = trim(mesh_topology)
  select case(trim(Upper_Case(output_format)))
  case('ASCII')
    vtk(rf)%f = ascii
    open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),form='FORMATTED',&
         access='SEQUENTIAL',action='WRITE',status='REPLACE',iostat=E_IO)
    ! A file that cannot be opened (no such directory, no permission) is the error of the call: nothing is written to
    ! its unit, which is not connected
    if (E_IO /= 0) return
    ! writing header of file
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'<?xml version="1.0"?>'
    if (endian==endianL) then
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="LittleEndian">'
    else
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="BigEndian">'
    endif
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = 2
    select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      s_buffer = repeat(' ',vtk(rf)%indent)//'<'//trim(vtk(rf)%topology)//' WholeExtent="'//&
                 trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//                             &
                 trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//                             &
                 trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    endselect
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
  case('RAW','BINARY-APPENDED')
    vtk(rf)%f = raw
    if (trim(Upper_Case(output_format))=='BINARY-APPENDED') vtk(rf)%f = bin_app
    open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),&
         form='UNFORMATTED',access='STREAM',action='WRITE',status='REPLACE',iostat=E_IO)
    ! A file that cannot be opened (no such directory, no permission) is the error of the call: nothing is written to
    ! its unit, which is not connected
    if (E_IO /= 0) return
    ! writing header of file
    write(unit=vtk(rf)%u,iostat=E_IO)'<?xml version="1.0"?>'//end_rec
    if (endian==endianL) then
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="LittleEndian">'
    else
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="BigEndian">'
    endif
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = 2
    select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      s_buffer = repeat(' ',vtk(rf)%indent)//'<'//trim(vtk(rf)%topology)//' WholeExtent="'//&
                 trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//                             &
                 trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//                             &
                 trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    endselect
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    ! opening the SCRATCH file used for appending raw binary data
    open(unit=Get_Unit(vtk(rf)%ua), form='UNFORMATTED', access='STREAM', action='READWRITE', status='SCRATCH', iostat=E_IO)
    if (E_IO /= 0) then
      close(unit=vtk(rf)%u)
      return
    endif
    vtk(rf)%ioffset = 0 ! initializing offset pointer
  case('BINARY')
    vtk(rf)%f = binary
    open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),&
         form='UNFORMATTED',access='STREAM',action='WRITE',status='REPLACE',iostat=E_IO)
    ! A file that cannot be opened (no such directory, no permission) is the error of the call: nothing is written to
    ! its unit, which is not connected
    if (E_IO /= 0) return
    ! writing header of file
    write(unit=vtk(rf)%u,iostat=E_IO)'<?xml version="1.0"?>'//end_rec
    if (endian==endianL) then
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="LittleEndian">'
    else
      s_buffer = '<VTKFile type="'//trim(vtk(rf)%topology)//'" version="0.1" byte_order="BigEndian">'
    endif
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = 2
    select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      s_buffer = repeat(' ',vtk(rf)%indent)//'<'//trim(vtk(rf)%topology)//' WholeExtent="'//&
                 trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//                             &
                 trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//                             &
                 trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    endselect
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_INI_XML

  function VTK_FLD_XML_OC(fld_action,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for open/close field data tag.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::           fld_action !> Field data tag action: OPEN or CLOSE tag.
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf         !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(trim(Upper_Case(fld_action)))
  case('OPEN')
    select case(vtk(rf)%f)
    case(ascii)
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<FieldData>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    case(raw,binary,bin_app)
      write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<FieldData>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    endselect
  case('CLOSE')
    select case(vtk(rf)%f)
    case(ascii)
      vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</FieldData>'
    case(raw,binary,bin_app)
      vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</FieldData>'//end_rec
    endselect
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_OC

  function VTK_FLD_XML_R8(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  real(R8P),    intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'//&
             trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfTuples="1" Name="'//trim(fname)// &
             '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYR8P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(BYR8P,I4P)],a2=[fld],packed=fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_R8

  function VTK_FLD_XML_R4(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  real(R4P),    intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'//&
             trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfTuples="1" Name="'//trim(fname)// &
             '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYR4P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(BYR4P,I4P)],a2=[fld],packed=fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_R4

  function VTK_FLD_XML_I8(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (I8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I8P), intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'// &
               trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" NumberOfTuples="1" Name="'//trim(fname)// &
               '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYI8P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(BYI8P,I4P)],a2=[fld],packed=fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_I8

  function VTK_FLD_XML_I4(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (I4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I8P)::                       Nfldp    !> Dimension of fldp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'// &
               trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" NumberOfTuples="1" Name="'//trim(fname)// &
               '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYI4P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    Nfldp=size(transfer([int(BYI4P,I4P),fld],fldp),kind=I8P) ; if (allocated(fldp)) deallocate(fldp) ; allocate(fldp(1:Nfldp))
    fldp = transfer([int(BYI4P,I4P),fld],fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_I4

  function VTK_FLD_XML_I2(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (I2P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I2P), intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'// &
               trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" NumberOfTuples="1" Name="'//trim(fname)// &
               '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYI2P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(BYI2P,I4P)],a2=[fld],packed=fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_I2

  function VTK_FLD_XML_I1(fld,fname,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field data (global auxiliary data, e.g. time, step number, data set name...) (I1P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I1P), intent(IN)::           fld      !> Field data value.
  character(*), intent(IN)::           fname    !> Field data name.
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          fldp(:)  !> Packed field data.
  character(len=:), allocatable::      fld64    !> Field data encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" NumberOfTuples="1" Name="'//trim(fname)//'" format="ascii">'// &
               trim(str(n=fld))//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" NumberOfTuples="1" Name="'//trim(fname)// &
               '" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(BYI1P,I4P))
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',1_I4P
    write(unit=vtk(rf)%ua,iostat=E_IO)fld
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" NumberOfTuples="1" Name="'//trim(fname)//'" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(BYI1P,I4P)],a2=[fld],packed=fldp)
    call b64_encode(n=fldp,code=fld64) ; deallocate(fldp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//fld64//end_rec ; deallocate(fld64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_FLD_XML_I1

  function VTK_GEO_XML_STRG_1DA_R8(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R8P, 1D Arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1      !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2      !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1      !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2      !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1      !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2      !> Final node of z axis.
  integer(I4P), intent(IN)::           NN       !> Number of all nodes.
  real(R8P),    intent(IN)::           X(1:)    !> X coordinates [1:NN].
  real(R8P),    intent(IN)::           Y(1:)    !> Y coordinates [1:NN].
  real(R8P),    intent(IN)::           Z(1:)    !> Z coordinates [1:NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I1P), allocatable::          XYZp(:)  !> Packed coordinates data.
  character(len=:), allocatable::      XYZ64    !> X, Y, Z coordinates encoded in base64.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NN
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=X(n1))//' '//str(n=Y(n1))//' '//str(n=Z(n1))
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)(X(n1),Y(n1),Z(n1),n1=1,NN)
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR8P,I4P)],a2=[(X(n1),Y(n1),Z(n1),n1=1,NN)],packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_1DA_R8

  function VTK_GEO_XML_STRG_3DA_R8(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R8P, 3D Arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1               !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2               !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1               !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2               !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1               !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2               !> Final node of z axis.
  integer(I4P), intent(IN)::           NN                !> Number of all nodes.
  real(R8P),    intent(IN)::           X(nx1:,ny1:,nz1:) !> X coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  real(R8P),    intent(IN)::           Y(nx1:,ny1:,nz1:) !> Y coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  real(R8P),    intent(IN)::           Z(nx1:,ny1:,nz1:) !> Z coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  integer(I4P), intent(IN), optional:: cf                !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO              !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I1P), allocatable::          XYZp(:)           !> Packed coordinates data.
  character(len=:), allocatable::      XYZ64             !> X, Y, Z coordinates encoded in base64.
  character(len=maxlen)::              s_buffer          !> Buffer string.
  integer(I4P)::                       rf                !> Real file index.
  integer(I4P)::                       nx,ny,nz          !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do nz=nz1,nz2
      do ny=ny1,ny2
        do nx=nx1,nx2
          write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                     str(n=X(nx,ny,nz))//' '//str(n=Y(nx,ny,nz))//' '//str(n=Z(nx,ny,nz))
        enddo
      enddo
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)(((X(nx,ny,nz),Y(nx,ny,nz),Z(nx,ny,nz),nx=nx1,nx2),ny=ny1,ny2),nz=nz1,nz2)
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR8P,I4P)],a2=[(((X(nx,ny,nz),Y(nx,ny,nz),Z(nx,ny,nz),nx=nx1,nx2),ny=ny1,ny2),nz=nz1,nz2)],&
                   packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_3DA_R8

  function VTK_GEO_XML_STRG_1DAP_R8(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R8P, 1D Arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1        !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2        !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1        !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2        !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1        !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2        !> Final node of z axis.
  integer(I4P), intent(IN)::           NN         !> Number of all nodes.
  real(R8P),    intent(IN)::           XYZ(1:,1:) !> X, Y, Z coordinates (packed API) [1:3,1:NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I1P), allocatable::          XYZp(:)    !> Packed coordinates data.
  character(len=:), allocatable::      XYZ64      !> X, Y, Z coordinates encoded in base64.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NN
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                 str(n=XYZ(1,n1))//' '//str(n=XYZ(2,n1))//' '//str(n=XYZ(3,n1))
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)XYZ
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR8P,I4P)],a2=reshape(XYZ,[3*NN]),packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_1DAP_R8

  function VTK_GEO_XML_STRG_3DAP_R8(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R8P, 3D Arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1                    !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2                    !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1                    !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2                    !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1                    !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2                    !> Final node of z axis.
  integer(I4P), intent(IN)::           NN                     !> Number of all nodes.
  real(R8P),    intent(IN)::           XYZ(1:,nx1:,ny1:,nz1:) !> X, Y, Z coordinates (packed API).
  integer(I4P), intent(IN), optional:: cf                     !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO              !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I1P), allocatable::          XYZp(:)                !> Packed coordinates data.
  character(len=:), allocatable::      XYZ64                  !> X, Y, Z coordinates encoded in base64.
  character(len=maxlen)::              s_buffer               !> Buffer string.
  integer(I4P)::                       rf                     !> Real file index.
  integer(I4P)::                       nx,ny,nz               !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do nz=nz1,nz2
      do ny=ny1,ny2
        do nx=nx1,nx2
          write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                    str(n=XYZ(1,nx,ny,nz))//' '//str(n=XYZ(2,nx,ny,nz))//' '//str(n=XYZ(3,nx,ny,nz))
        enddo
      enddo
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)XYZ
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR8P,I4P)],a2=reshape(XYZ,[3*NN]),packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_3DAP_R8

  function VTK_GEO_XML_STRG_1DA_R4(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R4P, 1D Arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1      !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2      !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1      !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2      !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1      !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2      !> Final node of z axis.
  integer(I4P), intent(IN)::           NN       !> Number of all nodes.
  real(R4P),    intent(IN)::           X(1:)    !> X coordinates [1:NN].
  real(R4P),    intent(IN)::           Y(1:)    !> Y coordinates [1:NN].
  real(R4P),    intent(IN)::           Z(1:)    !> Z coordinates [1:NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)  !> Packed data.
  character(len=:), allocatable::      XYZ64    !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NN
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=X(n1))//' '//str(n=Y(n1))//' '//str(n=Z(n1))
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)(X(n1),Y(n1),Z(n1),n1=1,NN)
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR4P,I4P)],a2=[(X(n1),Y(n1),Z(n1),n1=1,NN)],packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_1DA_R4

  function VTK_GEO_XML_STRG_3DA_R4(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R4P, 3D Arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1               !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2               !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1               !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2               !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1               !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2               !> Final node of z axis.
  integer(I4P), intent(IN)::           NN                !> Number of all nodes.
  real(R4P),    intent(IN)::           X(nx1:,ny1:,nz1:) !> X coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  real(R4P),    intent(IN)::           Y(nx1:,ny1:,nz1:) !> Y coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  real(R4P),    intent(IN)::           Z(nx1:,ny1:,nz1:) !> Z coordinates [nx1:nx2,ny1:ny2,nz1:nz2].
  integer(I4P), intent(IN), optional:: cf                !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO              !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer          !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)           !> Packed data.
  character(len=:), allocatable::      XYZ64             !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf                !> Real file index.
  integer(I4P)::                       nx,ny,nz          !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do nz=nz1,nz2
      do ny=ny1,ny2
        do nx=nx1,nx2
          write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                     str(n=X(nx,ny,nz))//' '//str(n=Y(nx,ny,nz))//' '//str(n=Z(nx,ny,nz))
        enddo
      enddo
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)(((X(nx,ny,nz),Y(nx,ny,nz),Z(nx,ny,nz),nx=nx1,nx2),ny=ny1,ny2),nz=nz1,nz2)
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR4P,I4P)],a2=[(((X(nx,ny,nz),Y(nx,ny,nz),Z(nx,ny,nz),nx=nx1,nx2),ny=ny1,ny2),nz=nz1,nz2)], &
                   packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_3DA_R4

  function VTK_GEO_XML_STRG_1DAP_R4(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R4P, 1D Arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1        !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2        !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1        !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2        !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1        !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2        !> Final node of z axis.
  integer(I4P), intent(IN)::           NN         !> Number of all nodes.
  real(R4P),    intent(IN)::           XYZ(1:,1:) !> X, Y, Z coordinates (packed API) [1:3,1:NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)    !> Packed data.
  character(len=:), allocatable::      XYZ64      !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NN
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                 str(n=XYZ(1,n1))//' '//str(n=XYZ(2,n1))//' '//str(n=XYZ(3,n1))
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)XYZ
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR4P,I4P)],a2=reshape(XYZ,[3*NN]),packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_1DAP_R4

  function VTK_GEO_XML_STRG_3DAP_R4(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b StructuredGrid topology (R4P, 3D Arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1                    !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2                    !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1                    !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2                    !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1                    !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2                    !> Final node of z axis.
  integer(I4P), intent(IN)::           NN                     !> Number of all nodes.
  real(R4P),    intent(IN)::           XYZ(1:,nx1:,ny1:,nz1:) !> X, Y, Z coordinates (packed API) [1:3,nx1:nx2,ny1:ny2,nz1:nz2].
  integer(I4P), intent(IN), optional:: cf                     !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer               !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)                !> Packed data.
  character(len=:), allocatable::      XYZ64                  !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf                     !> Real file index.
  integer(I4P)::                       nx,ny,nz               !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="ascii">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer)
    do nz=nz1,nz2
      do ny=ny1,ny2
        do nx=nx1,nx2
          write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                                    str(n=XYZ(1,nx,ny,nz))//' '//str(n=XYZ(2,nx,ny,nz))//' '//str(n=XYZ(3,nx,ny,nz))
        enddo
      enddo
    enddo
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//                                                                  &
               '<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="appended" offset="'// &
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NN*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NN
    write(unit=vtk(rf)%ua,iostat=E_IO)XYZ
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Points>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" NumberOfComponents="3" Name="Points" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(3*NN*BYR4P,I4P)],a2=reshape(XYZ,[3*NN]),packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Points>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_STRG_3DAP_R4

  function VTK_GEO_XML_RECT_R8(nx1,nx2,ny1,ny2,nz1,nz2,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b RectilinearGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1        !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2        !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1        !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2        !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1        !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2        !> Final node of z axis.
  real(R8P),    intent(IN)::           X(nx1:nx2) !> X coordinates.
  real(R8P),    intent(IN)::           Y(ny1:ny2) !> Y coordinates.
  real(R8P),    intent(IN)::           Z(nz1:nz2) !> Z coordinates.
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)    !> Packed data.
  character(len=:), allocatable::      XYZ64      !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Coordinates>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="X" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR8P, iostat=E_IO)(X(n1),n1=nx1,nx2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Y" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR8P, iostat=E_IO)(Y(n1),n1=ny1,ny2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Z" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR8P, iostat=E_IO)(Z(n1),n1=nz1,nz2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Coordinates>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="X" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (nx2-nx1+1)*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',(nx2-nx1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(X(n1),n1=nx1,nx2)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Y" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (ny2-ny1+1)*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',(ny2-ny1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(Y(n1),n1=ny1,ny2)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Z" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (nz2-nz1+1)*BYR8P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',(nz2-nz1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(Z(n1),n1=nz1,nz2)
    vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Coordinates>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="X" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((nx2-nx1+1)*BYR8P,I4P)],a2=X,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Y" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((ny2-ny1+1)*BYR8P,I4P)],a2=Y,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="Z" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((nz2-nz1+1)*BYR8P,I4P)],a2=Z,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_RECT_R8

  function VTK_GEO_XML_RECT_R4(nx1,nx2,ny1,ny2,nz1,nz2,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with \b RectilinearGrid topology (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           nx1        !> Initial node of x axis.
  integer(I4P), intent(IN)::           nx2        !> Final node of x axis.
  integer(I4P), intent(IN)::           ny1        !> Initial node of y axis.
  integer(I4P), intent(IN)::           ny2        !> Final node of y axis.
  integer(I4P), intent(IN)::           nz1        !> Initial node of z axis.
  integer(I4P), intent(IN)::           nz2        !> Final node of z axis.
  real(R4P),    intent(IN)::           X(nx1:nx2) !> X coordinates.
  real(R4P),    intent(IN)::           Y(ny1:ny2) !> Y coordinates.
  real(R4P),    intent(IN)::           Z(nz1:nz2) !> Z coordinates.
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          XYZp(:)    !> Packed data.
  character(len=:), allocatable::      XYZ64      !> X, Y, Z coordinates encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                      trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                      trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Coordinates>' ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="X" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR4P, iostat=E_IO)(X(n1),n1=nx1,nx2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Y" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR4P, iostat=E_IO)(Y(n1),n1=ny1,ny2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Z" format="ascii">'
    write(unit=vtk(rf)%u,fmt=FR4P, iostat=E_IO)(Z(n1),n1=nz1,nz2)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>' ; vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                      trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                      trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<Coordinates>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="X" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (nx2-nx1+1)*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',(nx2-nx1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(X(n1),n1=nx1,nx2)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Y" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (ny2-ny1+1)*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',(ny2-ny1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(Y(n1),n1=ny1,ny2)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Z" format="appended" offset="'//&
               trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = (nz2-nz1+1)*BYR4P)
    write(unit=vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',(nz2-nz1+1)
    write(unit=vtk(rf)%ua,iostat=E_IO)(Z(n1),n1=nz1,nz2)
    vtk(rf)%indent = vtk(rf)%indent - 2  ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'//end_rec
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Piece Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                                              trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                                              trim(str(n=nz1))//' '//trim(str(n=nz2))//'">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<Coordinates>'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="X" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((nx2-nx1+1)*BYR4P,I4P)],a2=X,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Y" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((ny2-ny1+1)*BYR4P,I4P)],a2=Y,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="Z" format="binary">'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int((nz2-nz1+1)*BYR4P,I4P)],a2=Z,packed=XYZp)
    call b64_encode(n=XYZp,code=XYZ64) ; deallocate(XYZp)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//XYZ64//end_rec ; deallocate(XYZ64)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
    vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Coordinates>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_RECT_R4


  function VTK_GEO_XML_CLOSEP(cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for closing mesh block data.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN), optional:: cf   !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf   !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  vtk(rf)%indent = vtk(rf)%indent - 2
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Piece>'
  case(raw,binary,bin_app)
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</Piece>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_XML_CLOSEP


  function VTK_DAT_XML(var_location,var_block_action,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for initializing/finalizing the saving of data associated to the mesh.
  !>
  !> Function that **must** be called before saving the data related to geometric mesh, this function initializes the
  !> saving of data variables indicating the *type* (node or cell centered) of variables that will be saved.
  !> @note A single file can contain both cell and node centered variables. In this case the VTK_DAT_XML function must be
  !> called two times, before saving cell-centered variables and before saving node-centered variables.
  !>
  !>### Examples of usage
  !>
  !>#### Opening node piece
  !>```fortran
  !> E_IO=VTK_DAT_XML('node','OPeN')
  !>```
  !>
  !>#### Closing node piece
  !>```fortran
  !> E_IO=VTK_DAT_XML('node','CLosE')
  !>```
  !>
  !>#### Opening cell piece
  !>```fortran
  !> E_IO=VTK_DAT_XML('cell','OPEN')
  !>```
  !>
  !>#### Closing cell piece
  !>```fortran
  !> E_IO=VTK_DAT_XML('cell','close')
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::           var_location     !> Location of saving variables: CELL or NODE centered.
  character(*), intent(IN)::           var_block_action !> Variables block action: OPEN or CLOSE block.
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf               !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    select case(trim(Upper_Case(var_location)))
    case('CELL')
      select case(trim(Upper_Case(var_block_action)))
      case('OPEN')
        write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<CellData>' ; vtk(rf)%indent = vtk(rf)%indent + 2
      case('CLOSE')
        vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</CellData>'
      endselect
    case('NODE')
      select case(trim(Upper_Case(var_block_action)))
      case('OPEN')
        write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<PointData>' ; vtk(rf)%indent = vtk(rf)%indent + 2
      case('CLOSE')
        vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</PointData>'
      endselect
    endselect
  case(raw,binary,bin_app)
    select case(trim(Upper_Case(var_location)))
    case('CELL')
      select case(trim(Upper_Case(var_block_action)))
      case('OPEN')
        write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<CellData>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
      case('CLOSE')
        vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</CellData>'//end_rec
      endselect
    case('NODE')
      select case(trim(Upper_Case(var_block_action)))
      case('OPEN')
        write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<PointData>'//end_rec ; vtk(rf)%indent = vtk(rf)%indent + 2
      case('CLOSE')
        vtk(rf)%indent = vtk(rf)%indent - 2 ; write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</PointData>'//end_rec
      endselect
    endselect
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_DAT_XML

  function VTK_VAR_XML_SCAL_1DA_R8(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  real(R8P),    intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYR8P,I4P)],a2=var,packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_R8

  function VTK_VAR_XML_SCAL_3DA_R8(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R8P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  real(R8P),    intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)', iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)', iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYR8P,I4P)],a2=reshape(var,[NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_R8

  function VTK_VAR_XML_SCAL_1DA_R4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  real(R4P),    intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)', iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)', iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYR4P,I4P)],a2=var,packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_R4

  function VTK_VAR_XML_SCAL_3DA_R4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R4P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  real(R4P),    intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)', iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)', iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYR4P,I4P)],a2=reshape(var,[NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_R4

  function VTK_VAR_XML_SCAL_1DA_I8(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I8P), intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI8P,I4P)],a2=var,packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_I8

  function VTK_VAR_XML_SCAL_3DA_I8(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I8P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  integer(I8P), intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI8P,I4P)],a2=reshape(var,[NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_I8

  function VTK_VAR_XML_SCAL_1DA_I4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I4P), intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  integer(I8P)::                       Nvarp    !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)// &
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)// &
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    Nvarp=size(transfer([int(NC_NN*BYI4P,I4P),var],varp),kind=I8P) ; if (allocated(varp)) deallocate(varp) ; allocate(varp(1:Nvarp))
    varp = transfer([int(NC_NN*BYI4P,I4P),var],varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_I4

  function VTK_VAR_XML_SCAL_3DA_I4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I4P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  integer(I4P), intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  integer(I8P)::                       Nvarp         !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)// &
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)// &
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    Nvarp=size(transfer([int(NC_NN*BYI4P,I4P),reshape(var,[NC_NN])],varp),kind=I8P)
    if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
    varp = transfer([int(NC_NN*BYI4P,I4P),reshape(var,[NC_NN])],varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_I4

  function VTK_VAR_XML_SCAL_1DA_I2(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I2P), intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI2P,I4P)],a2=var,packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_I2

  function VTK_VAR_XML_SCAL_3DA_I2(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I2P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  integer(I2P), intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI2P,I4P)],a2=reshape(var,[NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_I2

  function VTK_VAR_XML_SCAL_1DA_I1(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I1P), intent(IN)::           var(1:)  !> Variable to be saved [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),(' '//str(n=var(n1)),n1=1,NC_NN)
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI1P,I4P)],a2=var,packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_1DA_I1

  function VTK_VAR_XML_SCAL_3DA_I1(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I1P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of cells or nodes.
  character(*), intent(IN)::           varname       !> Variable name.
  integer(I1P), intent(IN)::           var(1:,1:,1:) !> Variable to be saved [1:Nx,1:ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer      !> Buffer string.
  integer(I1P), allocatable::          varp(:)       !> Packed data.
  character(len=:), allocatable::      var64         !> Variable encoded in base64.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       nx,ny,nz      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="1" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    write(vtk(rf)%u,'('//trim(str(.true.,NC_NN+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                      (((' '//str(n=var(nx,ny,nz)),nx=1,size(var,dim=1)),ny=1,size(var,dim=2)),nz=1,size(var,dim=3))
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="1" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(NC_NN*BYI1P,I4P)],a2=reshape(var,[NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_SCAL_3DA_I1

  function VTK_VAR_XML_VECT_1DA_R8(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R8P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  real(R8P),    intent(IN)::           varX(1:) !> X component [1:NC_NN].
  real(R8P),    intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  real(R8P),    intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  real(R8P),    allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    call pack_data(a1=[int(3*NC_NN*BYR8P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_R8

  function VTK_VAR_XML_VECT_3DA_R8(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R8P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  real(R8P),    intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  real(R8P),    intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  real(R8P),    intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  real(R8P),    allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    call pack_data(a1=[int(3*NC_NN*BYR8P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_R8

  function VTK_VAR_XML_VECT_1DA_R4(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R4P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  real(R4P),    intent(IN)::           varX(1:) !> X component [1:NC_NN].
  real(R4P),    intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  real(R4P),    intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  real(R4P),    allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    call pack_data(a1=[int(3*NC_NN*BYR4P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_R4

  function VTK_VAR_XML_VECT_3DA_R4(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R4P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  real(R4P),    intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  real(R4P),    intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  real(R4P),    intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  real(R4P),    allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    call pack_data(a1=[int(3*NC_NN*BYR4P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_R4

  function VTK_VAR_XML_VECT_1DA_I8(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I8P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I8P), intent(IN)::           varX(1:) !> X component [1:NC_NN].
  integer(I8P), intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  integer(I8P), intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I8P), allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(3*NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    call pack_data(a1=[int(3*NC_NN*BYI8P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_I8

  function VTK_VAR_XML_VECT_3DA_I8(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I8P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  integer(I8P), intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  integer(I8P), intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  integer(I8P), intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  integer(I8P), allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(3*NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    call pack_data(a1=[int(3*NC_NN*BYI8P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_I8

  function VTK_VAR_XML_VECT_1DA_I4(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I4P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I4P), intent(IN)::           varX(1:) !> X component [1:NC_NN].
  integer(I4P), intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  integer(I4P), intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I4P), allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  integer(I8P)::                       Nvarp    !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    Nvarp=size(transfer([int(3*NC_NN*BYI4P,I4P),var],varp),kind=I8P)
    if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
    varp = transfer([int(3*NC_NN*BYI4P,I4P),var],varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_I4

  function VTK_VAR_XML_VECT_3DA_I4(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I4P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  integer(I4P), intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  integer(I4P), allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  integer(I8P)::                       Nvarp          !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    Nvarp=size(transfer([int(3*NC_NN*BYI4P,I4P),var],varp),kind=I8P)
    if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
    varp = transfer([int(3*NC_NN*BYI4P,I4P),var],varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_I4

  function VTK_VAR_XML_VECT_1DA_I2(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I2P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I2P), intent(IN)::           varX(1:) !> X component [1:NC_NN].
  integer(I2P), intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  integer(I2P), intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I2P), allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    call pack_data(a1=[int(3*NC_NN*BYI2P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_I2

  function VTK_VAR_XML_VECT_3DA_I2(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I2P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  integer(I2P), intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  integer(I2P), intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  integer(I2P), intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  integer(I2P), allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    call pack_data(a1=[int(3*NC_NN*BYI2P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_I2

  function VTK_VAR_XML_VECT_1DA_I1(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I1P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN    !> Number of cells or nodes.
  character(*), intent(IN)::           varname  !> Variable name.
  integer(I1P), intent(IN)::           varX(1:) !> X component [1:NC_NN].
  integer(I1P), intent(IN)::           varY(1:) !> Y component [1:NC_NN].
  integer(I1P), intent(IN)::           varZ(1:) !> Z component [1:NC_NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer !> Buffer string.
  integer(I1P), allocatable::          var(:)   !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)  !> Packed data.
  character(len=:), allocatable::      var64    !> Variable encoded in base64.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n1=1,NC_NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//str(n=varX(n1))//' '//str(n=varY(n1))//' '//str(n=varZ(n1))
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    vtk(rf)%N_Byte = 3*NC_NN*BYI1P
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    do n1=1,NC_NN
      var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(n1),varY(n1),varZ(n1)]
    enddo
    call pack_data(a1=[int(3*NC_NN*BYI1P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_1DA_I1

  function VTK_VAR_XML_VECT_3DA_I1(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I1P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN          !> Number of cells or nodes.
  character(*), intent(IN)::           varname        !> Variable name.
  integer(I1P), intent(IN)::           varX(1:,1:,1:) !> X component [1:Nx,1:Ny,1:Nz].
  integer(I1P), intent(IN)::           varY(1:,1:,1:) !> Y component [1:Nx,1:Ny,1:Nz].
  integer(I1P), intent(IN)::           varZ(1:,1:,1:) !> Z component [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf             !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer       !> Buffer string.
  integer(I1P), allocatable::          var(:)         !> X, Y, Z component.
  integer(I1P), allocatable::          varp(:)        !> Packed data.
  character(len=:), allocatable::      var64          !> Variable encoded in base64.
  integer(I4P)::                       rf             !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="3" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//&
                                        str(n=varX(nx,ny,nz))//' '//str(n=varY(nx,ny,nz))//' '//str(n=varZ(nx,ny,nz))
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer=repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
             '" NumberOfComponents="3" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    vtk(rf)%N_Byte = 3*NC_NN*BYI1P
    call vtk(rf)%byte_update(N_Byte = 3*NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',3*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)(((varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz),&
                                 nx=1,size(varX,dim=1)),ny=1,size(varX,dim=2)),nz=1,size(varX,dim=3))
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//&
               '" NumberOfComponents="3" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    allocate(var(1:3*NC_NN))
    n1 = 0_I4P
    do nz=1,size(varX,dim=3) ; do ny=1,size(varX,dim=2) ; do nx=1,size(varX,dim=1)
      n1 = n1 + 1_I4P ; var(1+(n1-1)*3:1+(n1-1)*3+2)=[varX(nx,ny,nz),varY(nx,ny,nz),varZ(nx,ny,nz)]
    enddo ; enddo ; enddo
    call pack_data(a1=[int(3*NC_NN*BYI1P,I4P)],a2=var,packed=varp) ; deallocate(var)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_VECT_3DA_I1

  function VTK_VAR_XML_LIST_1DA_R8(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  real(R8P),    intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYR8P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_R8

  function VTK_VAR_XML_LIST_3DA_R8(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (R8P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  real(R8P),    intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYR8P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R8',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYR8P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_R8

  function VTK_VAR_XML_LIST_1DA_R4(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  real(R4P),    intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYR4P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_R4

  function VTK_VAR_XML_LIST_3DA_R4(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (R4P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  real(R4P),    intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYR4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'R4',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Float32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYR4P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_R4

  function VTK_VAR_XML_LIST_1DA_I8(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  integer(I8P), intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(N_COL*NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI8P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_I8

  function VTK_VAR_XML_LIST_3DA_I8(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I8P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  integer(I8P), intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = int(N_COL*NC_NN*BYI8P,I4P))
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I8',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int64" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI8P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_I8

  function VTK_VAR_XML_LIST_1DA_I4(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  integer(I4P), intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  integer(I8P)::                       Nvarp      !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    Nvarp=size(transfer([int(N_COL*NC_NN*BYI4P,I4P),reshape(var,[N_COL*NC_NN])],varp),kind=I8P)
    if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
    varp = transfer([int(N_COL*NC_NN*BYI4P,I4P),reshape(var,[N_COL*NC_NN])],varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_I4

  function VTK_VAR_XML_LIST_3DA_I4(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I4P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  integer(I4P), intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  integer(I8P)::                       Nvarp            !> Dimension of varp, packed data.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI4P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I4',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int32" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    Nvarp=size(transfer([int(N_COL*NC_NN*BYI4P,I4P),reshape(var,[N_COL*NC_NN])],varp),kind=I8P)
    if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
    varp = transfer([int(N_COL*NC_NN*BYI4P,I4P),reshape(var,[N_COL*NC_NN])],varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_I4

  function VTK_VAR_XML_LIST_1DA_I2(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  integer(I2P), intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI2P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_I2

  function VTK_VAR_XML_LIST_3DA_I2(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I2P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  integer(I2P), intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI2P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I2',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int16" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI2P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_I2

  function VTK_VAR_XML_LIST_1DA_I1(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN      !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL      !> Number of columns.
  character(*), intent(IN)::           varname    !> Variable name.
  integer(I1P), intent(IN)::           var(1:,1:) !> Components [1:N_COL,1:NC_NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer   !> Buffer string.
  integer(I1P), allocatable::          varp(:)    !> Packed data.
  character(len=:), allocatable::      var64      !> Variable encoded in base64.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1,n2      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do n2=1,NC_NN
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,n2)),n1=1,N_COL)
    enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI1P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_1DA_I1

  function VTK_VAR_XML_LIST_3DA_I1(NC_NN,N_COL,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of list variable (I1P, 3D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN            !> Number of cells or nodes.
  integer(I4P), intent(IN)::           N_COL            !> Number of columns.
  character(*), intent(IN)::           varname          !> Variable name.
  integer(I1P), intent(IN)::           var(1:,1:,1:,1:) !> Components [1:N_COL,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer         !> Buffer string.
  integer(I1P), allocatable::          varp(:)          !> Packed data.
  character(len=:), allocatable::      var64            !> Variable encoded in base64.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       nx,ny,nz,n1      !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="ascii">'
    write(vtk(rf)%u,'(A)',iostat=E_IO)trim(s_buffer)
    do nz=1,size(var,dim=4) ; do ny=1,size(var,dim=3) ; do nx=1,size(var,dim=2)
      write(vtk(rf)%u,'('//trim(str(.true.,N_COL+1))//'A)',iostat=E_IO)repeat(' ',vtk(rf)%indent),&
                                                                       (' '//str(n=var(n1,nx,ny,nz)),n1=1,N_COL)
    enddo ; enddo ; enddo
    write(vtk(rf)%u,'(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'
  case(raw,bin_app)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="appended" offset="'//trim(str(.true.,vtk(rf)%ioffset))//'"/>'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call vtk(rf)%byte_update(N_Byte = N_COL*NC_NN*BYI1P)
    write(vtk(rf)%ua,iostat=E_IO)vtk(rf)%N_Byte,'I1',N_COL*NC_NN
    write(vtk(rf)%ua,iostat=E_IO)var
  case(binary)
    s_buffer = repeat(' ',vtk(rf)%indent)//'<DataArray type="Int8" Name="'//trim(varname)//'" NumberOfComponents="'// &
               trim(str(.true.,N_COL))//'" format="binary">'
    write(vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    call pack_data(a1=[int(N_COL*NC_NN*BYI1P,I4P)],a2=reshape(var,[N_COL*NC_NN]),packed=varp)
    call b64_encode(n=varp,code=var64) ; deallocate(varp)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent+2)//var64//end_rec ; deallocate(var64)
    write(vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</DataArray>'//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_XML_LIST_3DA_I1

  function VTK_END_XML(cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for finalizing the VTK-XML file.
  !>
  !>### Usage
  !>```fortran
  !> E_IO = VTK_END_XML()
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  use Lib_AtomicFile, only: atomic_close, atomic_size, atomic_took
  implicit none
  integer(I4P), intent(INOUT), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                          E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(2)::                          var_type !> Varable type = R8,R4,I8,I4,I2,I1.
  real(R8P),        allocatable::         v_R8(:)  !> R8 vector for IO in AppendData.
  real(R4P),        allocatable::         v_R4(:)  !> R4 vector for IO in AppendData.
  integer(I8P),     allocatable::         v_I8(:)  !> I8 vector for IO in AppendData.
  integer(I4P),     allocatable::         v_I4(:)  !> I4 vector for IO in AppendData.
  integer(I2P),     allocatable::         v_I2(:)  !> I2 vector for IO in AppendData.
  integer(I1P),     allocatable::         v_I1(:)  !> I1 vector for IO in AppendData.
  integer(I1P),     allocatable::         varp(:)  !> Packed data.
  character(len=:), allocatable::         var64    !> Variable encoded in base64.
  integer(I4P)::                          rf       !> Real file index.
  integer(I8P)::                          Nvarp    !> Dimension of varp, packed data.
  integer(I8P)::                          length   !> Size of the unit, before and after its last record.
  integer(I8P)::                          appended !> Bytes of the AppendedData, as the offsets count them.
  integer(I4P)::                          first    !> First nonzero status of the writes and of the reads of the append file.
#ifdef HUGE
  integer(I8P)::                          N_v      !> Vector dimension.
  integer(I8P)::                          n1       !> Counter.
#else
  integer(I4P)::                          N_v      !> Vector dimension.
  integer(I4P)::                          n1       !> Counter.
#endif
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  first = 0_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</'//trim(vtk(rf)%topology)//'>'
    call keep()
    length = atomic_size(vtk(rf)%u)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'</VTKFile>'
    call keep()
    ! Each array is one record: a unit that lost one takes no other
    E_IO = atomic_took(vtk(rf)%u,length)
    call keep()
  case(raw,bin_app)
    vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit  =vtk(rf)%u, iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</'//trim(vtk(rf)%topology)//'>'//end_rec
    call keep()
    if (vtk(rf)%f==raw) then
      write(unit  =vtk(rf)%u, iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<AppendedData encoding="raw">'//end_rec
      call keep()
    else
      write(unit  =vtk(rf)%u, iostat=E_IO)repeat(' ',vtk(rf)%indent)//'<AppendedData encoding="base64">'//end_rec
      call keep()
    endif
    write(unit  =vtk(rf)%u, iostat=E_IO)'_'
    call keep()
    endfile(unit=vtk(rf)%ua,iostat=E_IO)
    rewind(unit =vtk(rf)%ua,iostat=E_IO)
    ! The arrays read back are counted as they were written: an append file that lost its end (a full disk) has fewer
    appended = vtk(rf)%ioffset
    vtk(rf)%ioffset = 0_I8P
    do
      read(unit=vtk(rf)%ua,iostat=E_IO,end=100)vtk(rf)%N_Byte,var_type,N_v
      call vtk(rf)%byte_update(N_Byte=vtk(rf)%N_Byte)
      select case(var_type)
      case('R8')
        allocate(v_R8(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_R8(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_R8(n1),n1=1,N_v)
          call keep()
        else
          call pack_data(a1=[int(vtk(rf)%N_Byte,I4P)],a2=v_R8,packed=varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_R8)
      case('R4')
        allocate(v_R4(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_R4(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_R4(n1),n1=1,N_v)
          call keep()
        else
          call pack_data(a1=[int(vtk(rf)%N_Byte,I4P)],a2=v_R4,packed=varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_R4)
      case('I8')
        allocate(v_I8(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_I8(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_I8(n1),n1=1,N_v)
          call keep()
        else
          call pack_data(a1=[int(vtk(rf)%N_Byte,I4P)],a2=v_I8,packed=varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_I8)
      case('I4')
        allocate(v_I4(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_I4(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_I4(n1),n1=1,N_v)
          call keep()
        else
          Nvarp=size(transfer([int(vtk(rf)%N_Byte,I4P),v_I4],varp),kind=I8P)
          if (allocated(varp)) deallocate(varp); allocate(varp(1:Nvarp))
          varp = transfer([int(vtk(rf)%N_Byte,I4P),v_I4],varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_I4)
      case('I2')
        allocate(v_I2(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_I2(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_I2(n1),n1=1,N_v)
          call keep()
        else
          call pack_data(a1=[int(vtk(rf)%N_Byte,I4P)],a2=v_I2,packed=varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_I2)
      case('I1')
        allocate(v_I1(1:N_v))
        read(unit =vtk(rf)%ua,iostat=E_IO)(v_I1(n1),n1=1,N_v)
        call keep()
        if (vtk(rf)%f==raw) then
          write(unit=vtk(rf)%u,iostat=E_IO)int(vtk(rf)%N_Byte,I4P),(v_I1(n1),n1=1,N_v)
          call keep()
        else
          call pack_data(a1=[int(vtk(rf)%N_Byte,I4P)],a2=v_I1,packed=varp)
          call b64_encode(n=varp,code=var64) ; deallocate(varp)
          write(unit=vtk(rf)%u,iostat=E_IO)var64
          call keep()
          deallocate(var64)
        endif
        deallocate(v_I1)
      case default
        E_IO = 1
        write (stderr,'(A)')' bad var_type = '//var_type
        write (stderr,'(A)')' N_Byte = '//trim(str(n=vtk(rf)%N_Byte))//' N_v = '//trim(str(n=N_v))
        close(unit=vtk(rf)%ua)
        close(unit=vtk(rf)%u)
        return
      endselect
    enddo
    100 continue
    if (first == 0_I4P .and. vtk(rf)%ioffset /= appended) first = 1_I4P
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
    call keep()
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</AppendedData>'//end_rec
    call keep()
    write(unit=vtk(rf)%u,iostat=E_IO)'</VTKFile>'//end_rec
    call keep()
    close(unit=vtk(rf)%ua,iostat=E_IO)
  case(binary)
    vtk(rf)%indent = vtk(rf)%indent - 2
    write(unit=vtk(rf)%u,iostat=E_IO)repeat(' ',vtk(rf)%indent)//'</'//trim(vtk(rf)%topology)//'>'//end_rec
    call keep()
    write(unit=vtk(rf)%u,iostat=E_IO)'</VTKFile>'//end_rec
    call keep()
  endselect
  ! The status of the function is the first that failed
  E_IO = atomic_close(vtk(rf)%u)
  call keep()
  E_IO = first
  call vtk_update(act='remove',cf=rf,Nvtk=Nvtk,vtk=vtk)
  f = rf
  if (present(cf)) cf = rf
  return
  contains
    subroutine keep()
      if (first == 0_I4P) first = E_IO
    end subroutine keep
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_END_XML

  function VTM_INI_XML(filename) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for initializing a VTM (VTK Multiblocks) XML file that is a wrapper to a set of VTK-XML files.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN):: filename !> File name of output VTM file.
  integer(I4P)::             E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::    s_buffer !> Buffer string.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  if (.not.ir_initialized) call IR_Init
  if (.not.b64_initialized) call b64_init
  if (endian==endianL) then
    s_buffer='<VTKFile type="vtkMultiBlockDataSet" version="1.0" byte_order="LittleEndian">'
  else
    s_buffer='<VTKFile type="vtkMultiBlockDataSet" version="1.0" byte_order="BigEndian">'
  endif
  open(unit=Get_Unit(vtm%u),file=trim(filename),form='FORMATTED',access='SEQUENTIAL',action='WRITE',status='REPLACE',iostat=E_IO)
  if (E_IO /= 0) return
  write(unit=vtm%u,fmt='(A)',iostat=E_IO)'<?xml version="1.0"?>'
  write(unit=vtm%u,fmt='(A)',iostat=E_IO)trim(s_buffer) ; vtm%indent = 2
  write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'<vtkMultiBlockDataSet>' ; vtm%indent = vtm%indent + 2
  vtm%blk = -1
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTM_INI_XML

  function VTM_BLK_XML(block_action,name) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for opening or closing a block level of a VTM file.
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN):: block_action !> Block action: OPEN or CLOSE block.
  character(*), optional, intent(IN):: name         !> Block name.
  integer(I4P)::                       E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  select case(trim(Upper_Case(block_action)))
  case('OPEN')
    vtm%blk = vtm%blk + 1
    if (present(name)) then
      write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//                                     &
                                             '<Block index="'//trim(str(.true.,(vtm%blk(1)+vtm%blk(2))))//&
                                             '" name="'//trim(name)//'">'
    else
      write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//&
                                             '<Block index="'//trim(str(.true.,(vtm%blk(1)+vtm%blk(2))))//'">'
    endif
    vtm%indent = vtm%indent + 2
  case('CLOSE')
    vtm%indent = vtm%indent - 2 ; write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'</Block>'
    vtm%blk(2) = -1
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTM_BLK_XML

  function VTM_WRF_XML_array(nlist,flist) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving the list of VTK-XML wrapped files by the actual block of the mutliblock VTM file.
  !>
  !> @note the list is passed as an array.
  !>
  !>#### Example of usage: 3 files blocks
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist=['file_1.vts','file_2.vts','file_3.vtu'])
  !>```
  !>
  !>#### Example of usage: 3 files blocks with custom name
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist=['file_1.vts','file_2.vts','file_3.vtu'],&
  !>                    nlist=['block-bar','block-foo','block-baz'])
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), optional, intent(IN):: nlist(:) !> List names attributed to wrapped files.
  character(*),           intent(IN):: flist(:) !> List of VTK-XML wrapped files.
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: 0 if IO is done, > 0 if IO is not done.
  integer(I4P)::                       f        !> File counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  if (present(nlist)) then
    if (size(nlist) == size(flist)) then
      do f=1,size(flist)
        write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'<DataSet index="'//trim(str(.true.,f-1))//'" file="'// &
                                               trim(adjustl(flist(f)))//'" name="'//trim(adjustl(nlist(f)))//'"/>'
      enddo
    endif
  else
    do f=1,size(flist)
      write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'<DataSet index="'//trim(str(.true.,f-1))//'" file="'// &
                                             trim(adjustl(flist(f)))//'"/>'
    enddo
  endif
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTM_WRF_XML_array

  function VTM_WRF_XML_string(delimiter,nlist,flist) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving the list of VTK-XML wrapped files by the actual block of the mutliblock VTM file.
  !>
  !> @note the list is passed as a single string. The delimiter of each file can be customized: default value is "&". For supporting
  !> compiler with not varying string support the maximum delimiter length is fixed to 50.
  !>
  !>### Examples of usage
  !>
  !>#### Example: 3 files block with default delimiter
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist='file_1.vts&file_2.vts&file_3.vtu')
  !>```
  !>
  !>#### Example: 3 files block with custom name
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist='file_1.vts&file_2.vts&file_3.vtu',&
  !>                    nlist='foo&bar&baz')
  !>```
  !>
  !>#### Example: 2 files block with custom delimiter (!!)
  !>```fortran
  !> E_IO = VTK_WRF_XML(flist='file_1.vts!!file_2.vts',delimiter='!!')
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), optional, intent(IN):: delimiter !> Delimiter of files into files list string.
  character(*), optional, intent(IN):: nlist     !> List names attributed to wrapped files.
  character(*),           intent(IN):: flist     !> List of VTK-XML wrapped files.
  integer(I4P)::                       E_IO      !> Input/Output inquiring flag: 0 if IO is done, > 0 if IO is not done.
  integer(I4P)::                       f         !> File counter.
  character(50)::                      delimit   !> Delimiter value.
  character(len(flist))::              flistd    !> Dummy files list.
  character(len(flist))::              nlistd    !> Dummy names list.
  character(len(flist))::              dummy(1:2)!> Dummy strings.
  integer(I4P)::                       d_len     !> Delimiter character length.
  integer(I4P)::                       i,n       !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  delimit = '&' ; if (present(delimiter)) delimit = delimiter ; d_len = len_trim(delimit)
  flistd = flist
  if (present(nlist)) nlistd = nlist
  if (len_trim(flistd)<=d_len) return ! no list to save
  ! purging out leading and trailing delimeters
  if (flistd(1:d_len)==trim(delimit)) flistd = flistd(d_len+1:)
  if (flistd(len_trim(flistd)-d_len:)==trim(delimit)) flistd = flistd(1:len_trim(flistd)-d_len-1)
  if (present(nlist)) then
    if (nlistd(1:d_len)==trim(delimit)) nlistd = nlistd(d_len+1:)
    if (nlistd(len_trim(nlistd)-d_len:)==trim(delimit)) nlistd = nlistd(1:len_trim(nlistd)-d_len-1)
  endif
  f = -1
  do while(len_trim(flistd)>0)
    f = f + 1
    i = index(flistd,trim(delimit))
    if (i>0) then
      dummy(1) = trim(adjustl(flistd(1:i-1)))
      flistd = trim(flistd(i+1:))
    elseif (len_trim(flistd)>0) then
      dummy(1) = trim(adjustl(flistd))
      flistd = ''
    else
      exit
    endif
    if (present(nlist)) then
      n = index(nlistd,trim(delimit))
      if (n>0) then
        dummy(2) = trim(adjustl(nlistd(1:n-1)))
        nlistd = trim(nlistd(n+1:))
      else
        dummy(2) = trim(adjustl(nlistd))
        nlistd = ''
      endif
    endif
    if (present(nlist)) then
      write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'<DataSet index="'//trim(str(.true.,f))//'" file="'// &
                                             trim(adjustl(dummy(1)))//'" name="'//trim(adjustl(dummy(2)))//'"/>'
    else
      write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'<DataSet index="'//trim(str(.true.,f))//'" file="'// &
                                             trim(adjustl(dummy(1)))//'"/>'
    endif
  enddo
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTM_WRF_XML_string

  function VTM_END_XML() result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for finalizing the VTM-XML file.
  !---------------------------------------------------------------------------------------------------------------------------------
  use Lib_AtomicFile, only: atomic_close
  implicit none
  integer(I4P):: E_IO !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  vtm%indent = vtm%indent - 2
  write(unit=vtm%u,fmt='(A)',iostat=E_IO)repeat(' ',vtm%indent)//'</vtkMultiBlockDataSet>'
  write(unit=vtm%u,fmt='(A)',iostat=E_IO)'</VTKFile>'
  if (E_IO == 0) then
    E_IO = atomic_close(vtm%u)
  else
    close(unit=vtm%u)
  endif
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTM_END_XML


  function VTK_INI(output_format,filename,title,mesh_topology,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for initializing VTK-legacy file.
  !>
  !> @note This function must be the first to be called.
  !>
  !>### Usage
  !>```fortran
  !> E_IO=VTK_INI('Binary','example.vtk','VTK legacy file','STRUCTURED_GRID')
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::            output_format !> Output format: ASCII or RAW.
  character(*), intent(IN)::            filename      !> Name of file.
  character(*), intent(IN)::            title         !> Title.
  character(*), intent(IN)::            mesh_topology !> Mesh topology.
  integer(I4P), intent(OUT), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                        E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                        rf            !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  if (.not.ir_initialized) call IR_Init
  if (.not.b64_initialized) call b64_init
  call vtk_update(act='add',cf=rf,Nvtk=Nvtk,vtk=vtk)
  f = rf
  if (present(cf)) cf = rf
  vtk(rf)%topology = trim(mesh_topology)
  select case(trim(Upper_Case(output_format)))
  case('ASCII')
    vtk(rf)%f = ascii
    open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),form='FORMATTED',&
         access='SEQUENTIAL',action='WRITE',status='REPLACE',iostat=E_IO)
    ! writing header of file
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'# vtk DataFile Version 3.0'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(title)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)trim(Upper_Case(output_format))
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'DATASET '//trim(vtk(rf)%topology)
  case('RAW')
    vtk(rf)%f = raw
    open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),&
         form='UNFORMATTED',access='STREAM',action='WRITE',status='REPLACE',iostat=E_IO)
    ! writing header of file
    write(unit=vtk(rf)%u,iostat=E_IO)'# vtk DataFile Version 3.0'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)trim(title)//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)trim(Upper_Case(output_format))//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)'DATASET '//trim(vtk(rf)%topology)//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_INI

  function VTK_GEO_STRP_R8(Nx,Ny,Nz,X0,Y0,Z0,Dx,Dy,Dz,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_POINTS topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx   !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny   !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz   !> Number of nodes in z direction.
  real(R8P),    intent(IN)::           X0   !> X coordinate of origin.
  real(R8P),    intent(IN)::           Y0   !> Y coordinate of origin.
  real(R8P),    intent(IN)::           Z0   !> Z coordinate of origin.
  real(R8P),    intent(IN)::           Dx   !> Space step in x direction.
  real(R8P),    intent(IN)::           Dy   !> Space step in y direction.
  real(R8P),    intent(IN)::           Dz   !> Space step in z direction.
  integer(I4P), intent(IN), optional:: cf   !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf   !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'ORIGIN '//trim(str(n=X0))//' '//trim(str(n=Y0))//' '//trim(str(n=Z0))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'SPACING '//trim(str(n=Dx))//' '//trim(str(n=Dy))//' '//trim(str(n=Dz))
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'ORIGIN '//trim(str(n=X0))//' '//trim(str(n=Y0))//' '//trim(str(n=Z0))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'SPACING '//trim(str(n=Dx))//' '//trim(str(n=Dy))//' '//trim(str(n=Dz))//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRP_R8

  function VTK_GEO_STRP_R4(Nx,Ny,Nz,X0,Y0,Z0,Dx,Dy,Dz,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_POINTS topology (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx   !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny   !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz   !> Number of nodes in z direction.
  real(R4P),    intent(IN)::           X0   !> X coordinate of origin.
  real(R4P),    intent(IN)::           Y0   !> Y coordinate of origin.
  real(R4P),    intent(IN)::           Z0   !> Z coordinate of origin.
  real(R4P),    intent(IN)::           Dx   !> Space step in x direction.
  real(R4P),    intent(IN)::           Dy   !> Space step in y direction.
  real(R4P),    intent(IN)::           Dz   !> Space step in z direction.
  integer(I4P), intent(IN), optional:: cf   !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf   !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'ORIGIN '//trim(str(n=X0))//' '//trim(str(n=Y0))//' '//trim(str(n=Z0))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'SPACING '//trim(str(n=Dx))//' '//trim(str(n=Dy))//' '//trim(str(n=Dz))
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'ORIGIN '//trim(str(n=X0))//' '//trim(str(n=Y0))//' '//trim(str(n=Z0))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'SPACING '//trim(str(n=Dx))//' '//trim(str(n=Dy))//' '//trim(str(n=Dz))//end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRP_R4

  function VTK_GEO_STRG_1DA_R8(Nx,Ny,Nz,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R8P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx       !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny       !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz       !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN       !> Number of all nodes.
  real(R8P),    intent(IN)::           X(1:)    !> X coordinates [1:NN].
  real(R8P),    intent(IN)::           Y(1:)    !> Y coordinates [1:NN].
  real(R8P),    intent(IN)::           Z(1:)    !> Z coordinates [1:NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'
    do n1=1,NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=X(n1))//' '//str(n=Y(n1))//' '//str(n=Z(n1))
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'//end_rec
    write(vtk(rf)%u,iostat=E_IO)(X(n1),Y(n1),Z(n1),n1=1,NN)
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_1DA_R8

  function VTK_GEO_STRG_1DAP_R8(Nx,Ny,Nz,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R8P, 1D arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx         !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny         !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz         !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN         !> Number of all nodes.
  real(R8P),    intent(IN)::           XYZ(1:,1:) !> X, Y and Z coordinates [1:3,1:NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'
    do n1=1,NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=XYZ(1,n1))//' '//str(n=XYZ(2,n1))//' '//str(n=XYZ(3,n1))
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'//end_rec
    write(vtk(rf)%u,iostat=E_IO)XYZ
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_1DAP_R8

  function VTK_GEO_STRG_3DA_R8(Nx,Ny,Nz,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R8P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx          !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny          !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz          !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN          !> Number of all nodes.
  real(R8P),    intent(IN)::           X(1:,1:,1:) !> X coordinates [1:Nx,1:Ny,1:Nz].
  real(R8P),    intent(IN)::           Y(1:,1:,1:) !> Y coordinates [1:Nx,1:Ny,1:Nz].
  real(R8P),    intent(IN)::           Z(1:,1:,1:) !> Z coordinates [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf          !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO        !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf          !> Real file index.
  integer(I4P)::                       n1,n2,n3    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'
    do n3=1,Nz
      do n2=1,Ny
        do n1=1,Nx
          write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=X(n1,n2,n3))//' '//str(n=Y(n1,n2,n3))//' '//str(n=Z(n1,n2,n3))
        enddo
      enddo
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'//end_rec
    write(vtk(rf)%u,iostat=E_IO)(((X(n1,n2,n3),Y(n1,n2,n3),Z(n1,n2,n3),n1=1,Nx),n2=1,Ny),n3=1,Nz)
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_3DA_R8

  function VTK_GEO_STRG_3DAP_R8(Nx,Ny,Nz,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R8P, 3D arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx               !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny               !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz               !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN               !> Number of all nodes.
  real(R8P),    intent(IN)::           XYZ(1:,1:,1:,1:) !> X, Y and Z coordinates [1:3,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       n1,n2,n3         !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'
    do n3=1,Nz
      do n2=1,Ny
        do n1=1,Nx
         write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=XYZ(1,n1,n2,n3))//' '//str(n=XYZ(2,n1,n2,n3))//' '//str(n=XYZ(3,n1,n2,n3))
        enddo
      enddo
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' double'//end_rec
    write(vtk(rf)%u,iostat=E_IO)XYZ
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_3DAP_R8

  function VTK_GEO_STRG_1DA_R4(Nx,Ny,Nz,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R4P, 1D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx       !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny       !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz       !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN       !> Number of all nodes.
  real(R4P),    intent(IN)::           X(1:)    !> X coordinates [1:NN].
  real(R4P),    intent(IN)::           Y(1:)    !> Y coordinates [1:NN].
  real(R4P),    intent(IN)::           Z(1:)    !> Z coordinates [1:NN].
  integer(I4P), intent(IN), optional:: cf       !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf       !> Real file index.
  integer(I4P)::                       n1       !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'
    do n1=1,NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=X(n1))//' '//str(n=Y(n1))//' '//str(n=Z(n1))
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'//end_rec
    write(vtk(rf)%u,iostat=E_IO)(X(n1),Y(n1),Z(n1),n1=1,NN)
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_1DA_R4

  function VTK_GEO_STRG_1DAP_R4(Nx,Ny,Nz,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R4P, 1D arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx         !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny         !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz         !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN         !> Number of all nodes.
  real(R4P),    intent(IN)::           XYZ(1:,1:) !> X, Y and Z coordinates [1:3,1:NN].
  integer(I4P), intent(IN), optional:: cf         !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO       !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf         !> Real file index.
  integer(I4P)::                       n1         !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'
    do n1=1,NN
      write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=XYZ(1,n1))//' '//str(n=XYZ(2,n1))//' '//str(n=XYZ(3,n1))
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'//end_rec
    write(vtk(rf)%u,iostat=E_IO)XYZ
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_1DAP_R4

  function VTK_GEO_STRG_3DA_R4(Nx,Ny,Nz,NN,X,Y,Z,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R4P, 3D arrays).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx          !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny          !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz          !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN          !> Number of all nodes.
  real(R4P),    intent(IN)::           X(1:,1:,1:) !> X coordinates [1:Nx,1:Ny,1:Nz].
  real(R4P),    intent(IN)::           Y(1:,1:,1:) !> Y coordinates [1:Nx,1:Ny,1:Nz].
  real(R4P),    intent(IN)::           Z(1:,1:,1:) !> Z coordinates [1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf          !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO        !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf          !> Real file index.
  integer(I4P)::                       n1,n2,n3    !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'
    do n3=1,Nz
      do n2=1,Ny
        do n1=1,Nx
          write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=X(n1,n2,n3))//' '//str(n=Y(n1,n2,n3))//' '//str(n=Z(n1,n2,n3))
        enddo
      enddo
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'//end_rec
    write(vtk(rf)%u,iostat=E_IO)(((X(n1,n2,n3),Y(n1,n2,n3),Z(n1,n2,n3),n1=1,Nx),n2=1,Ny),n3=1,Nz)
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_3DA_R4

  function VTK_GEO_STRG_3DAP_R4(Nx,Ny,Nz,NN,XYZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving mesh with STRUCTURED_GRID topology (R4P, 3D arrays, packed API).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           Nx               !> Number of nodes in x direction.
  integer(I4P), intent(IN)::           Ny               !> Number of nodes in y direction.
  integer(I4P), intent(IN)::           Nz               !> Number of nodes in z direction.
  integer(I4P), intent(IN)::           NN               !> Number of all nodes.
  real(R4P),    intent(IN)::           XYZ(1:,1:,1:,1:) !> X, Y and Z coordinates [1:3,1:Nx,1:Ny,1:Nz].
  integer(I4P), intent(IN), optional:: cf               !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO             !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf               !> Real file index.
  integer(I4P)::                       n1,n2,n3         !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(vtk(rf)%u,'(A)',iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))
    write(vtk(rf)%u,'(A)',iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'
    do n3=1,Nz
      do n2=1,Ny
        do n1=1,Nx
         write(vtk(rf)%u,'(A)',iostat=E_IO)str(n=XYZ(1,n1,n2,n3))//' '//str(n=XYZ(2,n1,n2,n3))//' '//str(n=XYZ(3,n1,n2,n3))
        enddo
      enddo
    enddo
  case(raw)
    write(vtk(rf)%u,iostat=E_IO)'DIMENSIONS '//trim(str(.true.,Nx))//' '//trim(str(.true.,Ny))//' '//trim(str(.true.,Nz))//end_rec
    write(vtk(rf)%u,iostat=E_IO)'POINTS '//trim(str(.true.,NN))//' float'//end_rec
    write(vtk(rf)%u,iostat=E_IO)XYZ
    write(vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_GEO_STRG_3DAP_R4


  function VTK_DAT(NC_NN,var_location,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for initializing/finalizing the saving of data associated to the mesh.
  !>
  !> Function that **must** be called before saving the data related to geometric mesh, this function initializes the
  !> saving of data variables indicating the *type* (node or cell centered) of variables that will be saved.
  !> @note A single file can contain both cell and node centered variables. In this case the VTK_DAT function must be
  !> called two times, before saving cell-centered variables and before saving node-centered variables.
  !>
  !>### Examples of usage
  !>
  !>#### Saving node data
  !>```fortran
  !> E_IO=VTK_DAT_XML(50,'node')
  !>```
  !>
  !>#### Saving cell data
  !>```fortran
  !> E_IO=VTK_DAT_XML(50,'cell')
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN        !> Number of cells or nodes of field.
  character(*), intent(IN)::           var_location !> Location of saving variables: cell for cell-centered, node for node-centered.
  integer(I4P), intent(IN), optional:: cf           !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer     !> Buffer string.
  integer(I4P)::                       rf           !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    select case(trim(Upper_Case(var_location)))
    case('CELL')
      write(unit=vtk(rf)%u,fmt='(A,'//FI4P//')',iostat=E_IO)'CELL_DATA ',NC_NN
    case('NODE')
      write(unit=vtk(rf)%u,fmt='(A,'//FI4P//')',iostat=E_IO)'POINT_DATA ',NC_NN
    endselect
  case(raw)
    select case(trim(Upper_Case(var_location)))
    case('CELL')
      write(s_buffer,fmt='(A,'//FI4P//')',iostat=E_IO)'CELL_DATA ',NC_NN
      write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    case('NODE')
      write(s_buffer,fmt='(A,'//FI4P//')',iostat=E_IO)'POINT_DATA ',NC_NN
      write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    endselect
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_DAT

  function VTK_VAR_SCAL_R8(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN        !> Number of nodes or cells.
  character(*), intent(IN)::           varname      !> Variable name.
  real(R8P),    intent(IN)::           var(1:NC_NN) !> Variable to be saved.
  integer(I4P), intent(IN), optional:: cf           !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf           !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'SCALARS '//trim(varname)//' double 1'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'LOOKUP_TABLE default'
    write(unit=vtk(rf)%u,fmt=FR8P, iostat=E_IO)var
  case(raw)
    write(unit=vtk(rf)%u,iostat=E_IO)'SCALARS '//trim(varname)//' double 1'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)'LOOKUP_TABLE default'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)var
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_SCAL_R8

  function VTK_VAR_SCAL_R4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN        !> Number of nodes or cells.
  character(*), intent(IN)::           varname      !> Variable name.
  real(R4P),    intent(IN)::           var(1:NC_NN) !> Variable to be saved.
  integer(I4P), intent(IN), optional:: cf           !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf           !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'SCALARS '//trim(varname)//' float 1'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'LOOKUP_TABLE default'
    write(unit=vtk(rf)%u,fmt=FR4P, iostat=E_IO)var
  case(raw)
    write(unit=vtk(rf)%u,iostat=E_IO)'SCALARS '//trim(varname)//' float 1'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)'LOOKUP_TABLE default'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)var
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_SCAL_R4

  function VTK_VAR_SCAL_I4(NC_NN,varname,var,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of scalar variable (I4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN        !> Number of nodes or cells.
  character(*), intent(IN)::           varname      !> Variable name.
  integer(I4P), intent(IN)::           var(1:NC_NN) !> Variable to be saved.
  integer(I4P), intent(IN), optional:: cf           !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf           !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'SCALARS '//trim(varname)//' int 1'
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'LOOKUP_TABLE default'
    write(unit=vtk(rf)%u,fmt=FI4P, iostat=E_IO)var
  case(raw)
    write(unit=vtk(rf)%u,iostat=E_IO)'SCALARS '//trim(varname)//' int 1'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)'LOOKUP_TABLE default'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)var
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_SCAL_I4

  function VTK_VAR_VECT_R8(vec_type,NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::           vec_type      !> Vector type: vect = generic vector , norm = normal vector.
  integer(I4P), intent(IN)::           NC_NN         !> Number of nodes or cells.
  character(*), intent(IN)::           varname       !> Variable name.
  real(R8P),    intent(IN)::           varX(1:NC_NN) !> X component of vector.
  real(R8P),    intent(IN)::           varY(1:NC_NN) !> Y component of vector.
  real(R8P),    intent(IN)::           varZ(1:NC_NN) !> Z component of vector.
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       n1            !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    select case(Upper_Case(trim(vec_type)))
    case('VECT')
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'VECTORS '//trim(varname)//' double'
    case('NORM')
      write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'NORMALS '//trim(varname)//' double'
    endselect
    write(unit=vtk(rf)%u,fmt='(3'//FR8P//')',iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(raw)
    select case(Upper_Case(trim(vec_type)))
    case('VECT')
      write(unit=vtk(rf)%u,iostat=E_IO)'VECTORS '//trim(varname)//' double'//end_rec
    case('NORM')
      write(unit=vtk(rf)%u,iostat=E_IO)'NORMALS '//trim(varname)//' double'//end_rec
    endselect
    write(unit=vtk(rf)%u,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_VECT_R8

  function VTK_VAR_VECT_R4(vec_type,NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*), intent(IN)::           vec_type      !> Vector type: vect = generic vector , norm = normal vector.
  integer(I4P), intent(IN)::           NC_NN         !> Number of nodes or cells.
  character(*), intent(IN)::           varname       !> Variable name.
  real(R4P),    intent(IN)::           varX(1:NC_NN) !> X component of vector.
  real(R4P),    intent(IN)::           varY(1:NC_NN) !> Y component of vector.
  real(R4P),    intent(IN)::           varZ(1:NC_NN) !> Z component of vector.
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       n1            !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    select case(Upper_Case(trim(vec_type)))
    case('vect')
      write(unit=vtk(rf)%u,fmt='(A)',          iostat=E_IO)'VECTORS '//trim(varname)//' float'
    case('norm')
      write(unit=vtk(rf)%u,fmt='(A)',          iostat=E_IO)'NORMALS '//trim(varname)//' float'
    endselect
    write(unit=vtk(rf)%u,fmt='(3'//FR4P//')',iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(raw)
    select case(Upper_Case(trim(vec_type)))
    case('vect')
      write(unit=vtk(rf)%u,iostat=E_IO)'VECTORS '//trim(varname)//' float'//end_rec
    case('norm')
      write(unit=vtk(rf)%u,iostat=E_IO)'NORMALS '//trim(varname)//' float'//end_rec
    endselect
    write(unit=vtk(rf)%u,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_VECT_R4

  function VTK_VAR_VECT_I4(NC_NN,varname,varX,varY,varZ,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving field of vectorial variable (I4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN         !> Number of nodes or cells.
  character(*), intent(IN)::           varname       !> Variable name.
  integer(I4P), intent(IN)::           varX(1:NC_NN) !> X component of vector.
  integer(I4P), intent(IN)::           varY(1:NC_NN) !> Y component of vector.
  integer(I4P), intent(IN)::           varZ(1:NC_NN) !> Z component of vector.
  integer(I4P), intent(IN), optional:: cf            !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO          !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                       rf            !> Real file index.
  integer(I4P)::                       n1            !> Counter.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A)',iostat=E_IO)'VECTORS '//trim(varname)//' int'
    write(unit=vtk(rf)%u,fmt='(3'//FI4P//')',iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
  case(raw)
    write(unit=vtk(rf)%u,iostat=E_IO)'VECTORS '//trim(varname)//' int'//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)(varX(n1),varY(n1),varZ(n1),n1=1,NC_NN)
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_VECT_I4

  function VTK_VAR_TEXT_R8(NC_NN,dimm,varname,textCoo,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving texture variable (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN                   !> Number of nodes or cells.
  integer(I4P), intent(IN)::           dimm                    !> Texture dimensions.
  character(*), intent(IN)::           varname                 !> Variable name.
  real(R8P),    intent(IN)::           textCoo(1:NC_NN,1:dimm) !> Texture.
  integer(I4P), intent(IN), optional:: cf                      !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO              !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer                !> Buffer string.
  integer(I4P)::                       rf                      !> Real file index.
  integer(I4P)::                       n1,n2                   !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A,1X,'//FI4P//',1X,A)',iostat=E_IO)'TEXTURE_COORDINATES '//trim(varname),dimm,' double'
    write(s_buffer,fmt='(I1)',iostat=E_IO)dimm
    s_buffer='('//trim(s_buffer)//FR4P//')'
    write(unit=vtk(rf)%u,fmt=trim(s_buffer),iostat=E_IO)((textCoo(n1,n2),n2=1,dimm),n1=1,NC_NN)
  case(raw)
    write(s_buffer,fmt='(A,1X,'//FI4P//',1X,A)',iostat=E_IO)'TEXTURE_COORDINATES '//trim(varname),dimm,' double'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)((textCoo(n1,n2),n2=1,dimm),n1=1,NC_NN)
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_TEXT_R8

  function VTK_VAR_TEXT_R4(NC_NN,dimm,varname,textCoo,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for saving texture variable (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(IN)::           NC_NN                   !> Number of nodes or cells.
  integer(I4P), intent(IN)::           dimm                    !> Texture dimensions.
  character(*), intent(IN)::           varname                 !> Variable name.
  real(R4P),    intent(IN)::           textCoo(1:NC_NN,1:dimm) !> Texture.
  integer(I4P), intent(IN), optional:: cf                      !> Current file index (for concurrent files IO).
  integer(I4P)::                       E_IO              !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=maxlen)::              s_buffer                !> Buffer string.
  integer(I4P)::                       rf                      !> Real file index.
  integer(I4P)::                       n1,n2                   !> Counters.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    write(unit=vtk(rf)%u,fmt='(A,1X,'//FI4P//',1X,A)',iostat=E_IO)'TEXTURE_COORDINATES '//trim(varname),dimm,' float'
    write(s_buffer,fmt='(I1)',iostat=E_IO)dimm
    s_buffer='('//trim(s_buffer)//FR4P//')'
    write(unit=vtk(rf)%u,fmt=trim(s_buffer),iostat=E_IO)((textCoo(n1,n2),n2=1,dimm),n1=1,NC_NN)
  case(raw)
    write(s_buffer,fmt='(A,1X,'//FI4P//',1X,A)',iostat=E_IO)'TEXTURE_COORDINATES '//trim(varname),dimm,' float'
    write(unit=vtk(rf)%u,iostat=E_IO)trim(s_buffer)//end_rec
    write(unit=vtk(rf)%u,iostat=E_IO)((textCoo(n1,n2),n2=1,dimm),n1=1,NC_NN)
    write(unit=vtk(rf)%u,iostat=E_IO)end_rec
  endselect
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_VAR_TEXT_R4

  function VTK_END(cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for finalizing the VTK-XML file.
  !>
  !>### Usage
  !>```fortran
  !> E_IO = VTK_END()
  !>```
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  integer(I4P), intent(INOUT), optional:: cf   !> Current file index (for concurrent files IO).
  integer(I4P)::                          E_IO !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  integer(I4P)::                          rf   !> Real file index.
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  close(unit=vtk(rf)%u,iostat=E_IO)
  call vtk_update(act='remove',cf=rf,Nvtk=Nvtk,vtk=vtk)
  f = rf
  if (present(cf)) cf = rf
  return
  !---------------------------------------------------------------------------------------------------------------------------------
  endfunction VTK_END

  !---------------------------------------------------------------------------------------------------------------------------------
  ! PUBLIC FUNTIONS TO IMPORT VTK FILES
  !---------------------------------------------------------------------------------------------------------------------------------

  function VTK_INI_XML_READ(input_format,filename,mesh_topology,npieces,nx1,nx2,ny1,ny2,nz1,nz2,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Procedure for initializing VTK-XML file when reading.
  !>
  !> Supported input formats are (the passed specifier value is case insensitive):
  !>- ASCII: data are saved in ASCII format; (Not implemented!)
  !>- BINARY: data are saved in base64 encoded format; (Not tested!)
  !>- RAW: data are saved in raw-binary format in the appended tag of the XML file; (Not implemented!)
  !>- BINARY-APPENDED: data are saved in base64 encoded format in the appended tag of the XML file. (Not implemented!)
  !> Supported topologies are:
  !>- RectilinearGrid; (Not tested!)
  !>- StructuredGrid; (Not tested!)
  !>### Example of usage
  !>```fortran
  !> integer(I4P):: nx1,nx2,ny1,ny2,nz1,nz2
  !> ...
  !> E_IO = VTK_INI_XML_READ('BINARY','XML_RECT_BINARY.vtr','RectilinearGrid',nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2,cf=rf)
  !> ...
  !>```
  !> Note that the file extension is necessary in the file name. The XML standard has different extensions for each
  !> different topologies (e.g. *vtr* for rectilinear topology). See the VTK-standard file for more information.
  !---------------------------------------------------------------------------------------------------------------------------------
  character(*), intent(IN)            :: input_format   !> input format: ASCII,  BINARY or RAW
  character(*), intent(IN)            :: filename       !> file name
  character(*), intent(IN)            :: mesh_topology  !> mesh topology
  integer(I4P), intent(OUT), optional :: npieces        !> Number of pieces stored in the file
  integer(I4P), intent(OUT), optional :: nx1            !> Initial node of x axis.
  integer(I4P), intent(OUT), optional :: nx2            !> Final node of x axis.
  integer(I4P), intent(OUT), optional :: ny1            !> Initial node of y axis.
  integer(I4P), intent(OUT), optional :: ny2            !> Final node of y axis.
  integer(I4P), intent(OUT), optional :: nz1            !> Initial node of z axis.
  integer(I4P), intent(OUT), optional :: nz2            !> Final node of z axis.
  integer(I4P), intent(OUT), optional :: cf             !> Current file index (for concurrent files IO).
  integer(I4P)                        :: rf             !> Real file index.
  integer(I4P)                        :: np             !> Real number of pieces.
  character(len=:),allocatable        :: s_buffer       !> Buffer string.
  integer(I4P)                        :: E_IO           !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  character                           :: c1, c2
  character(len=:),allocatable        :: aux
  integer(I4P), dimension(6)          :: rn             !> Real node ranges in WholeExtent [nx1,nx2,ny1,ny2,nz1,nz2]
  logical                             :: fexist
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  if (.not.ir_initialized) call IR_Init
  if (.not.b64_initialized) call b64_init
  call vtk_update(act='add',cf=rf,Nvtk=Nvtk,vtk=vtk)
  f = rf
  if (present(cf)) cf = rf
  vtk(rf)%topology = trim(mesh_topology)

  inquire( file=trim(filename), exist=fexist ); if(.not. fexist) return

  select case(trim(Upper_Case(input_format)))
  case('ASCII')
    vtk(rf)%f = ascii

    select case(trim(vtk(rf)%topology))
      case('RectilinearGrid', 'StructuredGrid')

        open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),status='old', &
             form='UNFORMATTED',access='STREAM',action='READ', &
             iostat=E_IO, position='REWIND')

        select case(trim(vtk(rf)%topology))
          case('RectilinearGrid', 'StructuredGrid')
            ! Get WholeExtent
            E_IO = move(inside='VTKFile', to_find=trim(vtk(rf)%topology), cf=rf,buffer=s_buffer)
            call get_char(buffer=s_buffer, attrib='WholeExtent', val=aux, E_IO=E_IO)
            if(E_IO == 0) then
              read(aux,*,iostat=E_IO) rn
              if (E_IO == 0) then
                if(present(nx1)) nx1 = rn(1); if(present(nx2)) nx2 = rn(2)
                if(present(ny1)) ny1 = rn(3); if(present(ny2)) ny2 = rn(4)
                if(present(nz1)) nz1 = rn(5); if(present(nz2)) nz2 = rn(6)
              endif
            endif
            ! A WholeExtent that is not there, or cannot be read as six integers, leaves the extents unknown: the read
            ! is refused
            if (E_IO /= 0) return
        end select

        ! count the pieces
        rewind(unit=vtk(rf)%u, iostat=E_IO)
        np = 0
        do
          E_IO = read_record(s_buffer, cf=rf); if(E_IO /= 0) exit
          s_buffer = trim(adjustl(Upper_Case(s_buffer)))
          if (index(s_buffer, '</'//trim(Upper_Case(vtk(rf)%topology))) > 0) exit !end of ASCII header section found
          if (index(s_buffer, '<PIECE') > 0) np = np + 1
        enddo

    end select

  case('BINARY')
    vtk(rf)%f = binary
    select case(trim(vtk(rf)%topology))
      case('RectilinearGrid', 'StructuredGrid')

        open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),status='old', &
             form='UNFORMATTED',access='STREAM',action='READ', &
             iostat=E_IO, position='REWIND')

        select case(trim(vtk(rf)%topology))
          case('RectilinearGrid', 'StructuredGrid')
            ! Get WholeExtent
            E_IO = move(inside='VTKFile', to_find=trim(vtk(rf)%topology), cf=rf,buffer=s_buffer)
            call get_char(buffer=s_buffer, attrib='WholeExtent', val=aux, E_IO=E_IO)
            if(E_IO == 0) then
              read(aux,*,iostat=E_IO) rn
              if (E_IO == 0) then
                if(present(nx1)) nx1 = rn(1); if(present(nx2)) nx2 = rn(2)
                if(present(ny1)) ny1 = rn(3); if(present(ny2)) ny2 = rn(4)
                if(present(nz1)) nz1 = rn(5); if(present(nz2)) nz2 = rn(6)
              endif
            endif
            ! A WholeExtent that is not there, or cannot be read as six integers, leaves the extents unknown: the read
            ! is refused
            if (E_IO /= 0) return
        end select

        ! count the pieces
        rewind(unit=vtk(rf)%u, iostat=E_IO)
        np = 0
        do
          E_IO = read_record(s_buffer, cf=rf); if(E_IO /= 0) exit
          s_buffer = trim(adjustl(Upper_Case(s_buffer)))
          if (index(s_buffer, '</'//trim(Upper_Case(vtk(rf)%topology))) > 0) exit !end of ASCII header section found
          if (index(s_buffer, '<PIECE') > 0) np = np + 1
        enddo

    end select

  case('RAW')
    vtk(rf)%f = raw
    select case(trim(vtk(rf)%topology))
      case('RectilinearGrid', 'StructuredGrid')

        open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),status='old', &
             form='UNFORMATTED',access='STREAM',action='READ', &
             iostat=E_IO, position='REWIND')

        E_IO = move(inside='VTKFile', cf=rf, buffer=s_buffer)
        call get_char(buffer=s_buffer, attrib='byte_order', val=aux, E_IO=E_IO)
        ! A byte order that is not there, or cannot be read, leaves the order of the raw data unknown: the read is refused
        if (E_IO /= 0) return

        ! Check the file endianness: the whole value is LittleEndian or BigEndian (move gives the tag in upper case, so the
        ! case of its letters is not looked at); a value that only holds one of the two, as NotLittleEndian, is another one
        if (trim(aux) == 'LITTLEENDIAN') then
          close(unit=vtk(rf)%u, iostat=E_IO)
          open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),status='old', &
               form='UNFORMATTED',access='STREAM',action='READ', &
               convert='LITTLE_ENDIAN', iostat=E_IO, position='REWIND')
        elseif (trim(aux) == 'BIGENDIAN') then
          close(unit=vtk(rf)%u, iostat=E_IO)
          open(unit=Get_Unit(vtk(rf)%u),file=trim(filename),status='old', &
               form='UNFORMATTED',access='STREAM',action='READ', &
               convert='BIG_ENDIAN', iostat=E_IO, position='REWIND')
        else
          ! Another byte order leaves the order of the raw data unknown too: the read is refused
          E_IO = -1_I4P
          return
        endif

        select case(trim(vtk(rf)%topology))
          case('RectilinearGrid', 'StructuredGrid')
            ! Get WholeExtent
            E_IO = move(inside='VTKFile', to_find=trim(vtk(rf)%topology), cf=rf,buffer=s_buffer)
            call get_char(buffer=s_buffer, attrib='WholeExtent', val=aux, E_IO=E_IO)
            if(E_IO == 0) then
              read(aux,*,iostat=E_IO) rn
              if (E_IO == 0) then
                if(present(nx1)) nx1 = rn(1); if(present(nx2)) nx2 = rn(2)
                if(present(ny1)) ny1 = rn(3); if(present(ny2)) ny2 = rn(4)
                if(present(nz1)) nz1 = rn(5); if(present(nz2)) nz2 = rn(6)
              endif
            endif
            ! A WholeExtent that is not there, or cannot be read as six integers, leaves the extents unknown: the read
            ! is refused
            if (E_IO /= 0) return
        end select

        ! count the pieces
        rewind(unit=vtk(rf)%u, iostat=E_IO)
        np = 0
        do
          E_IO = read_record(s_buffer, cf=rf); if(E_IO /= 0) exit
          s_buffer = trim(adjustl(Upper_Case(s_buffer)))
          if (index(s_buffer, '</'//trim(Upper_Case(vtk(rf)%topology))) > 0) exit !end of ASCII header section found
          if (index(s_buffer, '<PIECE') > 0) np = np + 1
        enddo

      ! calculate the offset to reach the appended data
        rewind(unit=vtk(rf)%u, iostat=E_IO)
        read(unit=vtk(rf)%u,iostat=E_IO) c1
        do 
          read(unit=vtk(rf)%u,iostat=E_IO) c2; if(E_IO /= 0) exit
          if (iachar(c1)==10 .and. c2 =='_') exit
          c1 = c2
        enddo
        inquire(unit=vtk(rf)%u, pos=vtk(rf)%ioffset)

    end select
  end select
  if(present(npieces)) npieces = np
  end function VTK_INI_XML_READ


  function VTK_GEO_XML_STRG_1DA_R4_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R4P), allocatable, intent(OUT) :: X(:)     !> x coordinates
  real(R4P), allocatable, intent(OUT) :: Y(:)     !> y coordinates
  real(R4P), allocatable, intent(OUT) :: Z(:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO) 
            read(data, fmt=*, iostat=E_IO) (X(i), Y(i), Z(i), i=1,NN) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO)
            do i=1,NN; X(i)=XYZp(i*3-2); Y(i)=XYZp(i*3-1); Z(i)=XYZp(i*3); enddo
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, (X(i), Y(i), Z(i), i=1,NN) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_1DA_R4_READ


  function VTK_GEO_XML_STRG_1DA_R8_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R8P), allocatable, intent(OUT) :: X(:)     !> x coordinates
  real(R8P), allocatable, intent(OUT) :: Y(:)     !> y coordinates
  real(R8P), allocatable, intent(OUT) :: Z(:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          ! No Points array: no format or type to check, and no points to read
          if (.not.allocated(fmt)) fmt = ''
          if (.not.allocated(type)) type = ''
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO) 
            read(data, fmt=*, iostat=E_IO) (X(i), Y(i), Z(i), i=1,NN) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          ! No Points array: no format or type to check, and no points to read
          if (.not.allocated(fmt)) fmt = ''
          if (.not.allocated(type)) type = ''
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO)
            do i=1,NN; X(i)=XYZp(i*3-2); Y(i)=XYZp(i*3-1); Z(i)=XYZp(i*3); enddo
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          ! No Points array: no format or type to check, and no points to read
          if (.not.allocated(fmt)) fmt = ''
          if (.not.allocated(type)) type = ''
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(NN), Y(NN), Z(NN), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, (X(i), Y(i), Z(i), i=1,NN) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_1DA_R8_READ


  function VTK_GEO_XML_STRG_1DAP_R4_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R4P), allocatable, intent(OUT) :: XYZ(:,:) !> x coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,NN), stat=E_IO)  
            read(data, fmt=*, iostat=E_IO) ((XYZ(i,j),i=1,3),j=1,NN) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(XYZ(3,NN), stat=E_IO)
            XYZ = reshape(XYZp,(/3,NN/))
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,NN), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, ((XYZ(i,j),i=1,3),j=1,NN) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_1DAP_R4_READ


  function VTK_GEO_XML_STRG_1DAP_R8_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R8P), allocatable, intent(OUT) :: XYZ(:,:)     !> x coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,NN), stat=E_IO)  
            read(data, fmt=*, iostat=E_IO) ((XYZ(i,j),i=1,3),j=1,NN) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(XYZ(3,NN), stat=E_IO)
            XYZ = reshape(XYZp,(/3,NN/))
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,NN), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, ((XYZ(i,j),i=1,3),j=1,NN) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_1DAP_R8_READ


  function VTK_GEO_XML_STRG_3DA_R4_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R4P), allocatable, intent(OUT) :: X(:,:,:)     !> x coordinates
  real(R4P), allocatable, intent(OUT) :: Y(:,:,:)     !> y coordinates
  real(R4P), allocatable, intent(OUT) :: Z(:,:,:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, k, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(data, fmt=*, iostat=E_IO) (((X(i,j,k),Y(i,j,k),Z(i,j,k),i=nx1,nx2),j=ny1,ny2),k=nz1,nz2) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              X(i,j,k)=XYZp(s); s=s+1; Y(i,j,k)=XYZp(s); s=s+1; Z(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, &
                (((X(i,j,k),Y(i,j,k),Z(i,j,k),i=nx1,nx2),j=ny1,ny2),k=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_GEO_XML_STRG_3DA_R8_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R8P), allocatable, intent(OUT) :: X(:,:,:)     !> x coordinates
  real(R8P), allocatable, intent(OUT) :: Y(:,:,:)     !> y coordinates
  real(R8P), allocatable, intent(OUT) :: Z(:,:,:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, k, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(data, fmt=*, iostat=E_IO) (((X(i,j,k),Y(i,j,k),Z(i,j,k),i=nx1,nx2),j=ny1,ny2),k=nz1,nz2) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              X(i,j,k)=XYZp(s); s=s+1; Y(i,j,k)=XYZp(s); s=s+1; Z(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2,ny1:ny2,nz1:nz2), Y(nx1:nx2,ny1:ny2,nz1:nz2), Z(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, &
                (((X(i,j,k),Y(i,j,k),Z(i,j,k),i=nx1,nx2),j=ny1,ny2),k=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_3DA_R8_READ

  function VTK_GEO_XML_STRG_3DAP_R4_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R4P), allocatable, intent(OUT) :: XYZ(:,:,:,:)     !> x coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, k, l, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)      
            read(data, fmt=*, iostat=E_IO) ((((XYZ(i,j,k,l),i=1,3),j=nx1,nx2),k=ny1,ny2),l=nz1,nz2) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)      
            XYZ(1:3,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/3,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, &
                ((((XYZ(i,j,k,l),i=1,3),j=nx1,nx2),k=ny1,ny2),l=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_3DAP_R4_READ


  function VTK_GEO_XML_STRG_3DAP_R8_READ(nx1,nx2,ny1,ny2,nz1,nz2,NN,XYZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b StructuredGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  integer(I4P),           intent(OUT) :: NN       !> Number of nodes
  real(R8P), allocatable, intent(OUT) :: XYZ(:,:,:,:)     !> x coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, i, j, k, l, offs, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)      
            read(data, fmt=*, iostat=E_IO) ((((XYZ(i,j,k,l),i=1,3),j=nx1,nx2),k=ny1,ny2),l=nz1,nz2) !get ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif


    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)      
            XYZ(1:3,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/3,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
            if(allocated(XYZp)) deallocate(XYZp)
          endif
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='StructuredGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          NN = (nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)
          E_IO = search(from=pos, inside='Points', to_find='DataArray', with_attribute='Name', of_value='Points', buffer=s_buffer)
          if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offs, E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type,  E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(XYZ(3,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offs) N_Byte, &
                ((((XYZ(i,j,k,l),i=1,3),j=nx1,nx2),k=ny1,ny2),l=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_STRG_3DAP_R8_READ


  function VTK_GEO_XML_RECT_R4_READ(nx1,nx2,ny1,ny2,nz1,nz2,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b RectilinearGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  real(R4P), allocatable, intent(OUT) :: X(:)     !> x coordinates
  real(R4P), allocatable, intent(OUT) :: Y(:)     !> y coordinates
  real(R4P), allocatable, intent(OUT) :: Z(:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt, fmtX, fmtY, fmtZ
  character(len=:), allocatable       :: type, typeX, typeY, typeZ
  character(len=:), allocatable       :: data
  integer(I4P)                        :: offsX, offsY, offsZ
  integer(I4P)                        :: np, i, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', of_value='X', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (X(i), i=nx1,nx2) !get X ascii array
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Y', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(Y(ny1:ny2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (Y(i), i=ny1,ny2) !get Y ascii array
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Z', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(Z(nz1:nz2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (Z(i), i=nz1,nz2) !get Z ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', of_value='X', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(nx1:nx2), stat=E_IO)
            X(nx1:nx2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Y', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(Y(ny1:ny2), stat=E_IO)
            Y(ny1:ny2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Z', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(Z(nz1:nz2), stat=E_IO)
            Z(nz1:nz2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='X', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsX, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtX,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeX, E_IO=E_IO)
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='Y', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsY, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtY,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeY, E_IO=E_IO)
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='Z', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsZ, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtZ,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeZ, E_IO=E_IO)
        if(E_IO == 0) then 
          if (trim(adjustlt(Upper_Case(fmtX)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(fmtY)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(fmtZ)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(typeX)))/='FLOAT32'  .or. &
              trim(adjustlt(Upper_Case(typeY)))/='FLOAT32'  .or. &
              trim(adjustlt(Upper_Case(typeZ)))/='FLOAT32') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2), Y(ny1:ny2), Z(nz1:nz2), stat=E_IO)
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsX) N_Byte, (X(i), i=nx1,nx2) !get appended array
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsY) N_Byte, (Y(i), i=ny1,ny2) !get appended array
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsZ) N_Byte, (Z(i), i=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_RECT_R4_READ


  function VTK_GEO_XML_RECT_R8_READ(nx1,nx2,ny1,ny2,nz1,nz2,X,Y,Z,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading mesh with \b RectilinearGrid topology (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P),           intent(OUT) :: nx1      !> Initial node of x axis.
  integer(I4P),           intent(OUT) :: nx2      !> Final node of x axis.
  integer(I4P),           intent(OUT) :: ny1      !> Initial node of y axis.
  integer(I4P),           intent(OUT) :: ny2      !> Final node of y axis.
  integer(I4P),           intent(OUT) :: nz1      !> Initial node of z axis.
  integer(I4P),           intent(OUT) :: nz2      !> Final node of z axis.
  real(R8P), allocatable, intent(OUT) :: X(:)     !> x coordinates
  real(R8P), allocatable, intent(OUT) :: Y(:)     !> y coordinates
  real(R8P), allocatable, intent(OUT) :: Z(:)     !> z coordinates
  integer(I4P), optional, intent(IN)  :: npiece   !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf       !> Real file index.
  character(len=:),allocatable        :: s_buffer !> Buffer string.
  character(len=:),allocatable        :: aux      !> Auxiliary string.
  character(len=:), allocatable       :: fmt, fmtX, fmtY, fmtZ
  character(len=:), allocatable       :: type, typeX, typeY, typeZ
  character(len=:), allocatable       :: data
  integer(I4P)                        :: offsX, offsY, offsZ
  integer(I4P)                        :: np, i, N_Byte, pos, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  E_IO = -1_I4P
  select case(vtk(rf)%f)         

    case(ascii)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', of_value='X', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (X(i), i=nx1,nx2) !get X ascii array
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Y', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(Y(ny1:ny2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (Y(i), i=ny1,ny2) !get Y ascii array
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Z', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(Z(nz1:nz2), stat=E_IO)
            read(data, fmt=*, iostat=E_IO) (Z(i), i=nz1,nz2) !get Z ascii array
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif


    case(binary)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if(E_IO == 0) then      
          E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', of_value='X', &
                        buffer=s_buffer,content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(X(nx1:nx2), stat=E_IO)
            X(nx1:nx2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Y', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(Y(ny1:ny2), stat=E_IO)
            Y(ny1:ny2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                       of_value='Z', buffer=s_buffer, content=data)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt,  E_IO=E_IO)
          if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=type, E_IO=E_IO)
          if (E_IO /= 0) then
            E_IO = -1_I4P
          elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(3*((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1))*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,3*NNxR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            allocate(Z(nz1:nz2), stat=E_IO)
            Z(nz1:nz2) = XYZp(:)
            if(allocated(XYZp)) deallocate(XYZp)
          endif
          if(allocated(data)) deallocate(data)
        endif
      endif

    case(raw)

      rewind(unit=vtk(rf)%u, iostat=E_IO)
      E_IO = move(inside='RectilinearGrid', to_find='Piece', repeat=np, cf=rf, buffer=s_buffer) ! find the 'np' piece
      inquire(unit=vtk(rf)%u, pos=pos, iostat=E_IO) !annotate the current position in the file
      call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
      if(E_IO == 0) then      
        read(aux,*, iostat=E_IO) nx1,nx2,ny1,ny2,nz1,nz2
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='X', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsX, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtX,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeX, E_IO=E_IO)
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='Y', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsY, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtY,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeY, E_IO=E_IO)
        if (E_IO == 0) E_IO = search(from=pos, inside='Coordinates', to_find='DataArray', with_attribute='Name', &
                                     of_value='Z', buffer=s_buffer)
        if (E_IO == 0) call get_int(buffer=s_buffer,  attrib='offset', val=offsZ, E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmtZ,  E_IO=E_IO)
        if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type',   val=typeZ, E_IO=E_IO)
        if(E_IO == 0) then 
          if (trim(adjustlt(Upper_Case(fmtX)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(fmtY)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(fmtZ)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(typeX)))/='FLOAT64'  .or. &
              trim(adjustlt(Upper_Case(typeY)))/='FLOAT64'  .or. &
              trim(adjustlt(Upper_Case(typeZ)))/='FLOAT64') then
            E_IO = -1_I4P 
          else
            allocate(X(nx1:nx2), Y(ny1:ny2), Z(nz1:nz2), stat=E_IO)        
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsX) N_Byte, (X(i), i=nx1,nx2) !get appended array
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsY) N_Byte, (Y(i), i=ny1,ny2) !get appended array
            read(unit=vtk(rf)%u, iostat=E_IO, pos = vtk(rf)%ioffset+offsZ) N_Byte, (Z(i), i=nz1,nz2) !get appended array
          endif
        endif
      endif
    end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_GEO_XML_RECT_R8_READ


!-----------------------------------------------------------------------------------------------------------------------------------
  function VTK_VAR_XML_HEADER_READ(var_loc,varname,NC_NN,NCOMP,nx1,nx2,ny1,ny2,nz1,nz2,fmt,type,data,offs,npiece,cf)  result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field header information
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),                  intent(IN)  :: var_loc !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),                  intent(IN)  :: varname      !> variable name
  integer(I4P),                  intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),                  intent(OUT) :: NCOMP        !> number of components
  integer(I4P), optional,        intent(OUT) :: nx1          !> Initial node of x axis.
  integer(I4P), optional,        intent(OUT) :: nx2          !> Final node of x axis.
  integer(I4P), optional,        intent(OUT) :: ny1          !> Initial node of y axis.
  integer(I4P), optional,        intent(OUT) :: ny2          !> Final node of y axis.
  integer(I4P), optional,        intent(OUT) :: nz1          !> Initial node of z axis.
  integer(I4P), optional,        intent(OUT) :: nz2          !> Final node of z axis.
  character(len=:), allocatable, intent(OUT) :: fmt          !> VTK data format
  character(len=:), allocatable, intent(OUT) :: type         !> VTK data type
  character(len=:), allocatable, intent(OUT), optional :: data !> VTK data type
  integer(I4P), optional,        intent(OUT) :: offs         !> Raw data offset.
  integer(I4P), optional,        intent(IN)  :: npiece       ! Number of the piece to read (by default: 1)
  integer(I4P), optional,        intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                               :: E_IO         ! Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                               :: rf           !> Real file index.
  character(len=:), allocatable              :: s_buffer     !> Buffer string.
  character(len=:), allocatable              :: aux
  integer(I4P)                               :: np, pos, of
  integer(I4P)                               :: x1,x2,y1,y2,z1,z2
  integer(I4P)                               :: nc           !> NumberOfComponents as read
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  ! NCOMP has a value on every return, 0 when the read stops before NumberOfComponents: the readers of vectors compare it
  NCOMP = 0_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  rewind(unit=vtk(rf)%u, iostat=E_IO)
  E_IO = move(inside=trim(vtk(rf)%topology), to_find='Piece', repeat=np, buffer=s_buffer)
  inquire(unit=vtk(rf)%u, pos=pos)

  select case(trim(Upper_case(var_loc)))
    case('NODE')
      select case(trim(vtk(rf)%topology))
        case('RectilinearGrid','StructuredGrid')
          call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
          if(E_IO == 0) then      
            read(aux,*, iostat=E_IO) x1,x2,y1,y2,z1,z2   
            NC_NN = (x2-x1+1)*(y2-y1+1)*(z2-z1+1)
            if(present(nx1)) nx1=x1; if(present(nx2)) nx2=x2
            if(present(ny1)) ny1=y1; if(present(ny2)) ny2=y2
            if(present(nz1)) nz1=z1; if(present(nz2)) nz2=z2
          endif
          ! An Extent that is not there, or cannot be read, leaves the number of values unknown: the read is refused
          if (E_IO /= 0) return
      end select
      E_IO = search(from=pos, inside='PointData', to_find='DataArray', with_attribute='Name', of_value=varname, &
                    buffer=s_buffer, content=aux)
      if(present(data)) data=aux

    case('CELL')
      select case(trim(vtk(rf)%topology))
        case('RectilinearGrid','StructuredGrid')
          call get_char(buffer=s_buffer, attrib='Extent', val=aux, E_IO=E_IO)
          if(E_IO == 0) then      
            read(aux,*, iostat=E_IO) x1,x2,y1,y2,z1,z2
            NC_NN = (x2-x1)*(y2-y1)*(z2-z1)
            if(present(nx1)) nx1=x1; if(present(nx2)) nx2=x2
            if(present(ny1)) ny1=y1; if(present(ny2)) ny2=y2
            if(present(nz1)) nz1=z1; if(present(nz2)) nz2=z2
          endif
          ! An Extent that is not there, or cannot be read, leaves the number of values unknown: the read is refused
          if (E_IO /= 0) return
      end select
      E_IO = search(from=pos, inside='CellData', to_find='DataArray', with_attribute='Name', of_value=varname, &
                    buffer=s_buffer, content=aux)
      if(present(data)) data=aux
  end select

  ! Each value is used only when it was read (E_IO = 0): one that is not read refuses the read.
  ! NumberOfComponents that the start tag does not hold (get_int returns -1) is 1, as the reader of VTK 9.7.1 takes an
  ! array without it (its writer leaves it out for an array of one component); one that cannot be read refuses the read.
  ! The offset is that of the raw appended data, the only format whose arrays have one.
  if(E_IO == 0) then
    call get_int(buffer=s_buffer, attrib='NumberOfComponents', val=nc, E_IO=E_IO)
    if (E_IO == 0) then
      NCOMP = nc
    elseif (E_IO == -1_I4P) then
      NCOMP = 1_I4P
      E_IO = 0_I4P
    endif
    if (E_IO == 0 .and. vtk(rf)%f == raw) then
      call get_int(buffer=s_buffer, attrib='offset', val=of, E_IO=E_IO)
      if (E_IO == 0 .and. present(offs)) offs = of
    endif
    if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
    if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_R8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
  ! refused, as the field holds one value per variable and cell
  if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYR8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxR8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_R4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
  ! refused, as the field holds one value per variable and cell
  if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYR4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxR8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_I8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
  ! refused, as the field holds one value per variable and cell
  if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYI8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxI8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_I4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
  ! refused, as the field holds one value per variable and cell
  if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYI4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxI4P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_I2_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
  E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
  ! refused, as the field holds one value per variable and cell
  if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYI2P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxI2P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT16') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_1DA_I1_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: var(:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
    ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
    ! refused, as the field holds one value per variable and cell
    if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

  if(E_IO == 0) then
    allocate(var(NC_NN*NCOMP), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          ! Decode packed base64 data
          data=trim(adjustlt(data))
          allocate(dI1P(NC_NN*NCOMP*int(BYI1P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NN_NC*NCOMPxI1P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte); s = size(transfer(dI1P(int(BYI4P,I4P)+1:),var))
          if(s /= NC_NN*NCOMP) E_IO = -1_I4P
          var = transfer(dI1P(int(BYI4P,I4P)+1:),var); if(allocated(dI1P)) deallocate(dI1P)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT8') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_R8_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  real(R8P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  real(R8P), allocatable, intent(OUT) :: varz(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, i, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxR8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_R4_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  real(R4P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  real(R4P), allocatable, intent(OUT) :: varz(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, i, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxR4P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif


      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_I8_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  integer(I8P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  integer(I8P), allocatable, intent(OUT) :: varz(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, i, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYI8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxI8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_I4_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), allocatable, intent(OUT) :: varz(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, i, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I4P), allocatable              :: XYZp(:)

  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYI4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxI4P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_I2_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  integer(I2P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  integer(I2P), allocatable, intent(OUT) :: varZ(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, i, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I2P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYI2P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxI2P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT16') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_1DA_I1_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of vectorial variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: varX(:)      !> variable to be saved [1:NN_NC]
  integer(I1P), allocatable, intent(OUT) :: varY(:)      !> variable to be saved [1:NN_NC]
  integer(I1P), allocatable, intent(OUT) :: varZ(:)      !> variable to be saved [1:NN_NC]
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, i, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I1P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
  if(NCOMP/=3) E_IO=-1_I4P

  if(E_IO == 0) then
    allocate(varX(NC_NN),varY(NC_NN),varZ(NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) (varX(i),varY(i),varZ(i),i=1,NC_NN)
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          ! Decode base64 packed data
          data=trim(adjustlt(data))
          allocate(dI1P(3*NC_NN*int(BYI1P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,3*NC_NNxI1P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          do i=1,NC_NN; varX(i)=XYZp(i*3-2); varY(i)=XYZp(i*3-1); varZ(i)=XYZp(i*3); enddo
          if(allocated(XYZp)) deallocate(XYZp)
        endif


      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT8') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, (varX(i),varY(i),varZ(i),i=1,NC_NN)
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_R8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYR8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxR8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_R4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYR4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxR4P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_I8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT64') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYI8P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxI8P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT64') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_I4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT32') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYI4P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxI4P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif

      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT32') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_I2_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I2P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT16') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYI2P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxI2P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif


      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT16') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_1DA_I1_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: var(:,:)     !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I1P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  ! Read field headers
    E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)

  if(E_IO == 0) then
    allocate(var(NCOMP,NC_NN), stat=E_IO)

    ! Read field data
    select case(vtk(rf)%f)
      case(ascii)
        if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          read(data, fmt=*, iostat=E_IO) var
        endif

      case(binary)
        if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
            trim(adjustlt(Upper_Case(type)))/='INT8') then
          E_IO = -1_I4P
        else
          data=trim(adjustlt(data))
          allocate(dI1P(NCOMP*NC_NN*int(BYI1P,I4P)+int(BYI4P,I4P)))
          call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
          ! Unpack data [1xI4P,NCOMP*NC_NNxI1P]
          N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
          s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
          XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
          var = reshape(XYZp,(/NCOMP,NC_NN/))
          if(allocated(XYZp)) deallocate(XYZp)
        endif


      case(raw)
        if(E_IO == 0) then
          if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
              trim(adjustlt(Upper_Case(type)))/='INT8') then
            E_IO = -1_I4P
          else
            read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
          endif
      endif

    endselect
  endif
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_R8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: var(:,:,:)   !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P
    
      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR8P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xR8P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_R4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: var(:,:,:)   !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
  ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P
    
      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR8P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xR4P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif
    
        endselect
      endif
  end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_I8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: var(:,:,:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P
    
      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI8P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xI8P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_I4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: var(:,:,:)   !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P
    
      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI4P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xI4P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
                  var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
                  if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_I2_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: var(:,:,:)       !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I2P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P

      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI2P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xI2P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT16') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_SCAL_3DA_I1_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: var(:,:,:)   !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I1P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      ! A variable of a scalar field has one component (NumberOfComponents 1, or not given): an array of more is
      ! refused, as the field holds one value per variable and cell
      if (E_IO == 0 .and. NCOMP /= 1) E_IO = -1_I4P
    
      if(E_IO == 0) then
        allocate(var(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              data=trim(adjustlt(data))
              allocate(dI1P((nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI1P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,(nx2-nx1+1)*(ny2-ny1+1)*(z2-nz1+1)xI1P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(:,:,:) = reshape(XYZp, (/nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT8') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
            endif

        endselect
      endif
  end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_R8_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  real(R8P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  real(R8P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                        :: i,j,k,s
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xR8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_R4_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  real(R4P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  real(R4P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                        :: i,j,k,s
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P
    
      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xR4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_I8_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  integer(I8P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  integer(I8P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: i,j,k,s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece
  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P
    
      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI8P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI8P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_I4_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  integer(I4P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  integer(I4P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: i,j,k,s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P
    
      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI4P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI4P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_I2_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  integer(I2P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  integer(I2P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: i,j,k,s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I2P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P
    
      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI2P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI2P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT16') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_VECT_3DA_I1_READ(var_location,varname,NC_NN,NCOMP,varX,varY,varZ,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: varX(:,:,:)  !> variable to be saved
  integer(I1P), allocatable, intent(OUT) :: varY(:,:,:)  !> variable to be saved
  integer(I1P), allocatable, intent(OUT) :: varZ(:,:,:)  !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I4P)                           :: i,j,k,s
  integer(I1P), allocatable              :: dI1P(:)
  integer(I1P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P
    
      if(E_IO == 0) then
        allocate(varX(nx1:nx2,ny1:ny2,nz1:nz2), varY(nx1:nx2,ny1:ny2,nz1:nz2), &
                 varZ(nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)
    
        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
            endif
            ! Decode base64 packed data
            data=trim(adjustlt(data))
            allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI1P,I4P)+int(BYI4P,I4P)))
            call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
            ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI1P]
            N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
            s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
            XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
            s=1;do k=nz1,nz2-nz1;do j=ny1,ny2;do i=nx1,nx2;
              varX(i,j,k)=XYZp(s); s=s+1; varY(i,j,k)=XYZp(s); s=s+1; varZ(i,j,k)=XYZp(s); s=s+1
            enddo;enddo;enddo;
            if(allocated(XYZp)) deallocate(XYZp)

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT8') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, & 
                  (((varX(i,j,k),varY(i,j,k),varZ(i,j,k), i=nx1,nx2), j=ny1,ny2), k=nz1,nz2)
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_R8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R8P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable           :: dI1P(:)
  real(R8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR8P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xR8P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_R4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (R4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),           intent(IN)  :: varname      !> variable name
  integer(I4P),           intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),           intent(OUT) :: NCOMP        !> number of components
  real(R4P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional, intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional, intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                        :: rf           !> Real file index.
  character(len=:), allocatable       :: fmt
  character(len=:), allocatable       :: type
  character(len=:), allocatable       :: data
  integer(I4P)                        :: np, offs, N_Byte, s
  integer(I4P)                        :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable           :: dI1P(:)
  real(R4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYR4P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xR4P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='FLOAT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif
    
        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_I8_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I8P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I8P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable              :: dI1P(:)
  integer(I8P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT64') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI8P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI8P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT64') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_I4_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I4P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I4P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable              :: dI1P(:)
  integer(I4P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
  ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT32') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI4P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI4P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT32') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_I2_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I2P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I2P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable              :: dI1P(:)
  integer(I2P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif
    
          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT16') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI2P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI2P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif
    
          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT16') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_VAR_XML_LIST_3DA_I1_READ(var_location,varname,NC_NN,NCOMP,var,npiece,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field of scalar variable (I1P, 1D array).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),              intent(IN)  :: var_location !> location of variables: CELL for cell-centered, NODE for node-centered
  character(*),              intent(IN)  :: varname      !> variable name
  integer(I4P),              intent(OUT) :: NC_NN        !> number of cells or nodes
  integer(I4P),              intent(OUT) :: NCOMP        !> number of components
  integer(I1P), allocatable, intent(OUT) :: var(:,:,:,:) !> variable to be saved
  integer(I4P), optional,    intent(IN)  :: npiece       !> Number of the piece to read (by default: 1)
  integer(I4P), optional,    intent(IN)  :: cf           !> Current file index (for concurrent files IO).
  integer(I4P)                           :: E_IO         !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done
  integer(I4P)                           :: rf           !> Real file index.
  character(len=:), allocatable          :: fmt
  character(len=:), allocatable          :: type
  character(len=:), allocatable          :: data
  integer(I4P)                           :: np, offs, N_Byte, s
  integer(I4P)                           :: nx1,nx2,ny1,ny2,nz1,nz2
  integer(I1P), allocatable              :: dI1P(:)
  integer(I1P), allocatable              :: XYZp(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  np = 1_I4P; if (present(npiece)) np = npiece

  select case(trim(vtk(rf)%topology))
    case('RectilinearGrid','StructuredGrid')
      ! Read field headers
      E_IO = VTK_VAR_XML_HEADER_READ(var_location,varname,NC_NN,NCOMP,&
                  nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2, &
                  fmt=fmt,type=type,data=data,offs=offs,npiece=np,cf=rf)
      if(NCOMP/=3) E_IO=-1_I4P

      if(E_IO == 0) then
        allocate(var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2), stat=E_IO)

        ! Read field data
        select case(vtk(rf)%f)
          case(ascii)
            if (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              read(data, fmt=*, iostat=E_IO) var
            endif

          case(binary)
            if (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
                trim(adjustlt(Upper_Case(type)))/='INT8') then
              E_IO = -1_I4P
            else
              ! Decode base64 packed data
              data=trim(adjustlt(data))
              allocate(dI1P(NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)*int(BYI1P,I4P)+int(BYI4P,I4P)))
              call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
              ! Unpack data [1xI4P,NCOMP*(nx2-nx1+1)*(ny2-ny1+1)*(nz2-nz1+1)xI1P]
              N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
              s = size(transfer(dI1P(int(BYI4P,I4P)+1:),XYZp)); allocate(XYZp(1:s))
              XYZp = transfer(dI1P(int(BYI4P,I4P)+1:),XYZp); if(allocated(dI1P)) deallocate(dI1P)
              var(1:NCOMP,nx1:nx2,ny1:ny2,nz1:nz2) = reshape(XYZp, (/NCOMP,nx2-nx1+1,ny2-ny1+1,nz2-nz1+1/))
              if(allocated(XYZp)) deallocate(XYZp)
            endif

          case(raw)
            if(E_IO == 0) then
              if (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
                  trim(adjustlt(Upper_Case(type)))/='INT8') then
                E_IO = -1_I4P
              else
                read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, var
              endif
          endif

        endselect
      endif
  endselect
  !---------------------------------------------------------------------------------------------------------------------------------
  end function


  function VTK_FLD_XML_R8_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (R8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  real(R8P),              intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT64' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT64' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYR8P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xR8P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT64' .or. nt/=1) then        
          E_IO = -1_I4P
      else
          read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif
  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_R8_READ


  function VTK_FLD_XML_R4_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (R4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  real(R4P),              intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT32' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYR4P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xR4P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='FLOAT32' .or. nt/=1) then        
          E_IO = -1_I4P
      else
          read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif

  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_R4_READ


  function VTK_FLD_XML_I8_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (I8P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  integer(I8P),           intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT64' .or. nt/=1) then        
        E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT64' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYI8P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xI8P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT64' .or. nt/=1) then        
        E_IO = -1_I4P
      else
        read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif
  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_I8_READ

  function VTK_FLD_XML_I4_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (I4P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  integer(I4P),           intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT32' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT32' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYI4P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xI4P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT32' .or. nt/=1) then        
          E_IO = -1_I4P
      else
          read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif

  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_I4_READ


  function VTK_FLD_XML_I2_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (I2P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  integer(I2P),           intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT16' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT16' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYI2P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xI2P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT16' .or. nt/=1) then        
          E_IO = -1_I4P
      else
          read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif

  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_I2_READ


  function VTK_FLD_XML_I1_READ(fname,fld,cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for reading field data (global auxiliary data, e.g. time, step number, data set name...) (I1P).
  !---------------------------------------------------------------------------------------------------------------------------------
  implicit none
  character(*),           intent(IN)  :: fname    !> Field data name.
  integer(I1P),              intent(OUT) :: fld      !> Field data value.
  integer(I4P), optional, intent(IN)  :: cf       !> Current file index (for concurrent files IO).
  integer(I4P)                        :: E_IO     !> Input/Output inquiring flag: $0$ if IO is done, $> 0$ if IO is not done.
  character(len=:), allocatable       :: s_buffer !> Buffer string.
  character(len=:), allocatable       :: type     !> VTK data type
  character(len=:), allocatable       :: fmt      !> VTK data format
  character(len=:), allocatable       :: data     !> String.
  integer(I4P)                        :: offs     !> Data offset.
  integer(I4P)                        :: nt       !> Number of tuples.
  integer(I4P)                        :: rf       !> Real file index.
  integer(I4P)                        :: N_Byte
  integer(I1P), allocatable           :: dI1P(:)
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  E_IO = -1_I4P
  rf = f
  if (present(cf)) then
    rf = cf ; f = cf
  endif
  select case(vtk(rf)%f)
  case(ascii)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='ASCII' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT8' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        read(data, fmt=*, iostat=E_IO)  fld !get ascii data
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(binary)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer,content=data)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='BINARY' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT8' .or. nt/=1) then        
          E_IO = -1_I4P
      else
        ! Decode packed base64 data
        data=trim(adjustlt(data))
        allocate(dI1P(int(BYI1P,I4P)+int(BYI4P,I4P)))
        call b64_decode(code=data,n=dI1P); if(allocated(data)) deallocate(data)
        ! Unpack data [1xI4P,1xI1P]
        N_byte =  transfer(dI1P(1:int(BYI4P,I4P)),N_byte)
        fld = transfer(dI1P(int(BYI4P,I4P)+1:),fld); if(allocated(dI1P)) deallocate(dI1P)
      endif
      if(allocated(data)) deallocate(data)
    endif

  case(raw)
    rewind(unit=vtk(rf)%u, iostat=E_IO)
    E_IO = search(inside='FieldData', to_find='DataArray', with_attribute='Name', of_value=trim(fname), &
                  buffer=s_buffer)
    if(E_IO==0) then
      call get_int(buffer=s_buffer, attrib='NumberOfTuples', val=nt, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='type', val=type, E_IO=E_IO)
      if (E_IO == 0) call get_char(buffer=s_buffer, attrib='format', val=fmt, E_IO=E_IO)
      if (E_IO == 0) call get_int(buffer=s_buffer, attrib='offset', val=offs, E_IO=E_IO)
      if (E_IO /= 0) then
        E_IO = -1_I4P
      elseif (trim(adjustlt(Upper_Case(fmt)))/='APPENDED' .or. &
          trim(adjustlt(Upper_Case(type)))/='INT8' .or. nt/=1) then        
          E_IO = -1_I4P
      else
          read(unit=vtk(rf)%u, iostat=E_IO, pos=vtk(rf)%ioffset+offs) N_Byte, fld
      endif
    endif
  end select

  return
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_FLD_XML_I1_READ


  function VTK_END_XML_READ(cf) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function for close an opened VTK file.
  !---------------------------------------------------------------------------------------------------------------------------------
  integer(I4P), optional :: cf
  integer(I4P)           :: rf
  integer(I4P)           :: E_IO 
  logical                :: fopen
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  rf = f 
  if (present(cf)) rf = cf
  
  select case(vtk(rf)%f)
  case(ascii,binary,raw)
    inquire(unit=vtk(rf)%u, opened=fopen,iostat=E_IO) 
    if(fopen) close(unit=vtk(rf)%u, iostat=E_IO)
  end select
  !---------------------------------------------------------------------------------------------------------------------------------
  end function VTK_END_XML_READ


  function vtk_write_structured_multiblock(vtspath,vtmpath,orion,varnames,time,cycle,fldnames,fldvalues,mode) result(E_IO)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function to write multi-block structured data in a VTS folder
  !> The optional time, cycle and named scalars (fldnames, fldvalues) are written as the field data TIME, CYCLE and
  !> fldnames(i) of every .vts file. fldnames and fldvalues go together and have the same size, and no name is blank:
  !> otherwise the function returns 1 and writes nothing.
  !> The block files are <vtspath><block>.vts or <vtspath><block>.b.vts, in turn: a call writes the set that the .vtm on disk
  !> does not list, puts the new .vtm in the place of the old one, and removes the block files that only the old one listed. The
  !> .vtm lists one complete set at any time, and a write that fails leaves it, and its block files, as they were. The optional
  !> mode is 'true' (default), 'nosync' or 'false', as in Lib_AtomicFile; with 'false' the .vtm and the block files that it
  !> lists are written in place. Another value: the function returns 1 and writes nothing.
  !---------------------------------------------------------------------------------------------------------------------------------
  use Lib_ORION_data
  use Lib_AtomicFile, only: atomic_mode_valid, atomic_in_place, atomic_part_name, atomic_commit, atomic_abort, sync_path, &
                            remove_path
  use strings, only: parse, simplified_relative_path
  implicit none
  type(orion_data), intent(inout)        :: orion
  character(len=*), intent(inout)        :: varnames
  character(len=*), intent(in)           :: vtspath, vtmpath
  real(R8P), intent(in), optional        :: time
  integer(I4P), intent(in), optional     :: cycle    ! step number, written as the field data CYCLE
  character(len=*), intent(in), optional :: fldnames(:)
  real(R8P), intent(in), optional        :: fldvalues(:)
  character(len=*), intent(in), optional :: mode
  real(R8P), allocatable            :: X(:), Y(:), Z(:)
  ! Index of the open block file: each block file is closed before the next one is opened
  integer(I4P)                      :: mf, b, s, ifld
  integer(I4P)                      :: nb,nn,nnvar,Nvar,ndir,ny2,nz2
  integer(I4P)                      :: ci, cj, ck   ! cells of a surface block in each direction
  integer(I4P)                      :: E_IO 
  integer(I4P)                      :: ierr        ! the first status of the calls of the library that is not 0
  logical                           :: meshonly
  logical                           :: surface      ! a block with one plane of nodes in a direction, written as a surface
  character(len=4)                  :: location
  character(len=len_trim(varnames)) :: varname(200)
  character(len=:), allocatable     :: newvtspath   ! prefix of the block files as the .vtm lists them, from its directory
  character(len=:), allocatable     :: vtsfiles(:)  ! the block files as the .vtm lists them
  character(len=:), allocatable     :: oldfiles(:)  ! the block files that the .vtm on disk lists
  character(len=:), allocatable     :: part         ! name of the .vtm while it is written
  character(len=6)                  :: ext          ! end of the names of the block files written: '.vts' or '.b.vts'
  logical                           :: in_place, sync
  logical                           :: own          ! the .vtm on disk lists block files of this output
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  ! Preliminary operations
  if (present(fldnames) .neqv. present(fldvalues)) then
    E_IO = 1
    return
  endif
  if (present(fldnames)) then
    if (size(fldnames) /= size(fldvalues)) then
      E_IO = 1
      return
    endif
    ! A blank name would be read back as the first field data of the file, whatever its name
    if (any(len_trim(fldnames) == 0)) then
      E_IO = 1
      return
    endif
  endif
  if (.not.atomic_mode_valid(mode)) then
    E_IO = 1
    return
  endif
  in_place = atomic_in_place(mode)
  sync = .not.in_place
  if (sync .and. present(mode)) sync = (trim(mode) /= 'nosync')
  nb = size(orion%block)
  ndir = size(orion%block(1)%mesh,1)
  Nvar = 0
  meshonly = .true.
  if (allocated(orion%block(1)%vars)) then
    meshonly = .false.
    Nvar = size(orion%block(1)%vars,1)
  endif
  ! A mesh has one, two or three coordinates
  if (ndir < 1 .or. ndir > 3) then
    E_IO = 1
    return
  endif
  ! Variables at the nodes are written one value per node of the block file, from vars(s,0:Ni,0:Nj,0:Nk) as the readers return
  ! them (node_bounds): variables with other bounds, such as those of the cells, vars(:,1:Ni,...), or the cells counted from 0,
  ! vars(:,0:Ni-1,...), would be taken from outside their bounds or written to other nodes. They are refused before any file
  ! is written
  if (orion%vtk%node .and. .not.meshonly) then
    do b = 1, nb
      if (.not.node_bounds(orion, b, ndir)) then
        E_IO = 1
        return
      endif
    enddo
  endif
  location = 'cell'
  if (orion%vtk%node) location = 'node'
  call parse(varnames,' ',varname(1:Nvar))
  newvtspath = trim(simplified_relative_path(vtmpath,vtspath))
  ! The set of block files that the .vtm on disk lists is written over only by a write in place
  call listed_files(trim(vtmpath)//'.vtm', oldfiles)
  ext = '.vts'
  own = .true.
  if (any(oldfiles == newvtspath//trim(orion%block(1)%name)//'.b.vts')) then
    if (in_place) ext = '.b.vts'
  elseif (any(oldfiles == newvtspath//trim(orion%block(1)%name)//'.vts')) then
    if (.not.in_place) ext = '.b.vts'
  else
    own = .false.
  endif
  ! Block writing
  ierr = 0
  do b = 1, nb
    associate (nx2 => orion%block(b)%Ni)
    ! A 3-D mesh is written as it is; a 2-D mesh (x, y) as two planes of nodes in k with z = 0, one layer of cells in k; a 1-D
    ! mesh (x) as two lines of nodes in j and two planes in k with y = z = 0, one layer of cells in j and in k
    select case(ndir)
    case(1)
      ny2 = 1; nz2 = 1
    case(2)
      ny2 = orion%block(b)%Nj; nz2 = 1
    case default
      ny2 = orion%block(b)%Nj; nz2 = orion%block(b)%Nk
    end select
    nn=(nx2+1)*(ny2+1)*(nz2+1)
    nnvar=(nx2)*(ny2)*(nz2)
    ! Variables at the nodes have one value per node of the block file
    if (orion%vtk%node) nnvar = nn
    ! A surface block, one plane of nodes in a direction (N = 0 there) such as a face of a volume block, has one layer of cells
    ! in that direction, as tec_write_structured_multiblock writes it, when its variables hold that layer: when the index ranges
    ! of vars hold vars(s,1:ci,1:cj,1:ck), not only when its sizes are as large (node-shaped variables, vars(:,0:Ni,0:Nj,0:0),
    ! do not hold k = 1)
    surface = .false.
    if (.not.meshonly .and. nnvar == 0) then
      ci = max(nx2,1); cj = max(ny2,1); ck = max(nz2,1)
      surface = lbound(orion%block(b)%vars,2) <= 1 .and. ubound(orion%block(b)%vars,2) >= ci .and. &
                lbound(orion%block(b)%vars,3) <= 1 .and. ubound(orion%block(b)%vars,3) >= cj .and. &
                lbound(orion%block(b)%vars,4) <= 1 .and. ubound(orion%block(b)%vars,4) >= ck
      if (surface) nnvar = ci*cj*ck
    endif
    E_IO = VTK_INI_XML(cf=mf,output_format=orion%vtk%format, filename=trim(vtspath)//trim(orion%block(b)%name)//trim(ext), &
                       mesh_topology='StructuredGrid', nx1=0, nx2=nx2, ny1=0, ny2=ny2, nz1=0, nz2=nz2)
    ! A file that cannot be opened is the error of the call: nothing is open, and the next blocks are not written
    if (E_IO /= 0) then
      call drop_blocks(b-1)
      return
    endif
    if (present(time) .or. present(cycle) .or. present(fldnames)) then
      E_IO = VTK_FLD_XML(fld_action='open')
      call note(E_IO)
      if (present(time)) then
        E_IO = VTK_FLD_XML(fld=time,fname='TIME')
        call note(E_IO)
      endif
      if (present(cycle)) then
        E_IO = VTK_FLD_XML(fld=cycle,fname='CYCLE')
        call note(E_IO)
      endif
      if (present(fldnames)) then
        do ifld = 1, size(fldnames)
          E_IO = VTK_FLD_XML(fld=fldvalues(ifld),fname=trim(fldnames(ifld)))
          call note(E_IO)
        enddo
      endif
      E_IO = VTK_FLD_XML(fld_action='close')
      call note(E_IO)
    endif
    ! Use real Z if ndir==3, else set Z=0.0
    allocate(X(nn)); allocate(Y(nn)); allocate(Z(nn))
    if (ndir==1) then
      X = reshape([ &
          orion%block(b)%mesh(1,0:nx2,:,:), &
          orion%block(b)%mesh(1,0:nx2,:,:), &
          orion%block(b)%mesh(1,0:nx2,:,:), &
          orion%block(b)%mesh(1,0:nx2,:,:) &
      ], [nn])
      Y = 0.0_R8P
      Z = 0.0_R8P
    elseif (ndir==2) then
      X = reshape([ &
          orion%block(b)%mesh(1,0:nx2,:,:), &
          orion%block(b)%mesh(1,0:nx2,:,:) &
      ], [nn])
      Y = reshape([ &
          orion%block(b)%mesh(2,0:nx2,:,:), &
          orion%block(b)%mesh(2,0:nx2,:,:) &
      ], [nn])
      Z = 0.0_R8P
    elseif (ndir==3) then
      X = reshape(orion%block(b)%mesh(1,0:nx2,:,:),[nn])
      Y = reshape(orion%block(b)%mesh(2,0:nx2,:,:),[nn])
      Z = reshape(orion%block(b)%mesh(3,0:nx2,:,:),[nn])
    endif
    E_IO = VTK_GEO_XML(cf=mf,nx1=0, nx2=nx2, ny1=0, ny2=ny2, nz1=0, nz2=nz2, NN=nn, &
                       X=X,  Y=Y, Z=Z)
    call note(E_IO)
    deallocate(X); deallocate(Y); deallocate(Z)
    if (.not.meshonly) then
      E_IO = VTK_DAT_XML(cf=mf,var_location = location, var_block_action = 'open')
      call note(E_IO)
      do s = 1, Nvar
        if (surface) then
          E_IO = VTK_VAR_XML(cf=mf,NC_NN = nnvar, varname = trim(varname(s)), &
                             var = reshape(orion%block(b)%vars(s,1:ci,1:cj,1:ck),[nnvar]))
          call note(E_IO)
        elseif (orion%vtk%node) then
          ! One value per node, vars(s,0:Ni,0:Nj,0:Nk); the node plane of a 2-D block, vars(s,0:Ni,0:Nj,0:0) as the readers
          ! return it, goes to both planes of nodes of its file, and the node line of a 1-D block, vars(s,0:Ni,0:0,0:0), to the
          ! four lines of nodes of its file, as their coordinates: reshape repeats them from pad
          E_IO = VTK_VAR_XML(cf=mf,NC_NN = nnvar, varname = trim(varname(s)), &
                             var = reshape(orion%block(b)%vars(s,0:nx2,:,:),[nnvar],pad=orion%block(b)%vars(s,0:nx2,:,:)))
          call note(E_IO)
        else
          E_IO = VTK_VAR_XML(cf=mf,NC_NN = nnvar, varname = trim(varname(s)), &
                             var = reshape(orion%block(b)%vars(s,1:nx2,:,:),[nnvar]))
          call note(E_IO)
        endif
      enddo
      E_IO = VTK_DAT_XML(cf=mf,var_location = location, var_block_action = 'close')
      call note(E_IO)
    endif
    E_IO = VTK_GEO_XML(cf=mf)
    call note(E_IO)
    E_IO = VTK_END_XML()
    call note(E_IO)
    endassociate
    if (sync .and. ierr == 0) call note(sync_path(trim(vtspath)//trim(orion%block(b)%name)//trim(ext)))
    ! A block file that failed: the .vtm keeps the previous set
    if (ierr /= 0 .and. .not.in_place) then
      call drop_blocks(b)
      E_IO = ierr
      return
    endif
  enddo

  ! The block files are listed in one call, so that their DataSet elements take the indices 0 to nb-1 (one call per block gave
  ! every block the index 0, and a VTK reader then keeps none of them)
  allocate(character(len=len(newvtspath)+len(orion%block(1)%name)+len(ext)) :: vtsfiles(1:nb))
  do b = 1, nb
    vtsfiles(b) = trim(newvtspath)//trim(orion%block(b)%name)//trim(ext)
  enddo

  part = atomic_part_name(trim(vtmpath)//'.vtm', mode)
  E_IO = VTM_INI_XML(part)
  if (E_IO /= 0) then
    call drop_blocks(nb)
    return
  endif
  E_IO = VTM_BLK_XML(block_action='open')
  call note(E_IO)
  if (ext == '.b.vts') then
    ! The names of the blocks, which the reader cannot take from the names of the files of this set
    E_IO = VTM_WRF_XML(nlist=[(orion%block(b)%name, b=1,nb)], flist=vtsfiles)
  else
    E_IO = VTM_WRF_XML(flist=vtsfiles)
  endif
  call note(E_IO)
  E_IO = VTM_BLK_XML(block_action='close')
  call note(E_IO)
  E_IO = VTM_END_XML()
  call note(E_IO)
  if (ierr == 0) then
    call note(atomic_commit(part, trim(vtmpath)//'.vtm', mode))
  else
    call atomic_abort(part, trim(vtmpath)//'.vtm')
  endif
  if (ierr /= 0) then
    call drop_blocks(nb)
  elseif (own .and. .not.in_place) then
    ! The block files of this output that its .vtm does not list any more. A .vtm that listed those of another output, as the
    ! one of a numbered solution put back for a restart, gives none to remove
    do b = 1, size(oldfiles)
      if (any(vtsfiles == oldfiles(b))) cycle
      if (index(oldfiles(b), newvtspath) /= 1) cycle
      if (index(oldfiles(b)(len(newvtspath)+1:), '/') > 0) cycle
      call remove_path(trim(vtspath)//oldfiles(b)(len(newvtspath)+1:))
    enddo
  endif
  ! The status of the call is the first that failed, not that of the last call
  E_IO = ierr

  contains

    subroutine note(status)
      integer(I4P), intent(in) :: status
      if (status /= 0 .and. ierr == 0) ierr = status
    end subroutine note

    ! Remove the first n block files of a write that failed, which no .vtm lists; those written in place stay
    subroutine drop_blocks(n)
      integer(I4P), intent(in) :: n
      integer(I4P) :: i
      if (in_place) return
      do i = 1, n
        call remove_path(trim(vtspath)//trim(orion%block(i)%name)//trim(ext))
      enddo
    end subroutine drop_blocks

  !---------------------------------------------------------------------------------------------------------------------------------
  end function vtk_write_structured_multiblock

  subroutine listed_files(vtm_file, files)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> The files that the DataSet elements of a .vtm list, as it writes them; none for a .vtm that does not exist or cannot be read
  !---------------------------------------------------------------------------------------------------------------------------------
  use strings, only: read_whole_line
  character(len=*), intent(in)               :: vtm_file
  character(len=:), allocatable, intent(out) :: files(:)
  character(len=:), allocatable :: line
  integer(I4P) :: nu, err, pass, n, longest, first, last, st
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  open(newunit=nu,file=vtm_file,action='read',status='old',iostat=err)
  if (err /= 0) then
    allocate(character(len=1) :: files(0))
    return
  endif
  n = 0 ; longest = 1
  do pass = 1, 2
    if (pass == 2) allocate(character(len=longest) :: files(n))
    rewind(nu)
    n = 0
    do
      call read_whole_line(nu, line, err)
      if (err /= 0) exit
      if (index(line,'<DataSet') == 0) cycle
      call attribute_value(line, 'file', first, last, st)
      if (st /= 0) cycle
      n = n + 1
      longest = max(longest, last-first+1)
      if (pass == 2) files(n) = line(first:last)
    enddo
  enddo
  close(nu)
  !---------------------------------------------------------------------------------------------------------------------------------
  end subroutine listed_files

  logical function node_bounds(orion, b, ndir)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> True when the variables of the block b of orion, with a mesh of ndir coordinates, hold the values of its nodes as
  !> vtk_write_structured_multiblock writes them, one per node of its block file: vars(:,0:Ni,0:Nj,0:Nk) for a mesh of three
  !> coordinates; for a mesh of two, whose block file has two planes of nodes in k, vars(:,0:Ni,0:Nj,0:0), the node plane that
  !> the readers return and the writer writes on both planes, or vars(:,0:Ni,0:Nj,0:1); for a mesh of one, whose block file has
  !> two lines of nodes in j and two planes in k, vars(:,0:Ni,0:0,0:0), the node line, or vars(:,0:Ni,0:1,0:1).
  !---------------------------------------------------------------------------------------------------------------------------------
  use Lib_ORION_data
  type(orion_data), intent(in) :: orion
  integer(I4P),     intent(in) :: b, ndir
  integer                      :: uj, uk
  !---------------------------------------------------------------------------------------------------------------------------------

  node_bounds = .false.
  associate(blk => orion%block(b))
  if (lbound(blk%vars,2) /= 0 .or. lbound(blk%vars,3) /= 0 .or. lbound(blk%vars,4) /= 0) return
  if (ubound(blk%vars,2) /= blk%Ni) return
  uj = ubound(blk%vars,3); uk = ubound(blk%vars,4)
  select case(ndir)
  case(3)
    node_bounds = uj == blk%Nj .and. uk == blk%Nk
  case(2)
    node_bounds = uj == blk%Nj .and. (uk == 0 .or. uk == 1)
  case default
    node_bounds = (uj == 0 .and. uk == 0) .or. (uj == 1 .and. uk == 1)
  end select
  end associate
  end function node_bounds



  function vtk_read_structured_multiblock(vtspath,vtmpath,orion,time,cycle,fldnames,fldvalues,fldfound) result(err)
  !---------------------------------------------------------------------------------------------------------------------------------
  !> Function to read multi-block structured data from a VTS folder
  !> The optional time and cycle return the field data TIME and CYCLE of the files, 0 when they hold none; fldvalues(i)
  !> returns the real field data named fldnames(i), 0 when the files hold none, and fldfound(i) whether they hold it.
  !> fldnames and fldvalues go together and have the same size, as fldfound when present, and no name is blank: otherwise
  !> the function returns 1 and reads nothing. The names are compared without regard to case.
  !---------------------------------------------------------------------------------------------------------------------------------
  use Lib_ORION_data
  use strings, only: parse, read_whole_line
  implicit none
  type(orion_data), intent(inout)        :: orion
  character(len=*), intent(in)           :: vtspath, vtmpath
  real(R8P), intent(out), optional       :: time
  integer(I4P), intent(out), optional    :: cycle    ! step number, read from the field data CYCLE
  character(len=*), intent(in), optional :: fldnames(:)
  real(R8P), intent(out), optional       :: fldvalues(:)
  logical, intent(out), optional         :: fldfound(:)
  integer(I4P)                      :: b, s, i, j, k
  integer(I4P)                      :: Nblocks,nn,nu,nc,n,ndir
  integer(I4P)                      :: first, last  ! where the attribute name of a DataSet is
  logical, allocatable              :: second(:)    ! the block file is one of the second set, <block>.b.vts
  integer(I4P)                      :: nx1, nx2, ny1, ny2, nz1, nz2, ny1_real, ny2_real, nz1_real, nz2_real
  integer(I4P)                      :: err, start, start_pos, end_pos, pass
  integer                           :: st             ! the status of attribute_value
  character(256), allocatable       :: varnames(:)
  character(256)                    :: name1          ! the first array name of a block file
  logical                           :: found1         ! the block file names an array
  logical                           :: split          ! a tag of a block file does not end on its line
  logical, allocatable              :: fields(:)      ! the block file holds a FieldData element
  character(len=:), allocatable     :: line           ! a line of the .vtm file, whole
  real(R8P), allocatable            :: x(:),y(:),z(:) ! Input geo arrays
  real(R8P), allocatable            :: v(:)           ! Input var arrays
  real(R8P)                         :: t              ! TIME field data of a block file
  integer(I4P)                      :: c              ! CYCLE field data of a block file
  real(R8P)                         :: v_fld          ! named field data of a block file
  integer(I4P)                      :: ifld
  !---------------------------------------------------------------------------------------------------------------------------------

  !---------------------------------------------------------------------------------------------------------------------------------
  !% Preliminary operations
  if (present(fldnames) .neqv. present(fldvalues)) then
    err = 1
    return
  endif
  if (present(fldnames)) then
    if (size(fldnames) /= size(fldvalues)) then
      err = 1
      return
    endif
    if (present(fldfound)) then
      if (size(fldfound) /= size(fldnames)) then
        err = 1
        return
      endif
    endif
    ! A blank name would find the first field data of a file, whatever its name
    if (any(len_trim(fldnames) == 0)) then
      err = 1
      return
    endif
  elseif (present(fldfound)) then
    err = 1
    return
  endif
  ! The time, the cycle and the named field data are those of the files, 0 when they hold none
  if (present(time)) time = 0.0_R8P
  if (present(cycle)) cycle = 0_I4P
  if (present(fldvalues)) fldvalues = 0.0_R8P
  if (present(fldfound)) fldfound = .false.
  ! Block names from the .vtm, as many as it lists: a first pass counts them, a second one stores them. A .vtm that cannot be
  ! opened, that ends before the end of its block list or that lists no block file: stop with an error
  open(newunit=nu,file=trim(vtmpath)//'.vtm',action='read',status='old',iostat=err)
  if (err /= 0) return
  do pass = 1, 2
    rewind(nu)
    do
      call read_whole_line(nu, line, err)
      if (err /= 0) exit
      if (index(line,'<Block')==0) cycle
      exit
    enddo
    Nblocks = 0
    do while (err == 0)
      call read_whole_line(nu, line, err)
      if (err /= 0) exit
      if (index(line,'</Block')>0) exit
      Nblocks = Nblocks+1
      if (pass==2) then
        ! The block file, the value of the attribute file of the DataSet without its extension .vts, as XML writes it
        ! (attribute_value); none, or one without .vts, gives the name '', as before, and the read of the block stops
        call attribute_value(line, 'file', start_pos, end_pos, st)
        if (st == 0 .and. end_pos - start_pos >= 4) then
          if (line(end_pos-3:end_pos) == '.vts') then
            end_pos = end_pos - 3
          else
            start_pos = 1
            end_pos = 1
          endif
        else
          start_pos = 1
          end_pos = 1
        endif
        ! A listed file longer than the name of a block, path included: stop with an error, not with the name cut short
        if (end_pos-start_pos > len(orion%block(Nblocks)%name)) then
          err = 1
          exit
        endif
        orion%block(Nblocks)%name = line(start_pos:end_pos-1)
        ! A file of the second set of vtk_write_structured_multiblock, <block>.b.vts with name="<block>": the block keeps the
        ! name that it has in the first set
        second(Nblocks) = .false.
        if (end_pos-start_pos > 2) then
          call attribute_value(line, 'name', first, last, st)
          if (st == 0) second(Nblocks) = ends_with(line(start_pos:end_pos-1), line(first:last)//'.b')
        endif
      endif
    enddo
    if (err == 0 .and. Nblocks == 0) err = 1
    if (err /= 0) exit
    if (pass==1) then
      ! The blocks of an earlier read into the same object, also of one that failed, give way to those of the file
      if (allocated(orion%block)) deallocate(orion%block)
      allocate(orion%block(1:Nblocks))
      allocate(second(1:Nblocks))
    endif
  enddo
  close(nu)
  if (err /= 0) return
  call read_variables_name(trim(vtspath)//trim(orion%block(1)%name)//'.vts',varnames,orion%vtk%node,split)
  ! A tag that does not end on its line, as a start tag split over lines (XML allows it; the reader takes each tag on its
  ! line): the field is refused before any block is read, with the message of read_variables_name or first_array_name
  if (split) then
    err = 1
    return
  endif
  ! An array whose Name is not there or cannot be read (empty, or without its closing quote) has no name to be found by: the
  ! field is refused, as for the other attributes that the reader needs
  if (any(len_trim(varnames) == 0)) then
    err = -1
    return
  endif
  ! The arrays of a block file are taken in the order in which vtk_write_structured_multiblock writes them, the Points first
  ! and then the variables. A block file that lists its data arrays before its Points, as VTK writes them, is refused before
  ! any block is read: every block file is read up to its first array name (a block file that cannot be opened has no names,
  ! and stops below with its error), which tells also whether it holds field data
  allocate(fields(1:Nblocks))
  do b = 1, Nblocks
    call first_array_name(trim(vtspath)//trim(orion%block(b)%name)//'.vts', name1, found1, fields(b), split)
    ! A first array whose Name is not there or cannot be read, as the Points of a block file after the first one: refused
    ! as the arrays of the first block file above
    if (.not.split .and. found1 .and. len_trim(name1) == 0) then
      err = -1
      return
    endif
    if (split .or. (found1 .and. trim(name1) /= 'Points')) then
      err = 1
      return
    endif
  enddo

  ! Read VTS file
  do b = 1, Nblocks
    ! Geometry
    err = VTK_INI_XML_READ(input_format=trim(orion%vtk%format),filename=trim(vtspath)//trim(orion%block(b)%name)//'.vts', &
                            mesh_topology='StructuredGrid',&
                            nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2)
    ! A block file that cannot be opened, or that is not a StructuredGrid file: stop with its error, and close the file if it
    ! was opened before the error was found
    if (err /= 0) then
      call close_block
      return
    endif
    ! The field data are looked for only in a block file that holds a FieldData element: VTK_FLD_XML_READ looks for the
    ! element from the start of the file, record by record, and in a file without it reads the whole file, the raw appended
    ! data included, at a cost that grows with the square of the length of their records
    if (present(time) .and. fields(b)) then
      if (VTK_FLD_XML_READ(fname='TIME',fld=t) == 0) time = t
    endif
    if (present(cycle) .and. fields(b)) then
      if (VTK_FLD_XML_READ(fname='CYCLE',fld=c) == 0) cycle = c
    endif
    if (present(fldnames) .and. fields(b)) then
      do ifld = 1, size(fldnames)
        if (VTK_FLD_XML_READ(fname=trim(fldnames(ifld)),fld=v_fld) == 0) then
          fldvalues(ifld) = v_fld
          if (present(fldfound)) fldfound(ifld) = .true.
        endif
      enddo
    endif
    err = VTK_GEO_XML_READ(nx1=nx1,nx2=nx2,ny1=ny1,ny2=ny2,nz1=nz1,nz2=nz2,NN=nn,X=x,Y=y,Z=z)
    ! A block file whose points cannot be read: stop with its error, before using the coordinates, and close it
    if (err /= 0) then
      call close_block
      return
    endif
    ! Ni, Nj and Nk are the cells of the block, with its variables at the cells, vars(:,1:Ni,...), or at the nodes,
    ! vars(:,0:Ni,...), as the Tecplot readers return them
    start = 1
    if (orion%vtk%node) start = 0
    orion%block(b)%Ni = nx2; orion%block(b)%Nj = ny2; orion%block(b)%Nk = nz2
    ! A 2-D mesh is written as two planes of nodes in k with z = 0 at every node. z adding up to 0 is no sign of it (a slab
    ! around z = 0), nor is z = 0 at every node of a block with one plane of nodes in k (a face of a 3-D block on the plane z = 0)
    ! A 1-D mesh is written as two lines of nodes in j and two planes in k, with y = z = 0 at every node
    ndir = 3
    if (nz2-nz1==1 .and. all(z==0.0_R8P)) ndir = 2
    if (ndir==2 .and. ny2-ny1==1 .and. all(y==0.0_R8P)) ndir = 1
    ny1_real = ny1; ny2_real = ny2
    if (ndir==1) then
      ny1_real = 0; ny2_real = 0
    endif
    if (ndir<=2) then
      nz1_real = 0; nz2_real = 0
    else
      nz1_real = nz1; nz2_real = nz2
    endif
    allocate(orion%block(b)%mesh(1:ndir,nx1:nx2,ny1_real:ny2_real,nz1_real:nz2_real))
    n = 0
    do k = nz1_real, nz2_real; do j = ny1_real, ny2_real; do i = nx1, nx2
          n = n + 1
          orion%block(b)%mesh(1,i,j,k) = x(n)
          if (ndir>=2) orion%block(b)%mesh(2,i,j,k) = y(n)
          if (ndir==3) orion%block(b)%mesh(3,i,j,k) = z(n)
    enddo; enddo; enddo
    ! Variables field: at the cells one layer of cells in k for a 2-D mesh, vars(:,:,:,1:1), in j and in k for a 1-D one,
    ! vars(:,:,1:1,1:1); at the nodes the node plane of a 2-D mesh, vars(:,:,:,0:0), the node line of a 1-D one,
    ! vars(:,:,0:0,0:0), as the Tecplot readers return them
    if (ndir<=2) then
      nz1_real = 0; nz2_real = start
    endif
    if (ndir==1) then
      ny1_real = 0; ny2_real = start
    endif
    allocate(orion%block(b)%vars(1:size(varnames)-1,nx1+start:nx2,ny1_real+start:ny2_real,nz1_real+start:nz2_real))
    do s = 1, size(varnames)-1
      if (allocated(v)) deallocate(v)
      if (orion%vtk%node) then
        err = VTK_VAR_XML_READ(var_location='node', varname=trim(varnames(s+1)), NC_NN=nn, NCOMP=nc, var=v)
      else
        err = VTK_VAR_XML_READ(var_location='cell', varname=trim(varnames(s+1)), NC_NN=nn, NCOMP=nc, var=v)    
      endif
      ! Values that cannot be read, such as those of a block file cut short: stop with the error, before using them, and close
      ! the file
      if (err /= 0) then
        call close_block
        return
      endif
      n = 0
      do k = nz1_real+start, nz2_real; do j = ny1_real+start, ny2_real; do i = nx1+start, nx2
            n = n + 1
            orion%block(b)%vars(s,i,j,k) = v(n)
      enddo; enddo; enddo
    enddo
    ! Each block file is closed once read: a field may have more blocks than the files a process can keep open
    err = VTK_END_XML_READ()
    if (err /= 0) return
  enddo

  ! The names of the variables, as the Tecplot readers return them: those of the coordinates first (x, y and z: the files hold
  ! none), then those of the arrays of the block files after their Points. The names of the first block file are those of all
  ! (the reader takes the variables of every block file by the names of the first), cut to the 32 characters of a name.
  if (allocated(orion%varnames)) deallocate(orion%varnames)
  ndir = size(orion%block(1)%mesh,1)
  allocate(orion%varnames(ndir+size(varnames)-1))
  do s = 1, ndir
    orion%varnames(s) = achar(iachar('x') + s - 1)
  enddo
  do s = 1, size(varnames)-1
    orion%varnames(ndir+s) = trim(varnames(s+1))
  enddo
  do b = 1, Nblocks
    if (second(b)) orion%block(b)%name = orion%block(b)%name(:len_trim(orion%block(b)%name)-2)
  enddo

  contains

    pure logical function ends_with(text, end)
      character(len=*), intent(in) :: text, end
      ends_with = .false.
      if (len(text) >= len(end)) ends_with = (text(len(text)-len(end)+1:) == end)
    end function ends_with

    subroutine close_block
    !-------------------------------------------------------------------------------------------------------------------------------
    !> Close the file of the block being read after an error in it, if the library has it open. VTK_INI_XML_READ can stop before
    !> opening the file (no such file, or a format it does not know), fail to open it or stop after opening it; the unit of the
    !> file stays 0, the standard error, until VTK_INI_XML_READ picks a unit to open the file on. VTK_END_XML_READ is called only
    !> on that unit, and only when it is open.
    !-------------------------------------------------------------------------------------------------------------------------------
    logical      :: fopen
    integer(I4P) :: e
    !-------------------------------------------------------------------------------------------------------------------------------
    if (vtk(f)%u == 0_I4P) return
    inquire(unit=vtk(f)%u, opened=fopen)
    if (fopen) e = VTK_END_XML_READ()
    end subroutine close_block

  end function vtk_read_structured_multiblock


endmodule Lib_VTK
