! ###################################################################
! Copyright (c) 2013-2026, Marc De Graef Research Group/Carnegie Mellon University
! All rights reserved.
!
! Redistribution and use in source and binary forms, with or without modification, are
! permitted provided that the following conditions are met:
!
!     - Redistributions of source code must retain the above copyright notice, this list
!        of conditions and the following disclaimer.
!     - Redistributions in binary form must reproduce the above copyright notice, this
!        list of conditions and the following disclaimer in the documentation and/or
!        other materials provided with the distribution.
!     - Neither the names of Marc De Graef, Carnegie Mellon University nor the names
!        of its contributors may be used to endorse or promote products derived from
!        this software without specific prior written permission.
!
! THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
! AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
! IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
! ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
! LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
! DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
! SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
! CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
! OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE
! USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
! ###################################################################

module mod_GPUpatterns
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! dictionary pattern simulation on the GPU (OpenCL only for now)
  !!
  !! The EBSDpattern kernel (opencl/EBSDsim.cl) computes the per-pixel part of
  !! CalcEBSDPatternSingleFull for a whole batch of orientations: rotation of the detector
  !! direction cosines, square Lambert projection, and the energy-weighted bilinear
  !! interpolation of the master pattern.  The per-pattern steps (minimum subtraction,
  !! prefactor, mask, gamma, histogram equalization, normalization) remain on the host.
  !!
  !! usage:
  !!   call GP%init(CL, EMsoft, mLPNH, mLPSH, accum, rgx, rgy, rgz, npx, numsx, numsy, nE, Emin, Emax, Nd)
  !!   call GP%simulate(CL, quats, n, raw)      ! quats(4,n) -> raw(numsx,numsy,n), n <= Nd
  !!   call GP%release(CL)

use mod_kinds
use mod_global
use mod_GPUsupport
use clfortran
use, intrinsic :: ISO_C_BINDING

IMPLICIT NONE
private

type, public :: GPUpatterns_T
  private
    integer(c_intptr_t)   :: kernel = 0
    integer(c_intptr_t)   :: cl_NH = 0, cl_SH = 0, cl_accum = 0, cl_rgx = 0, cl_rgy = 0, cl_rgz = 0
    integer(c_intptr_t)   :: cl_quats = 0, cl_raw = 0
    integer(kind=irg)     :: npx = 0, numsx = 0, numsy = 0, nE = 0, Emin = 0, Emax = 0, Nd = 0
    logical               :: initialized = .FALSE.
    real(kind=dbl)        :: tkernel = 0.D0
     !! wall time of the last kernel execution (s), without the buffer transfers

  contains
  private
    procedure, pass(self) :: GPUpatterns_init_
    procedure, pass(self) :: GPUpatterns_simulate_
    procedure, pass(self) :: GPUpatterns_release_
    procedure, pass(self) :: GPUpatterns_getKernelTime_

    generic, public :: init => GPUpatterns_init_
    generic, public :: simulate => GPUpatterns_simulate_
    generic, public :: release => GPUpatterns_release_
    generic, public :: getKernelTime => GPUpatterns_getKernelTime_
end type GPUpatterns_T

public :: GPUpatterns_selftest

contains

!--------------------------------------------------------------------------
recursive subroutine GPUpatterns_init_(self, CL, EMsoft, mLPNH, mLPSH, accum, rgx, rgy, rgz, npx, numsx, numsy, &
                                       nE, Emin, Emax, Nd)
!DEC$ ATTRIBUTES DLLEXPORT :: GPUpatterns_init_
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! build the EBSDpattern kernel and upload the constant arrays to the device

use mod_EMsoft
use mod_io

IMPLICIT NONE

class(GPUpatterns_T), INTENT(INOUT)     :: self
type(GPU_T), INTENT(INOUT)              :: CL
 !! GPU object with an initialized context and command queue
type(EMsoft_T), INTENT(INOUT)           :: EMsoft
integer(kind=irg), INTENT(IN)           :: npx
 !! semi-edge of the square Lambert master pattern
integer(kind=irg), INTENT(IN)           :: numsx
integer(kind=irg), INTENT(IN)           :: numsy
 !! detector size in pixels
integer(kind=irg), INTENT(IN)           :: nE
 !! number of energy bins
integer(kind=irg), INTENT(IN)           :: Emin
integer(kind=irg), INTENT(IN)           :: Emax
 !! energy bin range to sum over (1-based)
integer(kind=irg), INTENT(IN)           :: Nd
 !! largest number of patterns per batch
real(kind=sgl), INTENT(IN), target      :: mLPNH(-npx:npx,-npx:npx,nE)
real(kind=sgl), INTENT(IN), target      :: mLPSH(-npx:npx,-npx:npx,nE)
real(kind=sgl), INTENT(IN), target      :: accum(nE,numsx,numsy)
real(kind=sgl), INTENT(IN), target      :: rgx(numsx,numsy)
real(kind=sgl), INTENT(IN), target      :: rgy(numsx,numsy)
real(kind=sgl), INTENT(IN), target      :: rgz(numsx,numsy)

type(IO_T)                              :: Message
integer(kind=irg), parameter            :: source_length = 50000
character(len=source_length, KIND=c_char),TARGET :: csource
character(fnlen)                        :: sourcefile
integer(c_size_t), target               :: slength
integer(c_intptr_t)                     :: prog
integer(c_size_t)                       :: nbMP, nbAcc, nbDet, nbQ, nbRaw

if (self%initialized.eqv..TRUE.) call self%GPUpatterns_release_(CL)

self%npx = npx
self%numsx = numsx
self%numsy = numsy
self%nE = nE
self%Emin = Emin
self%Emax = Emax
self%Nd = Nd

! build the program and get the kernel
sourcefile = 'EBSDsim.cl'
call CL%read_source_file(EMsoft, sourcefile, csource, slength)
prog = CL%build_program(csource, slength)
self%kernel = CL%get_kernel(prog, 'EBSDpattern')
call CL%release_program(prog)

! buffer sizes in bytes (4-byte reals)
nbMP  = int(2*npx+1, c_size_t) * int(2*npx+1, c_size_t) * int(nE, c_size_t) * 4_c_size_t
nbAcc = int(nE, c_size_t) * int(numsx, c_size_t) * int(numsy, c_size_t) * 4_c_size_t
nbDet = int(numsx, c_size_t) * int(numsy, c_size_t) * 4_c_size_t
nbQ   = int(Nd, c_size_t) * 16_c_size_t
nbRaw = int(Nd, c_size_t) * nbDet

! constant buffers
self%cl_NH    = CL%create_buffer(CL_MEM_READ_WRITE, nbMP,  'cl_NH')
self%cl_SH    = CL%create_buffer(CL_MEM_READ_WRITE, nbMP,  'cl_SH')
self%cl_accum = CL%create_buffer(CL_MEM_READ_WRITE, nbAcc, 'cl_accum')
self%cl_rgx   = CL%create_buffer(CL_MEM_READ_WRITE, nbDet, 'cl_rgx')
self%cl_rgy   = CL%create_buffer(CL_MEM_READ_WRITE, nbDet, 'cl_rgy')
self%cl_rgz   = CL%create_buffer(CL_MEM_READ_WRITE, nbDet, 'cl_rgz')
call CL%write_buffer(self%cl_NH,    C_LOC(mLPNH), nbMP,  'cl_NH')
call CL%write_buffer(self%cl_SH,    C_LOC(mLPSH), nbMP,  'cl_SH')
call CL%write_buffer(self%cl_accum, C_LOC(accum), nbAcc, 'cl_accum')
call CL%write_buffer(self%cl_rgx,   C_LOC(rgx),   nbDet, 'cl_rgx')
call CL%write_buffer(self%cl_rgy,   C_LOC(rgy),   nbDet, 'cl_rgy')
call CL%write_buffer(self%cl_rgz,   C_LOC(rgz),   nbDet, 'cl_rgz')

! per-batch buffers
self%cl_quats = CL%create_buffer(CL_MEM_READ_WRITE, nbQ,   'cl_quats')
self%cl_raw   = CL%create_buffer(CL_MEM_READ_WRITE, nbRaw, 'cl_raw')

call CL%finish()
self%initialized = .TRUE.

call Message%printMessage(' GPU pattern simulation kernel (EBSDsim.cl) initialized')

end subroutine GPUpatterns_init_

!--------------------------------------------------------------------------
recursive subroutine GPUpatterns_simulate_(self, CL, quats, n, raw)
!DEC$ ATTRIBUTES DLLEXPORT :: GPUpatterns_simulate_
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! simulate a batch of n raw patterns; raw holds the energy-weighted master pattern
  !! intensity per pixel, before minimum subtraction, prefactor and mask

use omp_lib
use mod_io

IMPLICIT NONE

class(GPUpatterns_T), INTENT(INOUT)     :: self
type(GPU_T), INTENT(INOUT)              :: CL
integer(kind=irg), INTENT(IN)           :: n
 !! number of patterns in this batch (n <= Nd)
real(kind=sgl), INTENT(IN), target      :: quats(4,n)
 !! unit quaternions, scalar part first
real(kind=sgl), INTENT(OUT), target     :: raw(self%numsx,self%numsy,n)

type(IO_T)                              :: Message
integer(c_int64_t)                      :: globalsize(2)
integer(c_size_t)                       :: nbQ, nbRaw
integer(kind=irg), target               :: inpx, inumsx, inumsy, inE, iEmin, iEmax
integer(c_intptr_t), target             :: bNH, bSH, bAcc, bX, bY, bZ, bQ, bR
real(kind=dbl)                          :: t0

if (self%initialized.eqv..FALSE.) call Message%printError('mod_GPUpatterns:simulate', 'init must be called first')
if (n.gt.self%Nd) call Message%printError('mod_GPUpatterns:simulate', 'batch is larger than the size passed to init')

nbQ   = int(n, c_size_t) * 16_c_size_t
nbRaw = int(n, c_size_t) * int(self%numsx, c_size_t) * int(self%numsy, c_size_t) * 4_c_size_t

call CL%write_buffer(self%cl_quats, C_LOC(quats), nbQ, 'cl_quats')

! kernel arguments need addressable (target) copies
bNH = self%cl_NH;   bSH = self%cl_SH;  bAcc = self%cl_accum
bX = self%cl_rgx;   bY = self%cl_rgy;  bZ = self%cl_rgz
bQ = self%cl_quats; bR = self%cl_raw
inpx = self%npx;    inumsx = self%numsx;  inumsy = self%numsy
inE = self%nE;      iEmin = self%Emin;    iEmax = self%Emax

call CL%set_kernel_arg(self%kernel,  0, sizeof(bNH),    C_LOC(bNH),    'cl_NH')
call CL%set_kernel_arg(self%kernel,  1, sizeof(bSH),    C_LOC(bSH),    'cl_SH')
call CL%set_kernel_arg(self%kernel,  2, sizeof(bAcc),   C_LOC(bAcc),   'cl_accum')
call CL%set_kernel_arg(self%kernel,  3, sizeof(bX),     C_LOC(bX),     'cl_rgx')
call CL%set_kernel_arg(self%kernel,  4, sizeof(bY),     C_LOC(bY),     'cl_rgy')
call CL%set_kernel_arg(self%kernel,  5, sizeof(bZ),     C_LOC(bZ),     'cl_rgz')
call CL%set_kernel_arg(self%kernel,  6, sizeof(bQ),     C_LOC(bQ),     'cl_quats')
call CL%set_kernel_arg(self%kernel,  7, sizeof(bR),     C_LOC(bR),     'cl_raw')
call CL%set_kernel_arg(self%kernel,  8, sizeof(inpx),   C_LOC(inpx),   'npx')
call CL%set_kernel_arg(self%kernel,  9, sizeof(inumsx), C_LOC(inumsx), 'numsx')
call CL%set_kernel_arg(self%kernel, 10, sizeof(inumsy), C_LOC(inumsy), 'numsy')
call CL%set_kernel_arg(self%kernel, 11, sizeof(inE),    C_LOC(inE),    'nE')
call CL%set_kernel_arg(self%kernel, 12, sizeof(iEmin),  C_LOC(iEmin),  'Emin')
call CL%set_kernel_arg(self%kernel, 13, sizeof(iEmax),  C_LOC(iEmax),  'Emax')

! one work item per pixel per pattern; the local work size is left to the driver
globalsize = (/ int(self%numsx,c_int64_t)*int(self%numsy,c_int64_t), int(n,c_int64_t) /)
call CL%finish()
t0 = omp_get_wtime()
call CL%enqueue_kernel(self%kernel, globalsize, 'EBSDpattern')
call CL%finish()
self%tkernel = omp_get_wtime() - t0

call CL%read_buffer(self%cl_raw, C_LOC(raw), nbRaw, 'cl_raw')

end subroutine GPUpatterns_simulate_

!--------------------------------------------------------------------------
recursive function GPUpatterns_getKernelTime_(self) result(t)
!DEC$ ATTRIBUTES DLLEXPORT :: GPUpatterns_getKernelTime_
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! wall time of the last kernel execution, in seconds

IMPLICIT NONE

class(GPUpatterns_T), INTENT(IN)        :: self
real(kind=dbl)                          :: t

t = self%tkernel

end function GPUpatterns_getKernelTime_

!--------------------------------------------------------------------------
recursive subroutine GPUpatterns_selftest(CL, EMsoft, EBSD, jpar, FZarray, FZcnt, accum, mLPNH, mLPSH, Emin, Emax, &
                                          mask, prefactor, Nd, nthreads)
!DEC$ ATTRIBUTES DLLEXPORT :: GPUpatterns_selftest
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! compare the GPU kernel against CalcEBSDPatternSingleFull for the first batch of
  !! dictionary orientations and time both; called from DIdriver when EMSOFT_GPUSIM=test

use mod_EMsoft
use mod_EBSD
use mod_io
use mod_quaternions
use mod_rotations
use omp_lib

IMPLICIT NONE

type(GPU_T), INTENT(INOUT)              :: CL
type(EMsoft_T), INTENT(INOUT)           :: EMsoft
type(EBSD_T), INTENT(INOUT)             :: EBSD
integer(kind=irg), INTENT(IN)           :: jpar(8)
integer(kind=irg), INTENT(IN)           :: FZcnt
real(kind=sgl), INTENT(IN)              :: FZarray(4,FZcnt)
integer(kind=irg), INTENT(IN)           :: Emin, Emax, Nd, nthreads
real(kind=sgl), INTENT(IN)              :: accum(jpar(6),jpar(2),jpar(3))
real(kind=sgl), INTENT(IN)              :: mLPNH(-jpar(4):jpar(4),-jpar(5):jpar(5),jpar(7))
real(kind=sgl), INTENT(IN)              :: mLPSH(-jpar(4):jpar(4),-jpar(5):jpar(5),jpar(7))
real(kind=sgl), INTENT(IN)              :: mask(jpar(2),jpar(3))
real(kind=dbl), INTENT(IN)              :: prefactor

type(GPUpatterns_T)                     :: GP
type(IO_T)                              :: Message
type(r_T)                               :: ro
type(q_T)                               :: quat
type(Quaternion_T)                      :: qu
integer(kind=irg)                       :: n, pp, irep, numsx, numsy, nbad
integer(kind=irg), parameter            :: nrep = 5
real(kind=sgl), allocatable             :: quats(:,:), raw(:,:,:), cpu(:,:,:), binned(:,:), g(:,:)
real(kind=dbl)                          :: t0, tgpu, tker, tcpu, qd(4)
real(kind=sgl)                          :: mv, ref, d, relmax, relsum
character(fnlen)                        :: str

numsx = jpar(2)
numsy = jpar(3)
n = min(Nd, FZcnt)

allocate(quats(4,n), raw(numsx,numsy,n), cpu(numsx,numsy,n))

do pp = 1, n
  ro = r_T( rdinp = dble(FZarray(1:4,pp)) )
  quat = ro%rq()
  qd = quat%q_copyd()
  quats(1:4,pp) = sngl(qd)
end do

! GPU: one warm-up call, then nrep timed calls
call GP%init(CL, EMsoft, mLPNH, mLPSH, accum, EBSD%det%rgx, EBSD%det%rgy, EBSD%det%rgz, jpar(4), numsx, numsy, &
             jpar(7), Emin, Emax, n)
call GP%simulate(CL, quats, n, raw)
tgpu = 0.D0
tker = 0.D0
do irep = 1, nrep
  t0 = omp_get_wtime()
  call GP%simulate(CL, quats, n, raw)
  tgpu = tgpu + omp_get_wtime() - t0
  tker = tker + GP%getKernelTime()
end do
tgpu = tgpu / dble(nrep)
tker = tker / dble(nrep)

! CPU reference, with the same threading as the dictionary loop
call OMP_SET_NUM_THREADS(nthreads)
t0 = omp_get_wtime()
!$OMP PARALLEL DEFAULT(SHARED) PRIVATE(pp, ro, quat, qu, binned)
allocate(binned(numsx,numsy))
!$OMP DO SCHEDULE(DYNAMIC)
do pp = 1, n
  ro = r_T( rdinp = dble(FZarray(1:4,pp)) )
  quat = ro%rq()
  qu = Quaternion_T( qd = quat%q_copyd() )
  call EBSD%CalcEBSDPatternSingleFull(jpar,qu,accum,mLPNH,mLPSH,EBSD%det%rgx,EBSD%det%rgy,EBSD%det%rgz, &
                                      binned,Emin,Emax,mask,prefactor)
  cpu(:,:,pp) = binned
end do
!$OMP END DO
deallocate(binned)
!$OMP END PARALLEL
tcpu = omp_get_wtime() - t0

! compare, after applying the per-pattern host steps to the GPU result
allocate(g(numsx,numsy))
relmax = 0.0
relsum = 0.0
nbad = 0
do pp = 1, n
  g = raw(:,:,pp)
  mv = minval(g)
  if (mv.lt.0.0) g = g - mv
  g = sngl(prefactor) * g
  g = g * mask
  ref = maxval(abs(cpu(:,:,pp)))
  d = maxval(abs(g - cpu(:,:,pp)))
  if (ref.gt.0.0) then
    relmax = max(relmax, d/ref)
    relsum = relsum + d/ref
    nbad = nbad + count(abs(g - cpu(:,:,pp)).gt.1.0E-3*ref)
  end if
end do

call Message%printMessage(' ')
call Message%printMessage(' ===== GPU pattern simulation self-test =====')
write (str,"(' patterns: ',I6,'   size: ',I4,' x ',I4,'   energy bins: ',I3,' to ',I3,'   CPU threads: ',I3)") &
       n, numsx, numsy, Emin, Emax, nthreads
call Message%printMessage(trim(str))
write (str,"(' largest difference relative to the pattern maximum: ',ES10.3,'   mean over patterns: ',ES10.3)") &
       relmax, relsum/float(n)
call Message%printMessage(trim(str))
write (str,"(' pixels differing by more than 1e-3 of the pattern maximum: ',I10,' of ',I12)") nbad, n*numsx*numsy
call Message%printMessage(trim(str))
write (str,"(' GPU: ',F9.4,' s per batch (kernel only ',F9.4,' s)  -> ',F12.0,' patterns/s')") tgpu, tker, dble(n)/tgpu
call Message%printMessage(trim(str))
write (str,"(' CPU: ',F9.4,' s per batch                          -> ',F12.0,' patterns/s')") tcpu, dble(n)/tcpu
call Message%printMessage(trim(str))
call Message%printMessage(' ')

call GP%release(CL)
deallocate(quats, raw, cpu, g)

end subroutine GPUpatterns_selftest

!--------------------------------------------------------------------------
recursive subroutine GPUpatterns_release_(self, CL)
!DEC$ ATTRIBUTES DLLEXPORT :: GPUpatterns_release_
  !! author: MDG
  !! version: 1.0
  !! date: 12/19/26
  !!
  !! release the kernel and all device buffers

IMPLICIT NONE

class(GPUpatterns_T), INTENT(INOUT)     :: self
type(GPU_T), INTENT(INOUT)              :: CL

if (self%initialized.eqv..FALSE.) return

call CL%release_buffer(self%cl_NH)
call CL%release_buffer(self%cl_SH)
call CL%release_buffer(self%cl_accum)
call CL%release_buffer(self%cl_rgx)
call CL%release_buffer(self%cl_rgy)
call CL%release_buffer(self%cl_rgz)
call CL%release_buffer(self%cl_quats)
call CL%release_buffer(self%cl_raw)
call CL%release_kernel(self%kernel)
self%initialized = .FALSE.

end subroutine GPUpatterns_release_

end module mod_GPUpatterns
