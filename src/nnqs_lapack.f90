module nnqs_lapack
  !-------------------------------------------------------------------------------------------------------------------
  !! An interface to the LAPACK routines the program uses, through the standard Fortran 77 interface that every LAPACK
  !! provides: reference LAPACK, OpenBLAS, Intel MKL and Apple Accelerate.
  !!
  !! `ppsv` solves A x = b for a symmetric or Hermitian positive definite matrix A held in packed storage, or A X = B with
  !! several right-hand sides as the columns of B, for which A is factorized once. It stops the
  !! program if LAPACK reports an error or a matrix that is not positive definite. Unlike LAPACK's expert driver ppsvx, it
  !! doesn't estimate the condition number of A or refine x. The program doesn't need either, because the shift it adds to
  !! the diagonal of every matrix bounds the condition number.
  !-------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, only: sp=>real32
  implicit none (type,external)
  private

  public :: ppsv

  interface ppsv
    module procedure :: ppsv_real, ppsv_complex, ppsv_complex_columns
  end interface

  interface
    pure subroutine sppsv(uplo, n, nrhs, ap, b, ldb, info)
      import :: sp
      implicit none
      character, intent(in)    :: uplo
      integer,   intent(in)    :: n, nrhs, ldb
      real(sp),  intent(inout) :: ap(*), b(ldb,*)
      integer,   intent(out)   :: info
    end subroutine sppsv

    pure subroutine cppsv(uplo, n, nrhs, ap, b, ldb, info)
      import :: sp
      implicit none
      character,   intent(in)    :: uplo
      integer,     intent(in)    :: n, nrhs, ldb
      complex(sp), intent(inout) :: ap(*), b(ldb,*)
      integer,     intent(out)   :: info
    end subroutine cppsv
  end interface

  contains !!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  pure subroutine ppsv_real(AP, x, uplo)
    real(sp),  contiguous, intent(inout) :: AP(:)                            !! Packed matrix, its Cholesky factor on return
    real(sp),  contiguous, intent(inout) :: x(:)                                    !! Right-hand side, solution on return
    character, intent(in) :: uplo                                                    !! Triangle held in AP ('U' or 'L')

    integer :: info

    call sppsv(uplo, size(x), 1, AP, x, size(x), info)
    call check_info(info)
  end subroutine ppsv_real

  pure subroutine ppsv_complex(AP, x, uplo)
    complex(sp), contiguous, intent(inout) :: AP(:)                          !! Packed matrix, its Cholesky factor on return
    complex(sp), contiguous, intent(inout) :: x(:)                                  !! Right-hand side, solution on return
    character,   intent(in) :: uplo                                                  !! Triangle held in AP ('U' or 'L')

    integer :: info

    call cppsv(uplo, size(x), 1, AP, x, size(x), info)
    call check_info(info)
  end subroutine ppsv_complex

  pure subroutine ppsv_complex_columns(AP, x, uplo)
    complex(sp), contiguous, intent(inout) :: AP(:)                          !! Packed matrix, its Cholesky factor on return
    complex(sp), contiguous, intent(inout) :: x(:,:)                 !! Right-hand sides as columns, solutions on return
    character,   intent(in) :: uplo                                                  !! Triangle held in AP ('U' or 'L')

    integer :: info

    call cppsv(uplo, size(x,1), size(x,2), AP, x, size(x,1), info)
    call check_info(info)
  end subroutine ppsv_complex_columns

  pure subroutine check_info(info)
    integer, intent(in) :: info

    if ( info < 0 ) then
      error stop 'FATAL: ppsv passed an invalid argument to LAPACK.'
    else if ( info > 0 ) then
      error stop 'FATAL: ppsv was given a matrix that is not positive definite.'
    end if
  end subroutine check_info

end module nnqs_lapack
