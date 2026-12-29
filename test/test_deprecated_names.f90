program test_deprecated_names
  !! The deprecated names must be removed in version 2.0. Stops with a non-zero status if `fpm.toml` has version 2.0
  !! or later, and the word "deprecated" is still in the library or the README.
  !!
  !! Every line which must be changed at that time has the word in its comment. After that, delete this test.
  use iso_fortran_env,only:output_unit,error_unit
  implicit none
  character(len=*),parameter :: files(3)=[character(len=48) :: &
    "src/m_linkedlist.f90","src/m_unlimited_polymorphic_linkedlist.f90","README.md"]
  integer :: major,n_found,i
  call read_major_version(major)
  n_found=0
  if(major>=2)then
    do i=1,size(files)
      call find_deprecated(trim(files(i)),n_found)
    end do
  end if
  if(n_found>0)then
    write(error_unit,*)"FAILED: remove the deprecated names in version 2.0"
    error stop 1
  end if
  write(output_unit,*)"test_deprecated_names: all tests passed"

  contains
    subroutine read_major_version(major)
      !! read the version from `fpm.toml`. `fpm test` is executed in the folder which has it
      integer,intent(out) :: major
      character(len=200) :: line
      integer :: unit,ios,first,last
      major=0
      open(newunit=unit,file="fpm.toml",status="old",action="read",iostat=ios)
      if(ios/=0)then
        write(output_unit,*)"test_deprecated_names: skipped, since there is no fpm.toml here"
        stop
      end if
      do
        read(unit,"(a)",iostat=ios)line
        if(ios/=0)exit
        if(index(adjustl(line),"version")/=1)cycle
        first=index(line,'"')+1
        last=first+index(line(first:),".")-2
        if(first>1.and.last>=first)read(line(first:last),*,iostat=ios)major
        exit
      end do
      close(unit)
      if(major>=1)return
      write(error_unit,*)"FAILED: the version can not be read from fpm.toml"
      error stop 1
    end subroutine

    subroutine find_deprecated(file,n_found)
      !! show the lines which have the word
      character(len=*),intent(in) :: file
      integer,intent(inout) :: n_found
      character(len=2000) :: line
      integer :: unit,ios,n
      open(newunit=unit,file=file,status="old",action="read",iostat=ios)
      if(ios/=0)then
        write(error_unit,*)"FAILED: can not open ",file
        error stop 1
      end if
      n=0
      do
        read(unit,"(a)",iostat=ios)line
        if(ios/=0)exit
        n=n+1
        if(index(line,"deprecated")==0)cycle
        n_found=n_found+1
        write(error_unit,"(a,':',i0,': ',a)")file,n,trim(adjustl(line))
      end do
      close(unit)
    end subroutine
end program
