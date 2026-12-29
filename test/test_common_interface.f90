module common_interface_nodes
  !! the common operations with `m_linkedlist`
  !!
  !! gfortran 15.2 can not pass internal procedures if AddressSanitizer is enabled, so that the procedures passed
  !! to the libraries are module procedures.
  use m_linkedlist
  use iso_fortran_env,only:error_unit
  implicit none
  private
  public test_nodes
  type,extends(node_t) :: int_node_t
    integer :: i=0
  end type

  contains
    subroutine test_nodes()
      character(len=*),parameter :: name="m_linkedlist"
      type(list_t) :: list,other,third
      class(node_t),pointer :: ptr,other_ptr
      class(node_t),allocatable :: copy
      integer :: i
      associate(pos=>list)
        include "common_interface.inc"
      end associate
      contains
        subroutine check_order(expected)
          integer,intent(in) :: expected(:)
          integer :: k
          if(list%size()/=size(expected))call fail(name//": number of elements")
          call list%head()
          do k=1,size(expected)
            call list%get_ptr(ptr)
            if(value(ptr)/=expected(k))call fail(name//": order of elements")
            call list%next()
          end do
        end subroutine
    end subroutine

    function item(i)result(node)
      integer,intent(in) :: i
      type(int_node_t) :: node
      node%i=i
    end function

    integer function value(node)
      class(node_t),intent(in) :: node
      value=-huge(1)
      select type(node)
      type is(int_node_t)
        value=node%i
      end select
    end function

    logical function is_less(one,two,passdata)
      class(node_t),intent(in) :: one,two
      class(*),intent(in),optional :: passdata !! TRUE to reverse the order
      is_less=value(one)<value(two)
      if(.not.present(passdata))return
      select type(passdata)
      type is(logical)
        if(passdata)is_less=value(two)<value(one)
      end select
    end function

    logical function is_multiple(node,passdata)
      class(node_t),intent(in) :: node
      class(*),intent(in),optional :: passdata !! divisor. The default is 2
      integer :: divisor
      divisor=2
      if(present(passdata))then
        select type(passdata)
        type is(integer)
          divisor=passdata
        end select
      end if
      is_multiple=mod(value(node),divisor)==0
    end function

    subroutine add_value(node,passdata)
      class(node_t),intent(inout) :: node
      class(*),intent(in),optional :: passdata
      integer :: val
      val=1
      if(present(passdata))then
        select type(passdata)
        type is(integer)
          val=passdata
        end select
      end if
      select type(node)
      type is(int_node_t)
        node%i=node%i+val
      end select
    end subroutine

    subroutine fail(label)
      character(len=*),intent(in) :: label
      write(error_unit,*)"FAILED: ",label
      error stop 1
    end subroutine
end module

module common_interface_objects
  !! the common operations with `m_unlimited_polymorphic_linkedlist`
  use m_unlimited_polymorphic_linkedlist
  use iso_fortran_env,only:error_unit
  implicit none
  private
  public test_objects

  contains
    subroutine test_objects()
      character(len=*),parameter :: name="m_unlimited_polymorphic_linkedlist"
      type(list_type),target :: list,other,third
      type(node_operator_type) :: pos
      class(*),pointer :: ptr,other_ptr
      class(*),allocatable :: copy
      integer :: i
      call pos%init(list)
      include "common_interface.inc"
      contains
        subroutine check_order(expected)
          integer,intent(in) :: expected(:)
          integer :: k
          if(list%size()/=size(expected))call fail(name//": number of elements")
          call pos%head()
          do k=1,size(expected)
            call pos%get_ptr(ptr)
            if(value(ptr)/=expected(k))call fail(name//": order of elements")
            call pos%next()
          end do
        end subroutine
    end subroutine

    integer function item(i)
      integer,intent(in) :: i
      item=i
    end function

    integer function value(obj)
      class(*),intent(in) :: obj
      value=-huge(1)
      select type(obj)
      type is(integer)
        value=obj
      end select
    end function

    logical function is_less(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata !! TRUE to reverse the order
      is_less=value(one)<value(two)
      if(.not.present(passdata))return
      select type(passdata)
      type is(logical)
        if(passdata)is_less=value(two)<value(one)
      end select
    end function

    logical function is_multiple(obj,passdata)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata !! divisor. The default is 2
      integer :: divisor
      divisor=2
      if(present(passdata))then
        select type(passdata)
        type is(integer)
          divisor=passdata
        end select
      end if
      is_multiple=mod(value(obj),divisor)==0
    end function

    subroutine add_value(obj,passdata)
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      integer :: val
      val=1
      if(present(passdata))then
        select type(passdata)
        type is(integer)
          val=passdata
        end select
      end if
      select type(obj)
      type is(integer)
        obj=obj+val
      end select
    end subroutine

    subroutine fail(label)
      character(len=*),intent(in) :: label
      write(error_unit,*)"FAILED: ",label
      error stop 1
    end subroutine
end module

program test_common_interface
  !! Both modules must have the same names for the same operations. Stops with a non-zero status on failure.
  use common_interface_nodes
  use common_interface_objects
  use iso_fortran_env,only:output_unit
  implicit none
  call test_nodes()
  call test_objects()
  write(output_unit,*)"test_common_interface: all tests passed"
end program
