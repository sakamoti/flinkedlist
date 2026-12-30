module old_module_names
  !! uses only the old names of the modules and the types. The interfaces are also used to declare the arguments
  !!
  !! gfortran 15.2 can not pass internal procedures if AddressSanitizer is enabled, so that the procedures passed
  !! to the libraries are module procedures.
  use m_unlimited_polymorphic_linkedlist,only:list_type,node_operator_type,list_comp_func,list_sort_func, &
    list_pred_func,list_apply_proc,obj_show,obj_show_proc
  use m_linkedlist,only:list_t,node_t,node_comp_func,node_pred_func,node_apply_proc
  implicit none

  type,extends(list_type) :: old_named_list_t
    !! type which extends a list by the old name
    integer :: i=0
  end type

  type :: old_shown_t
    !! type which `obj_show` can not show without a procedure
    integer :: i=0
  end type

  type,extends(node_t) :: old_int_node_t
    integer :: i=0
  end type

  contains
    subroutine change_objects_by_old_names(list,comp,func,pred,proc)
      !! 3,1,2,4 to 10,20,30
      type(list_type),intent(inout),target :: list
      procedure(list_comp_func) :: comp
      procedure(list_sort_func) :: func
      procedure(list_pred_func) :: pred
      procedure(list_apply_proc) :: proc
      type(node_operator_type) :: node
      class(*),pointer :: ptr
      call list%sort(func)
      call node%init(list)
      call node%get_ptr(ptr)
      if(int_value(ptr)/=4)call fail("`func` of `sort`")
      call list%sort(comp=comp)
      call list%remove_if(pred,passdata=4)
      call list%apply(proc)
    end subroutine

    subroutine change_nodes_by_old_names(list,comp,pred,proc)
      !! 3,1,2,4 to 10,20,30
      type(list_t),intent(inout) :: list
      procedure(node_comp_func) :: comp
      procedure(node_pred_func) :: pred
      procedure(node_apply_proc) :: proc
      call list%sort(comp=comp)
      call list%remove_if(pred,passdata=4)
      call list%apply(proc)
    end subroutine

    subroutine show_by_old_names(obj,showproc,fid)
      class(*),intent(in) :: obj
      procedure(obj_show_proc) :: showproc
      integer,intent(in) :: fid
      call obj_show(obj,printobj=showproc,fid=fid)
    end subroutine

    subroutine show_type(obj,passdata,fid)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      integer,intent(in),optional :: fid
      select type(obj)
      type is(old_shown_t)
        write(fid,"(i0)")obj%i
      end select
    end subroutine

    integer function int_value(obj)
      class(*),intent(in) :: obj
      int_value=-huge(1)
      select type(obj)
      type is(integer)
        int_value=obj
      type is(old_int_node_t)
        int_value=obj%i
      end select
    end function

    logical function is_less(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_less=int_value(one)<int_value(two)
    end function

    logical function is_equal(obj,passdata)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      is_equal=.false.
      if(present(passdata))is_equal=int_value(obj)==int_value(passdata)
    end function

    subroutine multiply(obj,passdata)
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      select type(obj)
      type is(integer)
        obj=obj*10
      end select
    end subroutine

    logical function is_less_node(one,two,passdata)
      class(node_t),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_less_node=int_value(one)<int_value(two)
    end function

    logical function is_equal_node(node,passdata)
      class(node_t),intent(in) :: node
      class(*),intent(in),optional :: passdata
      is_equal_node=.false.
      if(present(passdata))is_equal_node=int_value(node)==int_value(passdata)
    end function

    subroutine multiply_node(node,passdata)
      class(node_t),intent(inout) :: node
      class(*),intent(in),optional :: passdata
      select type(node)
      type is(old_int_node_t)
        node%i=node%i*10
      end select
    end subroutine

    subroutine fail(label)
      use iso_fortran_env,only:error_unit
      character(len=*),intent(in) :: label
      write(error_unit,*)"FAILED: ",label
      error stop 1
    end subroutine
end module

program test_old_module_names
  !! The old names of the modules and the types must be other names of the new ones, so that programs which use the old
  !! names and the new names can be used together. Stops with a non-zero status on failure.
  !!
  !! Delete this test when the old modules are removed in version 2.0.
  use flinkedlist
  use old_module_names ! it also has the old names
  use iso_fortran_env,only:output_unit
  implicit none
  call test_objects()
  call test_nodes()
  write(output_unit,*)"test_old_module_names: all tests passed"

  contains
    subroutine test_objects()
      type(any_list_t),target :: list
      type(list_type) :: old_list
      type(old_named_list_t) :: extended,extended2
      type(any_iterator_t) :: pos
      type(node_operator_type) :: old_pos
      class(any_list_t),allocatable :: any_list
      class(*),pointer :: ptr
      character(len=10) :: line
      integer :: values(4),i,unit
      values=[3,1,2,4]
      do i=1,size(values)
        call list%push_back(values(i))
      end do
      call change_objects_by_old_names(list,is_less,is_less,is_equal,multiply)
      call check_objects(list)
      old_list=list
      call check_objects(old_list)
      call list%clear()
      list=old_list
      call check_objects(list)
      ! an operator of the old name with a list of the new name
      call old_pos%init(list)
      call old_pos%next()
      pos=old_pos
      call list%erase(pos)
      call pos%get_ptr(ptr)
      if(int_value(ptr)/=30)call fail("operators of the old and the new names")
      ! the dynamic type
      allocate(list_type::any_list)
      if(.not.same_type_as(any_list,list))call fail("dynamic type of the lists")
      ! the parent component of an extended type has the name which was used in `extends`
      extended%i=5
      extended%list_type=old_list
      extended2%list_type=extended%list_type
      call check_objects(extended2%list_type)
      ! show an object
      open(newunit=unit,status="scratch",action="readwrite")
      call show_by_old_names(old_shown_t(7),show_type,unit)
      rewind(unit)
      read(unit,"(a)")line
      close(unit)
      if(adjustl(line)/="7")call fail("obj_show")
    end subroutine

    subroutine check_objects(list)
      type(any_list_t),intent(in) :: list
      class(*),pointer :: ptr
      integer :: i
      if(list%size()/=3)call fail("number of elements")
      do i=1,3
        call list%get_ptr(i,ptr)
        if(int_value(ptr)/=i*10)call fail("value of an element")
      end do
    end subroutine

    subroutine test_nodes()
      type(node_list_t) :: list
      type(list_t) :: old_list
      integer :: values(4),i
      values=[3,1,2,4]
      do i=1,size(values)
        call list%push_back(old_int_node_t(i=values(i)))
      end do
      call change_nodes_by_old_names(list,is_less_node,is_equal_node,multiply_node)
      call check_nodes(list)
      old_list=list
      call check_nodes(old_list)
      call list%clear()
      call list%splice(old_list)
      call check_nodes(list)
      call list%clear()
    end subroutine

    subroutine check_nodes(list)
      type(node_list_t),intent(inout) :: list
      class(node_t),pointer :: ptr
      integer :: i
      if(list%size()/=3)call fail("number of nodes")
      do i=1,3
        call list%get_ptr(i,ptr)
        if(int_value(ptr)/=i*10)call fail("value of a node")
      end do
    end subroutine
end program
