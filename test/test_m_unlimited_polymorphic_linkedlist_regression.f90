program test_m_unlimited_polymorphic_linkedlist_regression
  !! Regression tests for `m_unlimited_polymorphic_linkedlist`.
  !! Stops with a non-zero status on failure.
  use m_unlimited_polymorphic_linkedlist
  use iso_fortran_env
  implicit none

  call append_at_middle()
  call append_at_tail()
  call delete_head_middle_tail()
  call delete_only_element()
  call operate_empty_list()
  call use_listarray()
  call use_listarray_ptr()
  call assign_list()
  call append_list_as_element()
  call append_with_foreign_addloc()
  call move_after_deleting_tail()
  call use_two_operators()
  call get_alloc_repeatedly()
  write(output_unit,*) "test_m_unlimited_polymorphic_linkedlist_regression: all tests passed"

  contains
    subroutine append_at_middle()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1,3])
      call node%init(list)
      call list%append(2,addloc=node)
      call check(list,[1,2,3],"append: addloc points the middle of the list")
      ! the inserted element must be deleted without breaking the list
      call node%next()
      call list%delete(node)
      call check(list,[1,3],"append: delete the element inserted by addloc")
    end subroutine

    subroutine append_at_tail()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1,2])
      call node%init(list)
      call node%tail()
      call list%append(3,addloc=node)
      call check(list,[1,2,3],"append: addloc points the tail of the list")
    end subroutine

    subroutine delete_head_middle_tail()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1,2,3,4,5])
      call node%init(list)
      call list%delete(node)
      call check(list,[2,3,4,5],"delete: head")
      call node%head()
      call node%next()
      call list%delete(node)
      call check(list,[2,4,5],"delete: middle")
      call node%tail()
      call list%delete(node)
      call check(list,[2,4],"delete: tail")
    end subroutine

    subroutine delete_only_element()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1])
      call node%init(list)
      call list%delete(node)
      call check(list,[integer ::],"delete: the only element")
      ! the list must be reusable
      call fill(list,[1,2])
      call check(list,[1,2],"delete: reuse the list after it became empty")
    end subroutine

    subroutine operate_empty_list()
      type(list_type),target :: list,copied
      type(node_operator_type) :: node
      call check(list,[integer ::],"empty list: init")
      call list%showall()
      copied=list
      call check(copied,[integer ::],"empty list: copy")
      if(size(list%listarray())/=0)call fail("empty list: listarray")
      ! an operator initialized with an empty list must be usable after data is added
      call node%init(list)
      call fill(list,[1,2])
      call node%head()
      if(value_of(node)/=1)call fail("empty list: head after append")
      ! copy of an empty list overwrites the existing elements
      list=copied
      call check(list,[integer ::],"empty list: overwrite by an empty list")
    end subroutine

    subroutine use_listarray()
      !! elements of `listarray` are copies. they do not belong to the list
      type(list_type),target :: list
      type(node_operator_type),allocatable :: array(:)
      type(node_operator_type) :: node
      integer :: i
      call fill(list,[1,2,3])
      do i=1,2 ! the array is overwritten
        array=list%listarray()
      end do
      if(size(array)/=3)call fail("listarray: size")
      do i=1,3
        if(value_of(array(i))/=i)call fail("listarray: value")
      end do
      ! copies can not be used to change the list
      call list%delete(array(2))
      call check(list,[1,2,3],"listarray: delete must be refused")
      call list%append(9,addloc=array(1))
      call check(list,[1,2,3],"listarray: append must be refused")
      call array(1)%next()
      if(value_of(array(1))/=1)call fail("listarray: next must not move")
      call set_value(array(1),100)
      call check(list,[1,2,3],"listarray: list is independent of copies")
      node=array(1)
      call set_value(array(1),200)
      if(value_of(node)/=100)call fail("listarray: assignment of a copy")
      ! copies are available after the list is cleared
      call list%delall()
      if(value_of(array(3))/=3)call fail("listarray: copy must be kept after delall")
      ! `head` returns to the list
      call fill(list,[5,6])
      call array(3)%head()
      if(value_of(array(3))/=5)call fail("listarray: head")
    end subroutine

    subroutine use_listarray_ptr()
      !! elements of `listarray_ptr` point the elements of the list
      type(list_type),target :: list
      type(node_operator_type),allocatable :: array(:)
      integer :: i
      call fill(list,[1,2,3,4])
      array=list%listarray_ptr()
      if(size(array)/=4)call fail("listarray_ptr: size")
      do i=1,4
        if(value_of(array(i))/=i)call fail("listarray_ptr: value")
      end do
      call set_value(array(4),40)
      call check(list,[1,2,3,40],"listarray_ptr: change a value")
      call list%append(5,addloc=array(1))
      call check(list,[1,5,2,3,40],"listarray_ptr: append")
      call list%delete(array(3))
      call check(list,[1,5,2,40],"listarray_ptr: delete")
      if(value_of(array(2))/=2)call fail("listarray_ptr: other elements must be kept")
      call list%delete(array(1))
      call check(list,[5,2,40],"listarray_ptr: delete head")
    end subroutine

    subroutine assign_list()
      type(list_type),target :: list,other
      call fill(list,[1,2,3])
      call fill(other,[7,8])
      list=list
      call check(list,[1,2,3],"assignment: to itself")
      other=list
      call check(other,[1,2,3],"assignment: copied list")
      call list%delall()
      call check(other,[1,2,3],"assignment: copied list is independent")
    end subroutine

    subroutine append_list_as_element()
      type(list_type),target :: list,inner
      type(node_operator_type) :: node
      type(node_operator_type),allocatable :: array(:)
      class(*),allocatable :: var
      call fill(inner,[1,2,3])
      call list%append(inner)
      call list%append(list) ! list of list of list
      call check(inner,[1,2,3],"nested list: original")
      call node%init(list)
      call node%next()
      call node%get_alloc(var)
      array=list%listarray()
      call list%delall()
      call check(inner,[1,2,3],"nested list: original is kept after delall")
      select type(var)
      type is(list_type)
        call check(var,[1,2,3],"nested list: get_alloc")
      class default
        call fail("nested list: type")
      end select
      deallocate(var)
      call array(2)%get_alloc(var)
      select type(var)
      type is(list_type)
        call check(var,[1,2,3],"nested list: listarray")
      class default
        call fail("nested list: type of listarray")
      end select
    end subroutine

    subroutine append_with_foreign_addloc()
      type(list_type),target :: list,other
      type(node_operator_type) :: node
      call fill(list,[1])
      call fill(other,[2])
      call node%init(other)
      call list%append(3,addloc=node)
      call check(list,[1],"append: addloc of another list")
      call check(other,[2],"append: list which addloc points")
    end subroutine

    subroutine move_after_deleting_tail()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1,2,3,4])
      call node%init(list)
      call node%tail()
      call list%delete(node)
      if(.not.is_null(node))call fail("delete tail: no element must be pointed")
      call list%delete(node) ! nothing is deleted
      call check(list,[1,2,3],"delete tail: only one element is deleted")
      call node%prev()
      if(value_of(node)/=3)call fail("delete tail: prev")
      call list%delete(node)
      call node%next()
      if(value_of(node)/=2)call fail("delete tail: next")
      ! an operator initialized with an empty list
      call list%delall()
      call node%init(list)
      call fill(list,[1,2,3])
      call node%next()
      if(value_of(node)/=1)call fail("init with an empty list: next")
    end subroutine

    subroutine use_two_operators()
      type(list_type),target :: list
      type(node_operator_type) :: node,other
      call fill(list,[1,2,3,4])
      call node%init(list)
      call other%init(list)
      call other%next()
      ! an operator is available if its element is alive
      call list%delete(node)
      if(value_of(other)/=2)call fail("two operators: element is alive")
      call other%next()
      if(value_of(other)/=3)call fail("two operators: move")
      call other%prev()
      ! element 2, which `other` points, is deleted
      call list%delete(node)
      if(.not.is_null(other))call fail("two operators: element was deleted")
      call other%next()
      if(.not.is_null(other))call fail("two operators: must not move from a deleted element")
      call list%delete(other)
      call list%append(9,addloc=other)
      call check(list,[3,4],"two operators: list must not be changed")
      call other%tail()
      if(value_of(other)/=4)call fail("two operators: tail")
      ! all elements are deleted
      call list%delall()
      if(.not.is_null(other))call fail("two operators: delall")
      call fill(list,[5,6])
      if(.not.is_null(other))call fail("two operators: refilled list")
      call other%head()
      if(value_of(other)/=5)call fail("two operators: head")
    end subroutine

    subroutine get_alloc_repeatedly()
      type(list_type),target :: list
      type(node_operator_type) :: node
      class(*),allocatable :: var
      integer :: i
      call list%append("abc")
      call list%append(2)
      call list%append(1)
      call node%init(list)
      do i=1,3
        call node%get_alloc(var)
        select type(var)
        type is(integer)
          if(var/=i)call fail("get_alloc: integer")
        type is(character(len=*))
          if(i/=3.or.var/="abc")call fail("get_alloc: character")
        end select
        call node%next()
      end do
      call list%delall()
      call node%get_alloc(var)
      if(allocated(var))call fail("get_alloc: must not be allocated if there is no element")
    end subroutine

    logical function is_null(node)
      type(node_operator_type),intent(in) :: node
      class(*),pointer :: ptr
      call node%get_ptr(ptr)
      is_null=.not.associated(ptr)
    end function

    subroutine set_value(node,val)
      type(node_operator_type),intent(in) :: node
      integer,intent(in) :: val
      class(*),pointer :: ptr
      call node%get_ptr(ptr)
      select type(ptr)
      type is(integer)
        ptr=val
      end select
    end subroutine

    subroutine fill(list,values)
      !! `append` adds data to the head position, so that values are added in reverse order
      type(list_type),intent(inout) :: list
      integer,intent(in) :: values(:)
      integer :: i
      do i=size(values),1,-1
        call list%append(values(i))
      end do
    end subroutine

    subroutine check(list,expected,label)
      !! check the number of elements and the values in both directions
      !! (`expected` must consist of distinct values, since `next` and `prev` stay at the end)
      type(list_type),intent(in),target :: list
      integer,intent(in) :: expected(:)
      character(len=*),intent(in) :: label
      type(node_operator_type) :: node
      class(*),pointer :: ptr
      integer :: i
      if(list%count()/=size(expected))call fail(label//" (number of elements)")
      call node%init(list)
      if(size(expected)==0)then
        call node%get_ptr(ptr)
        if(associated(ptr))call fail(label//" (list is not empty)")
        return
      end if
      do i=1,size(expected)
        if(value_of(node)/=expected(i))call fail(label//" (head to tail)")
        call node%next()
      end do
      call node%tail()
      do i=size(expected),1,-1
        if(value_of(node)/=expected(i))call fail(label//" (tail to head)")
        call node%prev()
      end do
    end subroutine

    integer function value_of(node)
      !! value of the element, or -huge(1) if it is not an integer
      type(node_operator_type),intent(in) :: node
      class(*),pointer :: ptr
      value_of=-huge(1)
      call node%get_ptr(ptr)
      if(.not.associated(ptr))return
      select type(ptr)
      type is(integer)
        value_of=ptr
      end select
    end function

    subroutine fail(label)
      character(len=*),intent(in) :: label
      write(error_unit,*)"FAILED: ",label
      error stop 1
    end subroutine
end program
