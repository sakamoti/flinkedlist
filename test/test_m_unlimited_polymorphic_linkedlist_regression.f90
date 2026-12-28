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
