program test_m_linkedlist_regression
    !! Regression tests for `m_linkedlist`. Stops with a non-zero status on failure.
    use m_linkedlist
    use mynode
    use iso_fortran_env
    implicit none

    call extend_nonempty_with_nonempty()
    call extend_empty_with_nonempty()
    call extend_with_empty()
    call modify_after_extend()
    call append_copied_node()
    write(output_unit,*) "test_m_linkedlist_regression: all tests passed"

  contains
    subroutine extend_nonempty_with_nonempty()
      type(list_t) :: list, other
      call fill(list, [1,2,3])
      call fill(other, [4,5,6])
      call list%extend(other)
      call check(list, [1,2,3,4,5,6], "extend: non-empty with non-empty")
      call check(other, [integer ::], "extend: source list becomes empty")
      call list%clear()
      call check(list, [integer ::], "extend: clear after extend")
    end subroutine

    subroutine extend_empty_with_nonempty()
      type(list_t) :: list, other
      call fill(other, [1,2,3])
      call list%extend(other)
      call check(list, [1,2,3], "extend: empty with non-empty")
      call list%clear()
    end subroutine

    subroutine extend_with_empty()
      type(list_t) :: list, other
      call fill(list, [1,2,3])
      call list%extend(other)
      call check(list, [1,2,3], "extend: non-empty with empty")
      call list%clear()
    end subroutine

    subroutine modify_after_extend()
      !! operations which depend on the number of nodes and on the backward links
      type(list_t) :: list, other
      class(node_t), pointer :: node_ptr
      call fill(list, [1,2,3])
      call fill(other, [4,5,6])
      call list%extend(other)
      call list%remove(4)
      call check(list, [1,2,3,5,6], "extend: remove the first joined node")
      call list%insert(5, i32node_factory(7))
      call check(list, [1,2,3,5,7,6], "extend: insert into the joined part")
      call list%pop_tail(node_ptr)
      deallocate(node_ptr)
      call check(list, [1,2,3,5,7], "extend: pop_tail")
      call list%clear()
    end subroutine

    subroutine append_copied_node()
      !! a node copied out of a list must not bring the links of the original list
      type(list_t) :: list, other
      class(node_t), allocatable :: node
      integer :: i
      call fill(list, [1,2,3])
      do i=1,3
        call list%get_nodeclass(i, node)
        call other%append(node)
        call check(other, [i], "append: copied node to an empty list")
        call other%clear()
        call check(list, [1,2,3], "append: original list is kept after clear")
      end do
      call list%get_nodeclass(2, node)
      call list%append(node)
      call check(list, [1,2,3,2], "append: copied node to a non-empty list")
      call list%clear()
    end subroutine

    subroutine fill(list, values)
      class(list_t), intent(inout) :: list
      integer, intent(in) :: values(:)
      integer :: i
      do i=1,size(values)
        call list%append(i32node_factory(values(i)))
      end do
    end subroutine

    subroutine check(list, expected, label)
      !! check the number of nodes and the values in both directions
      class(list_t), intent(inout) :: list
      integer, intent(in) :: expected(:)
      character(len=*), intent(in) :: label
      integer :: i
      if(list%entries() /= size(expected)) call fail(label//" (number of entries)")
      call list%set_current_node_to_head()
      do i=1,size(expected)
        if(current_value(list) /= expected(i)) call fail(label//" (head to tail)")
        call list%next()
      end do
      if(.not.list%is_current_node_null()) call fail(label//" (too many nodes, head to tail)")
      call list%set_current_node_to_tail()
      do i=size(expected),1,-1
        if(current_value(list) /= expected(i)) call fail(label//" (tail to head)")
        call list%before()
      end do
      if(.not.list%is_current_node_null()) call fail(label//" (too many nodes, tail to head)")
    end subroutine

    integer function current_value(list)
      !! value of the current node, or -huge(1) if there is no current node
      class(list_t), intent(inout) :: list
      class(node_t), pointer :: node_ptr
      call list%get_current_nodeclass(node_ptr)
      current_value = node_value(node_ptr)
    end function

    integer function node_value(node_ptr)
      !! value of the node, or -huge(1) if the pointer is null
      class(node_t), pointer, intent(in) :: node_ptr
      node_value = -huge(1)
      if(.not.associated(node_ptr)) return
      select type(node_ptr)
      type is(i32node_t)
        node_value = node_ptr%idx
      end select
    end function

    subroutine fail(label)
      character(len=*), intent(in) :: label
      write(error_unit,*) "FAILED: ", label
      error stop 1
    end subroutine
end program
