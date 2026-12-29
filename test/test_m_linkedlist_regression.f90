module linkedlist_regression_types
    !! types for the regression tests of `m_linkedlist`
    use m_linkedlist
    implicit none
    public

    type,extends(node_t) :: page_t
        character(len=:),allocatable :: link
        integer :: unlink = 0
    end type

    type,extends(list_t) :: named_list_t
        !! this only needs to be compiled
        integer :: copy = 0
        integer :: unlink = 0
    end type

    type,extends(node_t) :: tree_t
        type(list_t) :: children
    contains
        final :: tree_final
    end type

    integer :: n_finalized = 0

  contains
    recursive subroutine tree_final(self)
        type(tree_t),intent(inout) :: self
        call self%children%clear()
        n_finalized = n_finalized + 1
    end subroutine
end module

program test_m_linkedlist_regression
    !! Regression tests for `m_linkedlist`. Stops with a non-zero status on failure.
    use m_linkedlist
    use mynode
    use linkedlist_regression_types
    use iso_fortran_env
    implicit none

    call extend_nonempty_with_nonempty()
    call extend_empty_with_nonempty()
    call extend_with_empty()
    call modify_after_extend()
    call append_copied_node()
    call assign_whole_node()
    call assign_node_to_variable()
    call assign_node_array()
    call extend_by_itself()
    call assign_list()
    call assign_list_array()
    call use_component_named_link()
    call clear_tree()
    call pop_nodes()
    call remove_current_node()
    call get_out_of_range()
    call status_without_current_node()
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

    subroutine assign_whole_node()
      !! assignment to a node in a list must change its value only
      type(list_t) :: list
      type(i32node_t) :: node
      integer :: i, values(4)
      values = [1,2,3,4]
      call fill(list, values)
      do i=1,4
        values(i) = 10*i
        node%idx = values(i)
        call set_node(list, i, node)
        call check(list, values, "assign node: every position")
      end do
      call set_node(list, 2, i32node_factory(5))
      call check(list, [10,5,30,40], "assign node: function result")
      call copy_node_in_list(list, from=4, to=1)
      call check(list, [40,5,30,40], "assign node: node in the same list")
      call list%remove(2)
      call list%insert(1, i32node_factory(6))
      call check(list, [6,40,30,40], "assign node: insert and remove after assignment")
      call list%clear()
    end subroutine

    subroutine assign_node_to_variable()
      !! a variable copied from a node in a list must not be linked to the list
      type(list_t) :: list, other
      type(i32node_t) :: node
      class(node_t), pointer :: node_ptr
      call fill(list, [1,2,3])
      call list%get_nodeclass(2, node_ptr)
      select type(node_ptr)
      type is(i32node_t)
        node = node_ptr
      end select
      call other%append(node)
      call list%clear()
      call check(other, [2], "assign node: variable copied from a list")
      call other%clear()
    end subroutine

    subroutine assign_node_array()
      !! gfortran 15.2 fails to compile this if the assignment of links is elemental
      type(list_t) :: list
      type(i32node_t) :: node, nodes(3), copied(3)
      integer :: i
      node%idx = 7
      nodes = node
      nodes(2)%idx = 8
      copied = nodes
      do i=1,3
        call list%append(copied(i))
      end do
      call check(list, [7,8,7], "assign node: array")
      call list%clear()
    end subroutine

    subroutine set_node(list, loc, node)
      class(list_t), intent(inout) :: list
      integer, intent(in) :: loc
      type(i32node_t), intent(in) :: node
      class(node_t), pointer :: node_ptr
      call list%get_nodeclass(loc, node_ptr)
      select type(node_ptr)
      type is(i32node_t)
        node_ptr = node
      end select
    end subroutine

    subroutine copy_node_in_list(list, from, to)
      class(list_t), intent(inout) :: list
      integer, intent(in) :: from, to
      class(node_t), pointer :: node_ptr
      call list%get_nodeclass(from, node_ptr)
      select type(node_ptr)
      type is(i32node_t)
        call set_node(list, to, node_ptr)
      end select
    end subroutine

    subroutine extend_by_itself()
      type(list_t) :: list
      call fill(list, [1,2,3])
      call list%extend(list)
      call check(list, [1,2,3], "extend: by itself")
      call list%clear()
    end subroutine

    subroutine assign_list()
      type(list_t) :: list, other
      call fill(list, [1,2,3])
      call fill(other, [7,8])
      other = list
      call check(other, [1,2,3], "assignment: copied list")
      call other%append(i32node_factory(4))
      call list%remove(1)
      call check(list, [2,3], "assignment: original list is independent")
      call check(other, [1,2,3,4], "assignment: copied list is independent")
      list = list
      call check(list, [2,3], "assignment: to itself")
      call list%clear()
      call check(other, [1,2,3,4], "assignment: copied list is kept after clear")
      other = list
      call check(other, [integer ::], "assignment: empty list")
    end subroutine

    subroutine assign_list_array()
      type(list_t) :: lists(2), others(2)
      integer :: i
      call fill(lists(1), [1,2,3])
      call fill(others(2), [9])
      others = lists
      call others(1)%append(i32node_factory(4))
      call check(lists(1), [1,2,3], "assignment: original array is independent")
      call check(others(1), [1,2,3,4], "assignment: copied array")
      call check(others(2), [integer ::], "assignment: empty list in an array")
      do i=1,2
        call lists(i)%clear()
      end do
      call check(others(1), [1,2,3,4], "assignment: copied array is kept after clear")
      call others(1)%clear()
    end subroutine

    subroutine use_component_named_link()
      !! private names in the library must not collide with the names in extended types
      type(list_t) :: list
      type(page_t) :: page
      class(node_t), pointer :: node_ptr
      page%link = "page1"
      page%unlink = 1
      call list%append(page)
      call list%append(page)
      call list%get_nodeclass(2, node_ptr)
      select type(node_ptr)
      type is(page_t)
        if(node_ptr%link /= "page1") call fail("names: component named link")
      class default
        call fail("names: type")
      end select
      call list%clear()
    end subroutine

    subroutine clear_tree()
      !! the finalizer of a node clears another list. This needs `-fcheck=all` to be detected
      type(list_t) :: list
      class(node_t), pointer :: node_ptr
      type(tree_t) :: tree
      integer :: i
      n_finalized = 0
      do i=1,2
        ! append a node with an empty list first, since `append` does not copy the inner list
        call list%append(tree)
        call list%get_nodeclass(i, node_ptr)
        select type(node_ptr)
        type is(tree_t)
          call node_ptr%children%append(tree)
          call node_ptr%children%append(tree)
        end select
      end do
      call list%remove(1)
      if(n_finalized /= 3) call fail("tree: remove")
      call list%clear()
      if(n_finalized /= 6) call fail("tree: clear")
    end subroutine

    subroutine pop_nodes()
      type(list_t) :: list
      class(node_t), pointer :: node_ptr
      call fill(list, [1,2,3])
      call list%set_current_node_to_head()
      call pop_and_check(list, .true., 1, "pop_head: 3 nodes")
      if(current_value(list) /= 2) call fail("pop_head: current node must move to the next")
      call pop_and_check(list, .false., 3, "pop_tail: 2 nodes")
      if(current_value(list) /= 2) call fail("pop_tail: current node must be kept")
      call check(list, [2], "pop: 1 node is left")
      call list%set_current_node_to_tail()
      call pop_and_check(list, .false., 2, "pop_tail: 1 node")
      if(.not.list%is_current_node_null()) call fail("pop_tail: current node must be null")
      call check(list, [integer ::], "pop: list becomes empty")
      ! node_ptr must not keep the previous value
      allocate(node_ptr, source=i32node_factory(9))
      call replace_and_check_null(list, node_ptr, .true., "pop_head: empty list")
      allocate(node_ptr, source=i32node_factory(9))
      call replace_and_check_null(list, node_ptr, .false., "pop_tail: empty list")
      call fill(list, [1,2])
      call check(list, [1,2], "pop: reuse the list after it became empty")
      call list%clear()
    end subroutine

    subroutine pop_and_check(list, is_head, expected, label)
      class(list_t), intent(inout) :: list
      logical, intent(in) :: is_head
      integer, intent(in) :: expected
      character(len=*), intent(in) :: label
      class(node_t), pointer :: node_ptr
      if(is_head)then
        call list%pop_head(node_ptr)
      else
        call list%pop_tail(node_ptr)
      end if
      if(node_value(node_ptr) /= expected) call fail(label)
      deallocate(node_ptr)
    end subroutine

    subroutine replace_and_check_null(list, node_ptr, is_head, label)
      class(list_t), intent(inout) :: list
      class(node_t), pointer, intent(inout) :: node_ptr
      logical, intent(in) :: is_head
      character(len=*), intent(in) :: label
      class(node_t), pointer :: previous
      previous => node_ptr
      if(is_head)then
        call list%pop_head(node_ptr)
      else
        call list%pop_tail(node_ptr)
      end if
      if(associated(node_ptr)) call fail(label)
      deallocate(previous)
    end subroutine

    subroutine remove_current_node()
      type(list_t) :: list
      call fill(list, [1,2,3,4])
      call list%set_current_node_to_head()
      call list%remove(1)
      if(current_value(list) /= 2) call fail("remove: head is the current node")
      call list%next()
      call list%remove(2)
      if(current_value(list) /= 4) call fail("remove: middle is the current node")
      call list%remove(1)
      if(current_value(list) /= 4) call fail("remove: another node is the current node")
      call list%remove(1)
      if(.not.list%is_current_node_null()) call fail("remove: tail is the current node")
      call check(list, [integer ::], "remove: list becomes empty")
    end subroutine

    subroutine get_out_of_range()
      type(list_t) :: list
      class(node_t), pointer :: node_ptr
      class(node_t), allocatable :: node
      integer, parameter :: loc(5) = [-1,0,1,4,5]
      integer :: i
      do i=1,size(loc)
        if(i==4) call fill(list, [1,2,3]) ! the list is empty when i<=3
        if(allocated(node)) deallocate(node)
        allocate(node, source=i32node_factory(9))
        call list%get_nodeclass(loc(i), node_ptr)
        call list%get_nodeclass(loc(i), node)
        if(associated(node_ptr)) call fail("get_nodeclass: pointer must be null")
        if(allocated(node)) call fail("get_nodeclass: must not be allocated")
      end do
      call list%get_nodeclass(0, node_ptr)
      if(associated(node_ptr)) call fail("get_nodeclass: 0 of a non-empty list")
      do i=1,3
        call list%get_nodeclass(i, node_ptr)
        if(node_value(node_ptr) /= i) call fail("get_nodeclass: in range")
      end do
      call list%clear()
    end subroutine

    subroutine status_without_current_node()
      type(list_t) :: list
      integer :: status
      status = 0
      call list%next(status)
      if(status == 0) call fail("next: status without current node")
      status = 0
      call list%before(status)
      if(status == 0) call fail("before: status without current node")
      call fill(list, [1,2])
      call list%set_current_node_to_head()
      call list%next(status)
      if(status /= 0) call fail("next: status of a normal move")
      call list%next(status)
      if(status == 0) call fail("next: status at the tail")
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
