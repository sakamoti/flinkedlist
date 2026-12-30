module linkedlist_regression_types
    !! types for the regression tests of `node_list_t`
    use flinkedlist
    use iso_fortran_env, only : int64
    implicit none
    public

    type,extends(node_t) :: i32node_t
        integer :: idx = 0
    end type

    type,extends(node_t) :: page_t
        character(len=:),allocatable :: link
        integer :: unlink = 0
    end type

    type,extends(node_list_t) :: named_list_t
        !! this only needs to be compiled
        integer :: copy = 0
        integer :: unlink = 0
    end type

    type,extends(node_t) :: tree_t
        type(node_list_t) :: children
    contains
        final :: tree_final
    end type

    type,extends(node_t) :: branch_t
        !! no finalizer, so that a copy which shares the inner list can be deallocated
        type(node_list_t) :: children
    end type

    type,extends(node_t) :: remover_t
        !! the finalizer removes a node of another list
        type(node_list_t),pointer :: other => null()
    contains
        final :: remover_final
    end type

    type,extends(node_t) :: watcher_t
        !! the finalizer looks at the list which has this node
        type(node_list_t),pointer :: list => null()
    contains
        final :: watcher_final
    end type

    type,extends(node_t) :: getter_t
        !! the finalizer gets copies of the nodes of another list
        logical :: is_active = .false.
    contains
        final :: getter_final
    end type

    integer :: n_applied = 0
    integer :: n_compared = 0
    type(node_list_t),pointer :: changed_list => null() !! list which is changed by the procedures for `sort` and `apply`
    integer :: n_finalized = 0
    integer(int64) :: n_entries = 0

  contains
    function i32node_factory(idx) result(node)
        ! not `class(i32node_t), allocatable`, since gfortran 15.2 does not deallocate such a result
        integer,intent(in) :: idx
        type(i32node_t) :: node
        node%idx = idx
    end function

    recursive subroutine tree_final(self)
        type(tree_t),intent(inout) :: self
        call self%children%clear()
        n_finalized = n_finalized + 1
    end subroutine

    recursive subroutine remover_final(self)
        type(remover_t),intent(inout) :: self
        if(associated(self%other)) call self%other%remove(1)
    end subroutine

    recursive subroutine watcher_final(self)
        type(watcher_t),intent(inout) :: self
        if(associated(self%list)) n_entries = self%list%entries()
    end subroutine

    recursive subroutine getter_final(self)
        type(getter_t),intent(inout) :: self
        type(node_list_t) :: list
        class(node_t),allocatable :: node
        if(.not.self%is_active) return
        call list%append(page_t())
        call list%set_current_node_to_head()
        call list%get_nodeclass(1, node)
        call list%get_current_nodeclass(node)
        call list%clear()
    end subroutine

    logical function is_less_tens(one, two, passdata)
        !! compare numbers without their last digits
        class(node_t),intent(in) :: one, two
        class(*),intent(in),optional :: passdata
        is_less_tens = .false.
        select type(one)
        type is(i32node_t)
            select type(two)
            type is(i32node_t)
                is_less_tens = one%idx/10 < two%idx/10
            end select
        end select
    end function

    logical function is_less_with_push(one, two, passdata)
        !! add a node to the list which is being sorted
        class(node_t),intent(in) :: one, two
        class(*),intent(in),optional :: passdata
        is_less_with_push = is_less_tens(one, two)
        call changed_list%push_back(i32node_factory(99))
    end function

    logical function is_less_with_replace(one, two, passdata)
        !! replace the first node of the list which is being sorted at the comparison of the number `passdata`.
        !! The number of nodes does not change.
        class(node_t),intent(in) :: one, two
        class(*),intent(in),optional :: passdata
        is_less_with_replace = is_less_tens(one, two)
        n_compared = n_compared + 1
        select type(passdata)
        type is(integer)
            if(n_compared/=passdata) return
        end select
        call changed_list%erase(1)
        call changed_list%push_front(i32node_factory(98))
    end function

    logical function is_odd(node, passdata)
        !! for `remove_if`. Nodes of other types are also removed. If `passdata` is present, the first node of
        !! `changed_list` is replaced at the call of the number.
        class(node_t),intent(in) :: node
        class(*),intent(in),optional :: passdata
        is_odd = .true.
        select type(node)
        type is(i32node_t)
            is_odd = mod(node%idx,2)==1
        end select
        n_compared = n_compared + 1
        if(.not.present(passdata)) return
        select type(passdata)
        type is(integer)
            if(n_compared/=passdata) return
        end select
        call changed_list%erase(1)
        call changed_list%push_front(i32node_factory(98))
    end function

    logical function is_odd_with_sort(node, passdata)
        !! for `remove_if`. `changed_list` is sorted at the call of the number `passdata`.
        class(node_t),intent(in) :: node
        class(*),intent(in),optional :: passdata
        is_odd_with_sort = is_odd(node)
        select type(passdata)
        type is(integer)
            if(n_compared==passdata) call changed_list%sort(comp=is_less_tens)
        end select
    end function

    recursive subroutine add_one(node, passdata)
        !! add 1 to the value of the node, or to all nodes of the inner list
        class(node_t),intent(inout) :: node
        class(*),intent(in),optional :: passdata
        select type(node)
        type is(i32node_t)
            node%idx = node%idx + 1
            !$omp atomic
            n_applied = n_applied + 1
        type is(branch_t)
            call node%children%push_back(i32node_factory(0))
            call node%children%apply(add_one)
        end select
    end subroutine

    subroutine add_one_with_sort(node, passdata)
        !! sort the list at the first node
        class(node_t),intent(inout) :: node
        class(*),intent(in),optional :: passdata
        call add_one(node)
        if(n_applied==1) call changed_list%sort(comp=is_less_tens)
    end subroutine

    subroutine add_one_with_erase(node, passdata)
        !! remove the last node of the list at the second node
        class(node_t),intent(inout) :: node
        class(*),intent(in),optional :: passdata
        call add_one(node)
        if(n_applied==2) call changed_list%erase(changed_list%size())
    end subroutine
end module

program test_m_linkedlist_regression
    !! Regression tests for `node_list_t`. Stops with a non-zero status on failure.
    use flinkedlist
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
    call insert_out_of_range()
    call remove_out_of_range()
    call insert_copied_node_at_head()
    call clear_current_node()
    call extend_with_current_node()
    call check_status_of_before()
    call get_copy_of_current_node()
    call remove_in_finalizer()
    call assign_element_to_whole_array()
    call change_node_by_assignment()
    call use_list_in_finalizer()
    call get_copy_in_finalizer()
    call get_copy_from_inner_list(.true.)
    call get_copy_from_inner_list(.false.)
    call remove_current_node_in_finalizer()
    call push_and_erase()
    call insert_at_current_node()
    call erase_current_node()
    call erase_current_node_in_finalizer()
    call remove_nodes_by_condition()
    call remove_if_with_change_of_list()
    call remove_if_with_sort_in_function()
    call apply_with_sort_in_procedure()
    call remove_if_with_finalizer()
    call sort_nodes()
    call sort_with_change_of_list()
    call apply_to_nodes()
    call apply_to_inner_lists()
    write(output_unit,*) "test_m_linkedlist_regression: all tests passed"

  contains
    subroutine extend_nonempty_with_nonempty()
      type(node_list_t) :: list, other
      call fill(list, [1,2,3])
      call fill(other, [4,5,6])
      call list%extend(other)
      call check(list, [1,2,3,4,5,6], "extend: non-empty with non-empty")
      call check(other, [integer ::], "extend: source list becomes empty")
      call list%clear()
      call check(list, [integer ::], "extend: clear after extend")
    end subroutine

    subroutine extend_empty_with_nonempty()
      type(node_list_t) :: list, other
      call fill(other, [1,2,3])
      call list%extend(other)
      call check(list, [1,2,3], "extend: empty with non-empty")
      call list%clear()
    end subroutine

    subroutine extend_with_empty()
      type(node_list_t) :: list, other
      call fill(list, [1,2,3])
      call list%extend(other)
      call check(list, [1,2,3], "extend: non-empty with empty")
      call list%clear()
    end subroutine

    subroutine modify_after_extend()
      !! operations which depend on the number of nodes and on the backward links
      type(node_list_t) :: list, other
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
      type(node_list_t) :: list, other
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
      type(node_list_t) :: list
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
      type(node_list_t) :: list, other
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
      type(node_list_t) :: list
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
      class(node_list_t), intent(inout) :: list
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
      class(node_list_t), intent(inout) :: list
      integer, intent(in) :: from, to
      class(node_t), pointer :: node_ptr
      call list%get_nodeclass(from, node_ptr)
      select type(node_ptr)
      type is(i32node_t)
        call set_node(list, to, node_ptr)
      end select
    end subroutine

    subroutine extend_by_itself()
      type(node_list_t) :: list
      call fill(list, [1,2,3])
      call list%extend(list)
      call check(list, [1,2,3], "extend: by itself")
      call list%clear()
    end subroutine

    subroutine assign_list()
      type(node_list_t) :: list, other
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
      type(node_list_t) :: lists(2), others(2)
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
      type(node_list_t) :: list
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
      type(node_list_t) :: list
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

    subroutine insert_out_of_range()
      type(node_list_t) :: list
      call list%insert(1, i32node_factory(9))
      call check(list, [integer ::], "insert: empty list")
      call fill(list, [1,2])
      call list%insert(0, i32node_factory(9))
      call check(list, [1,2], "insert: 0")
      call list%insert(3, i32node_factory(9))
      call check(list, [1,2], "insert: n+1")
      call list%clear()
    end subroutine

    subroutine remove_out_of_range()
      type(node_list_t) :: list
      call list%remove(1)
      call check(list, [integer ::], "remove: empty list")
      call fill(list, [1,2])
      call list%remove(0)
      call check(list, [1,2], "remove: 0")
      call list%remove(3)
      call check(list, [1,2], "remove: n+1")
      call list%clear()
    end subroutine

    subroutine insert_copied_node_at_head()
      type(node_list_t) :: list
      class(node_t), allocatable :: node
      call fill(list, [1,2,3])
      call list%get_nodeclass(3, node)
      call list%insert(1, node)
      call check(list, [3,1,2,3], "insert: copied node at the head")
      call list%clear()
    end subroutine

    subroutine clear_current_node()
      type(node_list_t) :: list
      call fill(list, [1,2,3])
      call list%set_current_node_to_head()
      call list%clear()
      if(.not.list%is_current_node_null()) call fail("clear: current node must be null")
    end subroutine

    subroutine extend_with_current_node()
      type(node_list_t) :: list, other
      call fill(list, [1])
      call fill(other, [2,3])
      call other%set_current_node_to_head()
      call list%extend(other)
      if(.not.other%is_current_node_null()) call fail("extend: current node of the source must be null")
      call list%clear()
    end subroutine

    subroutine check_status_of_before()
      type(node_list_t) :: list
      integer :: status
      call fill(list, [1,2])
      call list%set_current_node_to_tail()
      call list%before(status)
      if(status /= 0) call fail("before: status of a normal move")
      call list%before(status)
      if(status == 0) call fail("before: status at the head")
      call list%clear()
    end subroutine

    subroutine get_copy_of_current_node()
      type(node_list_t) :: list
      class(node_t), allocatable, target :: node
      class(node_t), pointer :: ptr
      call fill(list, [1,2])
      call list%set_current_node_to_tail()
      call list%get_current_nodeclass(node)
      if(.not.allocated(node)) call fail("get_current: allocatable")
      ptr => node
      if(node_value(ptr) /= 2) call fail("get_current: allocatable value")
      call list%next()
      call list%get_current_nodeclass(node)
      if(allocated(node)) call fail("get_current: must not be allocated")
      call list%clear()
    end subroutine

    subroutine remove_in_finalizer()
      type(node_list_t) :: list
      type(node_list_t), target :: other
      class(node_t), pointer :: ptr
      type(remover_t) :: node
      call fill(other, [1,2])
      call list%append(node)
      call list%get_nodeclass(1, ptr)
      select type(ptr)
      type is(remover_t)
        ptr%other => other
      end select
      call list%remove(1)
      call check(other, [2], "remove: in a finalizer")
      call other%clear()
    end subroutine

    subroutine assign_element_to_whole_array()
      !! the right side is also one of the elements which are assigned
      type(node_list_t) :: lists(3)
      integer :: i
      call fill(lists(1), [1])
      call fill(lists(2), [2,3])
      lists = lists(2)
      do i=1,3
        call check(lists(i), [2,3], "assignment: an element to the whole array")
        call lists(i)%clear()
      end do
    end subroutine

    subroutine change_node_by_assignment()
      !! this is what the comment of `node_t` recommends instead of an `intent(out)` argument
      type(node_list_t) :: list
      class(node_t), pointer :: node_ptr
      type(i32node_t) :: new_value
      call fill(list, [1,2,3,4])
      call list%get_nodeclass(2, node_ptr)
      select type(node_ptr)
      type is(i32node_t)
        call make_node(new_value, 20)
        node_ptr = new_value
      end select
      call check(list, [1,20,3,4], "assignment: value of a node in the list")
      call list%clear()
    end subroutine

    subroutine make_node(node, idx)
      type(i32node_t), intent(out) :: node
      integer, intent(in) :: idx
      node%idx = idx
    end subroutine

    subroutine use_list_in_finalizer()
      !! the list must be empty when the finalizers of its nodes are called by `clear`
      type(node_list_t), target :: list
      type(watcher_t) :: node
      class(node_t), pointer :: node_ptr
      integer :: i
      do i=1,3
        call list%append(node)
      end do
      call list%get_nodeclass(2, node_ptr)
      select type(node_ptr)
      type is(watcher_t)
        node_ptr%list => list
      end select
      n_entries = -1
      call list%clear()
      if(n_entries /= 0) call fail("clear: list in a finalizer")
    end subroutine

    subroutine get_copy_in_finalizer()
      !! the finalizer of the old value gets a copy, too. This needs `-fcheck=all` to be detected
      type(node_list_t) :: list
      class(node_t), allocatable :: node
      call fill(list, [1])
      call list%set_current_node_to_head()
      allocate(getter_t::node)
      call activate(node)
      call list%get_nodeclass(1, node)
      deallocate(node)
      allocate(getter_t::node)
      call activate(node)
      call list%get_current_nodeclass(node)
      call check(list, [1], "get: copy in a finalizer")
      call list%clear()
    end subroutine

    subroutine get_copy_from_inner_list(is_current)
      !! the list is a component of the value which is replaced
      logical, intent(in) :: is_current
      type(node_list_t) :: list
      type(node_list_t), pointer :: inner
      class(node_t), pointer :: ptr
      class(node_t), allocatable, target :: node
      call list%append(branch_t())
      call list%get_nodeclass(1, ptr)
      inner => children_of(ptr)
      call fill(inner, [1,2])
      call list%get_nodeclass(1, node)
      ptr => node
      inner => children_of(ptr)
      if(is_current)then
        call inner%set_current_node_to_tail()
        call inner%get_current_nodeclass(node)
      else
        call inner%get_nodeclass(2, node)
      end if
      ptr => node
      if(node_value(ptr) /= 2) call fail("get: copy from a list in the old value")
      call list%get_nodeclass(1, ptr)
      inner => children_of(ptr)
      call check(inner, [1,2], "get: list after a copy from the old value")
      call inner%clear()
      call list%clear()
    end subroutine

    function children_of(node_ptr) result(children)
      class(node_t), pointer, intent(in) :: node_ptr
      type(node_list_t), pointer :: children
      children => null()
      select type(node_ptr)
      type is(branch_t)
        children => node_ptr%children
      end select
    end function

    subroutine remove_current_node_in_finalizer()
      !! the finalizer of the old value removes the node which is copied
      type(node_list_t), target :: list
      class(node_t), allocatable, target :: node
      class(node_t), pointer :: ptr
      call fill(list, [1,2])
      call list%set_current_node_to_head()
      allocate(remover_t::node)
      select type(node)
      type is(remover_t)
        node%other => list
      end select
      call list%get_current_nodeclass(node)
      ptr => node
      if(node_value(ptr) /= 1) call fail("get_current: node removed by a finalizer")
      call check(list, [2], "get_current: list after a finalizer")
      call list%clear()
    end subroutine

    subroutine activate(node)
      class(node_t), intent(inout) :: node
      select type(node)
      type is(getter_t)
        node%is_active = .true.
      end select
    end subroutine

    subroutine pop_nodes()
      type(node_list_t) :: list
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
      class(node_list_t), intent(inout) :: list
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
      class(node_list_t), intent(inout) :: list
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
      type(node_list_t) :: list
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
      type(node_list_t) :: list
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
      type(node_list_t) :: list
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

    subroutine push_and_erase()
      type(node_list_t) :: list, lists(3)
      integer :: i, k
      call list%push_front(i32node_factory(2))
      call check(list, [2], "push_front: empty list")
      call list%push_front(i32node_factory(1))
      call list%push_back(i32node_factory(3))
      call check(list, [1,2,3], "push_front and push_back")
      call list%tail()
      call list%push_front(i32node_factory(0))
      if(current_value(list) /= 3) call fail("push_front: current node")
      call list%erase(1)
      call list%erase(3)
      call check(list, [1,2], "erase")
      call list%clear()
      do i=1,3
        call fill(lists(i), [(k, k=1,i)])
      end do
      if(any(lists%size() /= [1,2,3])) call fail("size of an array of lists")
      do i=1,3
        call lists(i)%clear()
      end do
    end subroutine

    subroutine insert_at_current_node()
      !! the current node must not change
      type(node_list_t) :: list
      call list%insert(i32node_factory(9)) ! no current node
      call list%insert_after(i32node_factory(9))
      call check(list, [integer ::], "insert at the current node: empty list")
      call fill(list, [10,20])
      call list%head()
      call list%insert(i32node_factory(5))
      call list%insert_after(i32node_factory(15))
      if(current_value(list) /= 10) call fail("insert at the current node: current node")
      call list%tail()
      call list%insert(i32node_factory(18))
      call list%insert_after(i32node_factory(25))
      if(current_value(list) /= 20) call fail("insert at the current node: current node")
      call list%next()
      if(current_value(list) /= 25) call fail("insert at the current node: next node")
      call list%next()
      call list%insert(i32node_factory(9)) ! no current node after the tail
      call list%insert_after(i32node_factory(9))
      call check(list, [5,10,15,18,20,25], "insert at the current node")
      call list%clear()
    end subroutine

    subroutine erase_current_node()
      !! remove odd numbers while the nodes are visited
      type(node_list_t) :: list
      call list%erase_current() ! no current node
      call fill(list, [1,3,4,5,6,7,9])
      call list%erase_current()
      call list%head()
      do while(.not.list%is_current_node_null())
        if(mod(current_value(list),2) == 1)then
          call list%erase_current()
        else
          call list%next()
        end if
      end do
      call check(list, [4,6], "erase_current")
      call list%tail()
      call list%erase_current()
      if(.not.list%is_current_node_null()) call fail("erase_current: tail")
      call list%head()
      call list%erase_current()
      call check(list, [integer ::], "erase_current: last node")
      call list%push_back(i32node_factory(8))
      call check(list, [8], "erase_current: use the list again")
      call list%clear()
    end subroutine

    subroutine erase_current_node_in_finalizer()
      !! the finalizer of the current node removes the next node, which is the new current node
      type(node_list_t), target :: list
      type(remover_t) :: remover
      remover%other => list
      call list%push_back(remover)
      remover%other => null() ! this variable is also finalized
      call fill(list, [1,2])
      call list%head()
      call list%erase_current()
      if(current_value(list) /= 2) call fail("erase_current: current node after the finalizer")
      call check(list, [2], "erase_current: finalizer")
      call list%clear()
    end subroutine

    subroutine remove_nodes_by_condition()
      !! the current node must stay, or move to the next node which is left
      type(node_list_t) :: list
      call list%remove_if(is_odd)
      call check(list, [integer ::], "remove_if: empty list")
      call fill(list, [1,2,3,5,6,7])
      call list%head()
      call list%next()
      call list%remove_if(is_odd)
      if(current_value(list) /= 2) call fail("remove_if: current node")
      call check(list, [2,6], "remove_if")
      call fill(list, [1,3,8,9])
      call list%head()
      call list%next()
      call list%next() ! the current node is 1
      call list%remove_if(is_odd)
      if(current_value(list) /= 8) call fail("remove_if: next of the current node")
      call list%push_back(i32node_factory(9))
      call list%tail()
      call list%remove_if(is_odd)
      if(.not.list%is_current_node_null()) call fail("remove_if: current node at the tail")
      call check(list, [2,6,8], "remove_if: nodes at both ends")
      call list%clear()
    end subroutine

    subroutine remove_if_with_change_of_list()
      !! no node must be removed if the function changes the list
      type(node_list_t), target :: list
      integer :: i, n
      changed_list => list
      do i=1,4
        call list%clear()
        call fill(list, [1,2,3,4])
        n_compared = 0
        n = -1
        call list%remove_if(is_odd, passdata=i, n_removed=n)
        if(n /= 0) call fail("remove_if: number of elements after a change of the list")
        if(n_compared /= i) call fail("remove_if: calls after a change of the list")
        call check(list, [98,2,3,4], "remove_if: change of the list in the function")
      end do
      changed_list => null()
      call list%clear()
    end subroutine

    subroutine remove_if_with_sort_in_function()
      !! no node must be removed if the function sorts the list, since the links are followed in the old order
      type(node_list_t), target :: list
      integer :: i, n
      changed_list => list
      do i=1,4
        call list%clear()
        call fill(list, [41,12,33,24])
        n_compared = 0
        n = -1
        call list%remove_if(is_odd_with_sort, passdata=i, n_removed=n)
        if(n /= 0) call fail("remove_if: number of elements after a sort in the function")
        if(n_compared /= i) call fail("remove_if: calls after a sort in the function")
        call check(list, [12,24,33,41], "remove_if: sort in the function")
      end do
      call list%remove_if(is_odd)
      call check(list, [12,24], "remove_if: after a sort in the function")
      changed_list => null()
      call list%clear()
    end subroutine

    subroutine apply_with_sort_in_procedure()
      !! all nodes must be processed once, even if the procedure sorts the list
      type(node_list_t), target :: list
      call fill(list, [41,12,33,24])
      changed_list => list
      n_applied = 0
      call list%apply(add_one_with_sort)
      if(n_applied /= 4) call fail("apply: number of calls after a sort")
      call check(list, [13,25,34,42], "apply: sort in the procedure")
      changed_list => null()
      call list%clear()
    end subroutine

    subroutine remove_if_with_finalizer()
      !! the finalizers of the removed nodes remove the first node of the same list
      type(node_list_t), target :: list
      type(remover_t) :: remover
      remover%other => list
      call list%push_back(remover)
      call list%push_back(remover)
      remover%other => null() ! this variable is also finalized
      call fill(list, [2,3,4,6])
      call list%remove_if(is_odd)
      call check(list, [6], "remove_if: finalizers which use the list")
      call list%clear()
    end subroutine

    subroutine sort_nodes()
      !! the order of equal nodes and the current node must be kept
      type(node_list_t) :: list
      class(node_t), pointer :: node_ptr, node_ptr2
      integer :: i, n
      call list%sort(comp=is_less_tens)
      call check(list, [integer ::], "sort: empty list")
      call fill(list, [21,12,31,11,22,15])
      call list%tail()
      call list%get_ptr(node_ptr)
      call list%sort(comp=is_less_tens)
      call list%get_ptr(node_ptr2)
      if(.not.associated(node_ptr, node_ptr2)) call fail("sort: current node")
      call check(list, [12,11,15,21,22,31], "sort")
      call list%push_front(i32node_factory(1))
      call list%push_back(i32node_factory(2))
      call check(list, [1,12,11,15,21,22,31,2], "sort: push after the sort")
      call list%pop_back(node_ptr)
      deallocate(node_ptr)
      call list%erase(1)
      call check(list, [12,11,15,21,22,31], "sort: remove after the sort")
      do n=1,9
        call list%clear()
        call fill(list, [(10*i, i=n,1,-1)])
        call list%sort(comp=is_less_tens)
        call check(list, [(10*i, i=1,n)], "sort: reversed list")
      end do
      call list%clear()
    end subroutine

    subroutine sort_with_change_of_list()
      !! the list must be kept if `comp` changes it
      type(node_list_t), target :: list
      integer :: i
      changed_list => list
      call fill(list, [30,20,10])
      call list%sort(comp=is_less_with_push)
      call check(list, [30,20,10,99], "sort: push_back in comp")
      ! `comp` is called 5 times to sort these nodes
      do i=1,5
        call list%clear()
        call fill(list, [30,10,40,20])
        n_compared = 0
        call list%sort(comp=is_less_with_replace, passdata=i)
        if(n_compared /= i) call fail("sort: comparison after a change of the list")
        call check(list, [98,10,40,20], "sort: change without a change of the size")
      end do
      changed_list => null()
      call list%clear()
    end subroutine

    subroutine apply_to_nodes()
      type(node_list_t), target :: list
      integer :: i
      integer, parameter :: n = 3000
      n_applied = 0
      call fill(list, [(i, i=1,n)])
      call list%apply(add_one)
      call list%apply(add_one, parallel=.true.)
      if(n_applied /= 2*n) call fail("apply: number of calls")
      call check(list, [(i+2, i=1,n)], "apply")
      call list%clear()
      ! the procedure changes the list
      call fill(list, [1,2,3,4])
      changed_list => list
      n_applied = 0
      call list%apply(add_one_with_erase)
      if(n_applied /= 2) call fail("apply: calls after a change of the list")
      call check(list, [2,3,3], "apply: change of the list")
      changed_list => null()
      call list%clear()
    end subroutine

    subroutine apply_to_inner_lists()
      !! different lists are changed at the same time
      type(node_list_t) :: list
      class(node_t), pointer :: node_ptr
      integer :: i, k
      do i=1,100
        call list%push_back(branch_t())
      end do
      do k=1,3
        call list%apply(add_one, parallel=.true.)
      end do
      call list%head()
      do i=1,list%size()
        call list%get_ptr(node_ptr)
        select type(node_ptr)
        type is(branch_t)
          call check(node_ptr%children, [3,2,1], "apply: inner list")
          call node_ptr%children%clear()
        end select
        call list%next()
      end do
      call list%clear()
    end subroutine

    subroutine fill(list, values)
      class(node_list_t), intent(inout) :: list
      integer, intent(in) :: values(:)
      integer :: i
      do i=1,size(values)
        call list%append(i32node_factory(values(i)))
      end do
    end subroutine

    subroutine check(list, expected, label)
      !! check the number of nodes and the values in both directions
      class(node_list_t), intent(inout) :: list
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
      class(node_list_t), intent(inout) :: list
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
