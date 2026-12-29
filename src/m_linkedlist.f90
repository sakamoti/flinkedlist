module m_linkedlist
    use iso_fortran_env
    implicit none
    private

    public node_t, list_t

    type,private :: link_t
        !! links to the neighboring nodes. They belong to the position in a list, not to the value
        !! of a node, so that they are not changed by an assignment to the node.
        class(node_t),pointer :: nxt => null()
        class(node_t),pointer :: bef => null()
    contains
        procedure,private :: keep => link_t_keep
        generic,public :: assignment(=) => keep
    end type

    type,abstract :: node_t
        !! base type of nodes
        !!
        !! @note
        !! Do not pass a node in a list to an `intent(out)` argument. Its links are initialized, so that
        !! the list is cut there. Use `intent(inout)`, or make the new value in another variable and
        !! assign it to the node (`node = new_value`), since an assignment does not change the links.
        !!
        !! @note
        !! `append` and `insert` copy a node by `allocate(..., source=)`, which does not call the assignment
        !! defined for your type. A type whose finalizer deallocates its pointer component can not be a node,
        !! since the pointer is deallocated twice. Use an allocatable component instead.
        !!
        !! @note
        !! With gfortran 15.2, use `class(your_node_t),allocatable` for a component of its own type (such as a
        !! tree), since the inner values of `type(your_node_t),allocatable` are shared without being copied.
        !! A node can not have an empty string in a `class(*),allocatable` component. Use
        !! `character(:),allocatable` instead.
        !!
        !! @note
        !! gfortran 15.2 can not compile some assignments to nodes, since the links have their own
        !! assignment.
        !!
        !! - `r = your_node_t(x=x)` in a pure procedure, where `r` is `type(your_node_t)`.
        !!   Assign each component (`r%x = x`) instead.
        !! - `where(mask) b = a`. Use `b = merge(a, b, mask)` instead.
        !! - `forall(i=1:n) b(i) = a(i)`. Use `do` or `do concurrent` instead.
        ! The names of private components also collide with the names in extended types, so that
        ! an unusual name is used.
        type(link_t),private :: node_link_ = link_t()
    end type

    type,private :: old_node_t
        !! the old value of a variable which was given a new value
        ! This is always allocated by a pointer. A local variable `class(node_t),allocatable` is not initialized
        ! in a `recursive` procedure, if gfortran 15.2 is used with `-fno-automatic`.
        class(node_t),allocatable :: val
    end type

    type :: list_t
        !! doubly linked list of nodes which extend `node_t`
        !!
        !! @note
        !! Nodes are not deallocated automatically. Call `clear` before a list goes out of scope, and
        !! before it is passed to an `intent(out)` argument.
        !!
        !! @note
        !! `b = a` copies all nodes. If `b` is allocatable, allocate it before the assignment.
        !! Do not use it in the finalizer of a node, since it can be a recursive call.
        !!
        !! @note
        !! Do not change a list which is a dummy argument with the `value` attribute, since it shares the nodes
        !! with the actual argument. Do not use a list in a `private` or `firstprivate` clause of OpenMP. Declare
        !! it in a `block` or a procedure inside the parallel region, since gfortran 15.2 does not initialize a
        !! `private` list.
        ! There is no finalizer. If a node has a list as its component, `append` copies only the pointers of
        ! the inner list, so that a finalizer would deallocate the inner nodes twice.
        integer(int64),private :: n_elements = 0
        class(node_t),pointer,private :: head => null()
        class(node_t),pointer,private :: tail => null()
        class(node_t),pointer,private :: current_node => null() ! for iteration
        integer,private :: warning_output_unit = error_unit
    contains
        ! private procedures
        procedure,non_overridable,private :: get_current_node_ptr => list_t_get_current_node_ptr
        procedure,non_overridable,private :: get_current_node_allocatable => list_t_get_current_node_allocatable
        procedure,non_overridable,private :: get_node_ptr => list_t_get_node_ptr
        procedure,non_overridable,private :: get_node_allocatable => list_t_get_node_allocatable
        procedure,non_overridable,private :: nullify => list_t_nullify
        procedure,non_overridable,private :: list_t_copy
        ! public procedures
        procedure,non_overridable,public :: entries => list_t_entries
        procedure,non_overridable,public :: pop_tail => list_t_pop_tail
        procedure,non_overridable,public :: pop_head => list_t_pop_head
        procedure,non_overridable,public :: append => list_t_append
        procedure,non_overridable,public :: extend => list_t_extend
        procedure,non_overridable,public :: insert => list_t_insert
        procedure,non_overridable,public :: remove => list_t_remove_idx
        procedure,non_overridable,public :: clear => list_t_clear
        procedure,non_overridable,public :: set_current_node_to_head => list_t_set_current_node_to_head
        procedure,non_overridable,public :: set_current_node_to_tail => list_t_set_current_node_to_tail
        procedure,non_overridable,public :: next => list_t_next_node
        procedure,non_overridable,public :: before => list_t_before_node
        procedure,non_overridable,public :: is_current_node_null => list_t_is_current_node_null
        generic,public :: assignment(=) => list_t_copy ! deep copy
        generic,public :: get_nodeclass => get_node_ptr, get_node_allocatable
        generic,public :: get_current_nodeclass => get_current_node_ptr, get_current_node_allocatable 
    end type

    contains

    pure subroutine link_t_keep(left, right)
        !! assignment which does not change `left`
        ! not `elemental`, since gfortran 15.2 fails to compile an assignment to an array of nodes
        class(link_t),intent(inout) :: left
        class(link_t),intent(in) :: right
    end subroutine

    integer(int64) function list_t_entries(self)
        !! number of nodes in the list
        class(list_t),intent(in) :: self
        list_t_entries = self%n_elements
    end function

    subroutine list_t_pop_tail(self, node_ptr)
        !! take the last node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%tail
        if(associated(node_ptr)) call list_t_unlink(self, node_ptr)
    end subroutine

    subroutine list_t_pop_head(self, node_ptr)
        !! take the first node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%head
        if(associated(node_ptr)) call list_t_unlink(self, node_ptr)
    end subroutine

    subroutine list_t_link(self, node_ptr, nxt)
        !! put a node which is not in a list before `nxt`, or at the tail if `nxt` is null.
        ! Do not give a component of the list such as `self%head` to `nxt`, since it is changed here.
        class(list_t), intent(inout) :: self
        class(node_t), pointer, intent(in) :: node_ptr
        class(node_t), pointer, intent(in) :: nxt
        class(node_t), pointer :: bef
        if(associated(nxt))then
            bef => nxt%node_link_%bef
        else
            bef => self%tail
        end if
        ! both links must be set, since a copy made by `source` has the links of the original node
        node_ptr%node_link_%bef => bef
        node_ptr%node_link_%nxt => nxt
        if(associated(bef))then
            bef%node_link_%nxt => node_ptr
        else
            self%head => node_ptr
        end if
        if(associated(nxt))then
            nxt%node_link_%bef => node_ptr
        else
            self%tail => node_ptr
        end if
        self%n_elements = self%n_elements + 1
    end subroutine

    subroutine list_t_unlink(self, node_ptr)
        !! detach a node from the list without deallocating it.
        !! The current node moves to the next one if it is detached.
        class(list_t), intent(inout) :: self
        class(node_t), pointer, intent(in) :: node_ptr
        if(associated(self%current_node, node_ptr)) self%current_node => node_ptr%node_link_%nxt
        if(associated(node_ptr%node_link_%bef))then
            node_ptr%node_link_%bef%node_link_%nxt => node_ptr%node_link_%nxt
        else
            self%head => node_ptr%node_link_%nxt
        end if
        if(associated(node_ptr%node_link_%nxt))then
            node_ptr%node_link_%nxt%node_link_%bef => node_ptr%node_link_%bef
        else
            self%tail => node_ptr%node_link_%bef
        end if
        node_ptr%node_link_%nxt => null()
        node_ptr%node_link_%bef => null()
        self%n_elements = self%n_elements - 1
    end subroutine

    impure elemental subroutine list_t_copy(left, right)
        !! copy all nodes. The nodes which `left` has are deallocated.
        ! not `recursive`, since `recursive` with `elemental` is a feature of Fortran 2018
        class(list_t), intent(inout) :: left
        type(list_t), intent(in) :: right
        type(list_t) :: copied
        class(node_t), pointer :: node_ptr
        ! do nothing if both are the same list. `right` must be kept, since it is used again for the other
        ! elements in an assignment to an array such as `a = a(1)`
        if(associated(left%head, right%head)) return
        ! `copied` keeps its old value with an option such as `-fno-automatic`
        call copied%nullify()
        ! copy before `clear`, since `right` may be in a node of `left`
        node_ptr => right%head
        do while(associated(node_ptr))
            call copied%append(node_ptr)
            node_ptr => node_ptr%node_link_%nxt
        end do
        call left%clear()
        call left%extend(copied)
    end subroutine

    subroutine list_t_append(self, node)
        !! add a copy of `node` to the tail of the list.
        !!
        !! Do not give a function result which is `class(...),allocatable` directly to `node`, since gfortran 15.2
        !! does not deallocate it. Declare the result as `type(...)`, or assign it to a variable first.
        class(list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_copy, nxt
        allocate(node_copy,source=node)
        nxt => null()
        call list_t_link(self, node_copy, nxt)
    end subroutine

    subroutine list_t_extend(self, extend_list)
        !! move all nodes of `extend_list` to the tail of the list without copying them.
        !! `extend_list` becomes empty.
        class(list_t),intent(inout) :: self
        class(list_t),intent(inout) :: extend_list
        if(extend_list%entries()==0)then
            return
        endif
        if(associated(self%head, extend_list%head))then
            write(self%warning_output_unit,'("EXTEND WARNING :: a list can not be extended by itself")')
            return
        end if
        if(self%entries()==0)then
            self%head => extend_list%head
            self%tail => extend_list%tail
        else
            self%tail%node_link_%nxt => extend_list%head
            extend_list%head%node_link_%bef => self%tail
            self%tail => extend_list%tail
        end if
        self%n_elements = self%n_elements + extend_list%n_elements
        call extend_list%nullify()
    end subroutine

    subroutine list_t_nullify(self)
        !! make the list empty without deallocating its nodes
        class(list_t),intent(inout) :: self
        self%head => null()
        self%tail => null()
        self%current_node => null()
        self%n_elements = 0
    end subroutine

    subroutine list_t_insert(self, loc, node)
        !! insert a copy of `node` before the node at `loc`, so that the copy is at `loc`.
        !! `loc` must be the position of an existing node. Use `append` to add a node to the tail.
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr
        class(node_t),pointer :: node_copy
        integer :: i
        if(loc<=0 .or. self%n_elements < loc)then
            write(self%warning_output_unit,'("INSERT WARNING :: index[",i0,"] is out of range[",i0,"]")') loc,self%n_elements
            return
        end if
        allocate(node_copy,source=node)
        node_ptr => self%head
        do i=2,loc
            node_ptr => node_ptr%node_link_%nxt
        end do
        call list_t_link(self, node_copy, node_ptr)
    end subroutine

    recursive subroutine list_t_clear(self)
        !! deallocate all nodes. The finalizer of a node may use this list, which is already empty, or
        !! call `clear` of another list.
        class(list_t),intent(inout) :: self
        class(node_t),pointer :: node_ptr, node_ptr_nxt
        node_ptr => self%head
        ! make the list empty first, so that a finalizer can not reach deallocated nodes
        call self%nullify()
        do while(associated(node_ptr))
            node_ptr_nxt => node_ptr%node_link_%nxt
            deallocate(node_ptr)
            node_ptr => node_ptr_nxt
        end do
    end subroutine

    recursive subroutine list_t_remove_idx(self, loc)
        !! deallocate the node at `loc`. The finalizer of a node may call `remove` of another list.
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),pointer :: node_ptr
        integer :: i
        if(loc<=0 .or. self%n_elements < loc)then
            write(self%warning_output_unit,'("DELETE WARNING :: index[",i0,"] is out of range[",i0,"]")') loc,self%n_elements
            return
        end if
        if(loc==self%n_elements)then
            node_ptr => self%tail
        else
            node_ptr => self%head
            do i=2,loc
                node_ptr => node_ptr%node_link_%nxt
            end do
        end if
        call list_t_unlink(self, node_ptr)
        deallocate(node_ptr)
    end subroutine

    subroutine list_t_get_node_ptr(self, loc, node_ptr)
        !! get a pointer to the node at `loc`. `node_ptr` is null if `loc` is out of range.
        !! This follows the links from the head, so that `next` is faster to visit all nodes.
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),pointer,intent(inout) :: node_ptr
        integer :: i
        node_ptr => null()
        if(loc<=0 .or. self%n_elements < loc)then
            write(self%warning_output_unit,'("GET WARNING :: index[",i0,"] is out of range[",i0,"]")') loc,self%n_elements
            return
        end if
        node_ptr => self%head
        do i=2,loc
            node_ptr => node_ptr%node_link_%nxt
        end do
    end subroutine

    recursive subroutine list_t_get_node_allocatable(self, loc, node_allocatable)
        !! get a copy of the node at `loc`. `node_allocatable` is not allocated if `loc` is out of range.
        !! If the node has a list as its component, the elements of the inner list are not copied but shared.
        !! Get a pointer to such a node instead.
        ! `recursive`, since the finalizer of the old value may call this for another list
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),allocatable,intent(inout) :: node_allocatable
        class(node_t),pointer :: node_ptr
        type(old_node_t),pointer :: old
        ! the old value may have this list, so that it is deallocated after the copy
        allocate(old)
        if(allocated(node_allocatable)) call move_alloc(node_allocatable, old%val)
        call self%get_nodeclass(loc, node_ptr)
        if(associated(node_ptr)) allocate(node_allocatable, source = node_ptr)
        deallocate(old)
    end subroutine

    subroutine list_t_set_current_node_to_head(self)
        !! start an iteration from the head. There is no current node if the list is empty.
        class(list_t),intent(inout) :: self
        self%current_node => self%head
    end subroutine

    subroutine list_t_set_current_node_to_tail(self)
        !! start an iteration from the tail. There is no current node if the list is empty.
        class(list_t),intent(inout) :: self
        self%current_node => self%tail
    end subroutine

    subroutine list_t_next_node(self, status)
        !! move to the next node. After the tail, there is no current node.
        class(list_t),intent(inout) :: self
        integer,intent(out),optional :: status !! 0 if there is a current node after the move, otherwise 1
        integer :: i_status
        if(.not.associated(self%current_node))then
          if(present(status)) status = 1
          return
        end if
        if(associated(self%current_node%node_link_%nxt))then
          self%current_node => self%current_node%node_link_%nxt
          i_status = 0
        else
          self%current_node => null()
          i_status = 1
        end if
        if(present(status))then
            status = i_status
        end if
    end subroutine

    subroutine list_t_before_node(self, status)
        !! move to the previous node. Before the head, there is no current node.
        class(list_t),intent(inout) :: self
        integer,intent(out),optional :: status !! 0 if there is a current node after the move, otherwise 1
        integer :: i_status
        if(.not.associated(self%current_node))then
          if(present(status)) status = 1
          return
        end if
        if(associated(self%current_node%node_link_%bef))then
          self%current_node => self%current_node%node_link_%bef
          i_status = 0
        else
          self%current_node => null()
          i_status = 1
        end if
        if(present(status))then
            status = i_status
        end if
    end subroutine

    subroutine list_t_get_current_node_ptr(self, node_ptr)
        !! get a pointer to the current node. `node_ptr` is null if there is no current node.
        class(list_t),intent(inout) :: self
        class(node_t),pointer,intent(inout) :: node_ptr
        node_ptr => self%current_node
    end subroutine

    recursive subroutine list_t_get_current_node_allocatable(self, node_allocatable)
        !! get a copy of the current node. `node_allocatable` is not allocated if there is no current node.
        !! If the node has a list as its component, the elements of the inner list are not copied but shared.
        !! Get a pointer to such a node instead.
        ! `recursive`, since the finalizer of the old value may call this for another list
        class(list_t),intent(inout) :: self
        class(node_t),allocatable,intent(inout) :: node_allocatable
        class(node_t),pointer :: node_ptr
        type(old_node_t),pointer :: old
        ! the old value may have this list, or its finalizer may remove the current node, so that it is
        ! deallocated after the copy
        allocate(old)
        if(allocated(node_allocatable)) call move_alloc(node_allocatable, old%val)
        node_ptr => self%current_node
        if(associated(node_ptr)) allocate(node_allocatable, source = node_ptr)
        deallocate(old)
    end subroutine

    logical function list_t_is_current_node_null(self)
        !! true if there is no current node, for example after the end of an iteration
        class(list_t), intent(in) :: self
        if(associated(self%current_node))then
            list_t_is_current_node_null = .false.
        else
            list_t_is_current_node_null = .true.
        end if
    end function
end module