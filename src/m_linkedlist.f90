module flinkedlist__node
    !! list whose elements are data of your types which extend `node_t` (`node_list_t`)
    !!
    !! Use the module `flinkedlist`, which has this module and `flinkedlist__any`.
    use iso_fortran_env
    implicit none
    private

    public node_t, node_list_t
    public node_comp_func  ! function interface for `sort`
    public node_pred_func  ! function interface for `remove_if`
    public node_apply_proc ! subroutine interface for `apply`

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
        !! `push_back`, `push_front` and `insert` copy a node by `allocate(..., source=)`, which does not call the assignment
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

    type,private :: node_pointer_t
        !! pointer to a node, which is used by `sort` and `apply`
        class(node_t),pointer :: ptr => null()
    end type

    type :: node_list_t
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
        !! @endnote
        !!
        !! #### Tree
        !! A node of a tree has the list of its children as a component. The library can not see the component, so that
        !! `push_back` does not copy the children. Add a node which has no child, and move the children to it by `splice`.
        !! Clear the lists from the children to the root, since `clear` of the root does not deallocate the lists in its nodes.
        !! ```fortran
        !! type,extends(node_t) :: tree_t
        !!   character(len=:),allocatable :: name
        !!   type(node_list_t) :: children ! list of `tree_t`
        !! end type
        !!
        !! subroutine add_branch(parent, branch)
        !!   type(tree_t),intent(inout) :: parent, branch
        !!   type(tree_t) :: new
        !!   class(node_t),pointer :: ptr
        !!   new%name = branch%name ! copy all components except for `children`
        !!   call parent%children%push_back(new)
        !!   call parent%children%get_ptr(parent%children%size(), ptr)
        !!   select type(ptr)
        !!   type is(tree_t)
        !!     call ptr%children%splice(branch%children) ! `branch` has no child after this
        !!   end select
        !! end subroutine
        !!
        !! recursive subroutine clear_tree(tree)
        !!   type(tree_t),intent(inout) :: tree
        !!   class(node_t),pointer :: ptr
        !!   integer :: i
        !!   call tree%children%head()
        !!   do i=1,tree%children%size()
        !!     call tree%children%get_ptr(ptr)
        !!     select type(ptr)
        !!     type is(tree_t)
        !!       call clear_tree(ptr)
        !!     end select
        !!     call tree%children%next()
        !!   end do
        !!   call tree%children%clear()
        !! end subroutine
        !! ```
        ! There is no finalizer. If a node has a list as its component, `push_back` copies only the pointers of
        ! the inner list, so that a finalizer would deallocate the inner nodes twice.
        integer(int64),private :: n_elements = 0
        class(node_t),pointer,private :: list_head_ => null()
        class(node_t),pointer,private :: list_tail_ => null()
        class(node_t),pointer,private :: current_node => null() ! for iteration
        integer(int64),private :: n_changes_ = 0 ! number of times nodes were added or removed
        ! This is separate from `n_changes_`, since the list can be sorted in the procedure given to `apply` or `sort`.
        integer(int64),private :: n_sorts_ = 0 ! number of times the nodes were sorted
        integer,private :: warning_output_unit = error_unit
    contains
        ! private procedures
        procedure,non_overridable,private :: get_current_node_ptr => list_t_get_current_node_ptr
        procedure,non_overridable,private :: get_current_node_allocatable => list_t_get_current_node_allocatable
        procedure,non_overridable,private :: get_node_ptr => list_t_get_node_ptr
        procedure,non_overridable,private :: get_node_allocatable => list_t_get_node_allocatable
        procedure,non_overridable,private :: list_insert_index_ => list_t_insert
        procedure,non_overridable,private :: list_insert_current_ => list_t_insert_current
        procedure,non_overridable,private :: list_insert_after_index_ => list_t_insert_after
        procedure,non_overridable,private :: list_insert_after_current_ => list_t_insert_after_current
        procedure,non_overridable,private :: nullify => list_t_nullify
        procedure,non_overridable,private :: list_t_copy
        ! public procedures. The names are the same as those of `std::list` of C++, if it has the same operation
        procedure,non_overridable,public :: size => list_t_size
        procedure,non_overridable,public :: clear => list_t_clear
        procedure,non_overridable,public :: push_front => list_t_push_front
        procedure,non_overridable,public :: push_back => list_t_push_back
        procedure,non_overridable,public :: pop_front => list_t_pop_head
        procedure,non_overridable,public :: pop_back => list_t_pop_tail
        generic,public :: insert => list_insert_index_, list_insert_current_
            !! add a node before the node at an index, or before the current node
        generic,public :: insert_after => list_insert_after_index_, list_insert_after_current_
            !! add a node after the node at an index, or after the current node
        ! `erase` needs an index, so that a call without it is an error and does not delete the current node
        procedure,non_overridable,public :: erase => list_t_remove_idx !! delete the node at an index
        procedure,non_overridable,public :: erase_current => list_t_erase_current !! delete the current node
        procedure,non_overridable,public :: remove_if => list_t_remove_if !! delete all nodes which match a condition
        procedure,non_overridable,public :: splice => list_t_extend
        procedure,non_overridable,public :: sort => list_t_sort
        procedure,non_overridable,public :: apply => list_t_apply
        generic,public :: assignment(=) => list_t_copy ! deep copy
        ! iteration. The names are the same as those of `any_iterator_t`
        procedure,non_overridable,public :: head => list_t_set_current_node_to_head
        procedure,non_overridable,public :: tail => list_t_set_current_node_to_tail
        procedure,non_overridable,public :: next => list_t_next_node
        procedure,non_overridable,public :: prev => list_t_before_node
        generic,public :: get_ptr => get_current_node_ptr, get_node_ptr
            !! pointer to the current node, or to the node at an index
        generic,public :: get_alloc => get_current_node_allocatable, get_node_allocatable
            !! copy of the current node, or of the node at an index
        procedure,non_overridable,public :: is_current_node_null => list_t_is_current_node_null
        ! old names, which are kept for compatibility. `deprecated: true` is shown as a label by ford
        procedure,non_overridable,public :: entries => list_t_entries
            !! deprecated: true
            !!
            !! Use `size`.
        procedure,non_overridable,public :: append => list_t_push_back
            !! deprecated: true
            !!
            !! Use `push_back`.
        procedure,non_overridable,public :: pop_head => list_t_pop_head
            !! deprecated: true
            !!
            !! Use `pop_front`.
        procedure,non_overridable,public :: pop_tail => list_t_pop_tail
            !! deprecated: true
            !!
            !! Use `pop_back`.
        procedure,non_overridable,public :: remove => list_t_remove_idx
            !! deprecated: true
            !!
            !! Use `erase`.
        procedure,non_overridable,public :: extend => list_t_extend
            !! deprecated: true
            !!
            !! Use `splice`.
        procedure,non_overridable,public :: before => list_t_before_node
            !! deprecated: true
            !!
            !! Use `prev`.
        procedure,non_overridable,public :: set_current_node_to_head => list_t_set_current_node_to_head
            !! deprecated: true
            !!
            !! Use `head`.
        procedure,non_overridable,public :: set_current_node_to_tail => list_t_set_current_node_to_tail
            !! deprecated: true
            !!
            !! Use `tail`.
        generic,public :: get_nodeclass => get_node_ptr, get_node_allocatable
            !! deprecated: true
            !!
            !! Use `get_ptr` or `get_alloc`.
        generic,public :: get_current_nodeclass => get_current_node_ptr, get_current_node_allocatable
            !! deprecated: true
            !!
            !! Use `get_ptr` or `get_alloc`.
    end type

    abstract interface
        function node_comp_func(one, two, passdata) result(is_less)
            !! function interface to sort a list, like the comparison function of `std::list` of C++
            import :: node_t
            class(node_t),intent(in) :: one !! node 1 to compare
            class(node_t),intent(in) :: two !! node 2 to compare
            class(*),intent(in),optional :: passdata !! additional data for the comparison
            logical :: is_less !! true if `one` must be before `two`. false if they are equal, to keep their order
        end function
        function node_pred_func(node, passdata) result(is_removed)
            !! function interface to choose the nodes which `remove_if` deletes
            import :: node_t
            class(node_t),intent(in) :: node !! node in a list
            class(*),intent(in),optional :: passdata !! used if additional data is needed
            logical :: is_removed !! true to delete the node
        end function
        subroutine node_apply_proc(node, passdata)
            !! procedure which `apply` calls for each node
            import :: node_t
            class(node_t),intent(inout) :: node !! node in a list. Its value can be changed, but its type can not
            class(*),intent(in),optional :: passdata !! used if additional data is needed
        end subroutine
    end interface

    contains

    pure subroutine link_t_keep(left, right)
        !! assignment which does not change `left`
        ! not `elemental`, since gfortran 15.2 fails to compile an assignment to an array of nodes
        class(link_t),intent(inout) :: left
        class(link_t),intent(in) :: right
    end subroutine

    pure elemental function list_t_size(self) result(n)
        !! number of nodes in the list
        class(node_list_t),intent(in) :: self
        integer :: n
        n = int(self%n_elements)
    end function

    integer(int64) function list_t_entries(self)
        !! deprecated: true
        !!
        !! number of nodes in the list. Use `size`, whose result is a default integer.
        class(node_list_t),intent(in) :: self
        list_t_entries = self%n_elements
    end function

    subroutine list_t_pop_tail(self, node_ptr)
        !! take the last node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(node_list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%list_tail_
        if(associated(node_ptr)) call list_t_unlink(self, node_ptr)
    end subroutine

    subroutine list_t_pop_head(self, node_ptr)
        !! take the first node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(node_list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%list_head_
        if(associated(node_ptr)) call list_t_unlink(self, node_ptr)
    end subroutine

    subroutine list_t_link(self, node_ptr, nxt)
        !! put a node which is not in a list before `nxt`, or at the tail if `nxt` is null.
        ! Do not give a component of the list such as `self%list_head_` to `nxt`, since it is changed here.
        class(node_list_t), intent(inout) :: self
        class(node_t), pointer, intent(in) :: node_ptr
        class(node_t), pointer, intent(in) :: nxt
        class(node_t), pointer :: bef
        if(associated(nxt))then
            bef => nxt%node_link_%bef
        else
            bef => self%list_tail_
        end if
        ! both links must be set, since a copy made by `source` has the links of the original node
        node_ptr%node_link_%bef => bef
        node_ptr%node_link_%nxt => nxt
        if(associated(bef))then
            bef%node_link_%nxt => node_ptr
        else
            self%list_head_ => node_ptr
        end if
        if(associated(nxt))then
            nxt%node_link_%bef => node_ptr
        else
            self%list_tail_ => node_ptr
        end if
        self%n_elements = self%n_elements + 1
        self%n_changes_ = self%n_changes_ + 1
    end subroutine

    subroutine list_t_unlink(self, node_ptr)
        !! detach a node from the list without deallocating it.
        !! The current node moves to the next one if it is detached.
        class(node_list_t), intent(inout) :: self
        class(node_t), pointer, intent(in) :: node_ptr
        if(associated(self%current_node, node_ptr)) self%current_node => node_ptr%node_link_%nxt
        if(associated(node_ptr%node_link_%bef))then
            node_ptr%node_link_%bef%node_link_%nxt => node_ptr%node_link_%nxt
        else
            self%list_head_ => node_ptr%node_link_%nxt
        end if
        if(associated(node_ptr%node_link_%nxt))then
            node_ptr%node_link_%nxt%node_link_%bef => node_ptr%node_link_%bef
        else
            self%list_tail_ => node_ptr%node_link_%bef
        end if
        node_ptr%node_link_%nxt => null()
        node_ptr%node_link_%bef => null()
        self%n_elements = self%n_elements - 1
        self%n_changes_ = self%n_changes_ + 1
    end subroutine

    impure elemental subroutine list_t_copy(left, right)
        !! copy all nodes. The nodes which `left` has are deallocated.
        ! not `recursive`, since `recursive` with `elemental` is a feature of Fortran 2018
        class(node_list_t), intent(inout) :: left
        type(node_list_t), intent(in) :: right
        type(node_list_t) :: copied
        class(node_t), pointer :: node_ptr
        ! do nothing if both are the same list. `right` must be kept, since it is used again for the other
        ! elements in an assignment to an array such as `a = a(1)`
        if(associated(left%list_head_, right%list_head_)) return
        ! `copied` keeps its old value with an option such as `-fno-automatic`
        call copied%nullify()
        ! copy before `clear`, since `right` may be in a node of `left`
        node_ptr => right%list_head_
        do while(associated(node_ptr))
            call copied%push_back(node_ptr)
            node_ptr => node_ptr%node_link_%nxt
        end do
        call left%clear()
        call left%splice(copied)
    end subroutine

    subroutine list_t_push_front(self, node)
        !! add a copy of `node` to the head of the list.
        class(node_list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_copy, nxt
        allocate(node_copy,source=node)
        nxt => self%list_head_
        call list_t_link(self, node_copy, nxt)
    end subroutine

    subroutine list_t_push_back(self, node)
        !! add a copy of `node` to the tail of the list.
        !!
        !! Do not give a function result which is `class(...),allocatable` directly to `node`, since gfortran 15.2
        !! does not deallocate it. Declare the result as `type(...)`, or assign it to a variable first.
        class(node_list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_copy, nxt
        allocate(node_copy,source=node)
        nxt => null()
        call list_t_link(self, node_copy, nxt)
    end subroutine

    subroutine list_t_extend(self, extend_list)
        !! move all nodes of `extend_list` to the tail of the list without copying them.
        !! `extend_list` becomes empty.
        class(node_list_t),intent(inout) :: self
        class(node_list_t),intent(inout) :: extend_list
        if(extend_list%n_elements==0)then
            return
        endif
        if(associated(self%list_head_, extend_list%list_head_))then
            write(self%warning_output_unit,'("SPLICE WARNING :: the nodes of a list can not be moved to the list itself")')
            return
        end if
        if(self%n_elements==0)then
            self%list_head_ => extend_list%list_head_
            self%list_tail_ => extend_list%list_tail_
        else
            self%list_tail_%node_link_%nxt => extend_list%list_head_
            extend_list%list_head_%node_link_%bef => self%list_tail_
            self%list_tail_ => extend_list%list_tail_
        end if
        self%n_elements = self%n_elements + extend_list%n_elements
        self%n_changes_ = self%n_changes_ + 1
        call extend_list%nullify()
    end subroutine

    subroutine list_t_nullify(self)
        !! make the list empty without deallocating its nodes
        class(node_list_t),intent(inout) :: self
        self%list_head_ => null()
        self%list_tail_ => null()
        self%current_node => null()
        self%n_elements = 0
        self%n_changes_ = self%n_changes_ + 1
    end subroutine

    subroutine list_t_insert(self, loc, node)
        !! insert a copy of `node` before the node at `loc`, so that the copy is at `loc`.
        !! `loc` must be the position of an existing node. Use `push_back` to add a node to the tail.
        class(node_list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr, node_copy
        node_ptr => list_t_node_at(self, loc, "INSERT")
        if(.not.associated(node_ptr)) return
        allocate(node_copy,source=node)
        call list_t_link(self, node_copy, node_ptr)
    end subroutine

    subroutine list_t_insert_after(self, loc, node)
        !! insert a copy of `node` after the node at `loc`, so that the copy is at `loc+1`.
        class(node_list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr, node_copy, nxt
        node_ptr => list_t_node_at(self, loc, "INSERT")
        if(.not.associated(node_ptr)) return
        allocate(node_copy,source=node)
        nxt => node_ptr%node_link_%nxt
        call list_t_link(self, node_copy, nxt)
    end subroutine

    subroutine list_t_insert_current(self, node)
        !! insert a copy of `node` before the current node, which does not change.
        class(node_list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr, node_copy
        node_ptr => list_t_current_node(self, "INSERT")
        if(.not.associated(node_ptr)) return
        allocate(node_copy,source=node)
        call list_t_link(self, node_copy, node_ptr)
    end subroutine

    subroutine list_t_insert_after_current(self, node)
        !! insert a copy of `node` after the current node, which does not change.
        class(node_list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr, node_copy, nxt
        node_ptr => list_t_current_node(self, "INSERT")
        if(.not.associated(node_ptr)) return
        allocate(node_copy,source=node)
        nxt => node_ptr%node_link_%nxt
        call list_t_link(self, node_copy, nxt)
    end subroutine

    recursive subroutine list_t_erase_current(self)
        !! deallocate the current node. Then the current node is the next one. There is no current node if the tail
        !! was deallocated.
        class(node_list_t),intent(inout) :: self
        class(node_t),pointer :: node_ptr
        node_ptr => list_t_current_node(self, "ERASE")
        if(.not.associated(node_ptr)) return
        call list_t_unlink(self, node_ptr)
        ! deallocate the node last, since its finalizer may use this list
        deallocate(node_ptr)
    end subroutine

    function list_t_current_node(self, name) result(node_ptr)
        !! pointer to the current node. Show a warning if there is no current node.
        class(node_list_t),intent(in) :: self
        character(len=*),intent(in) :: name !! name of the operation for the message
        class(node_t),pointer :: node_ptr
        node_ptr => self%current_node
        if(.not.associated(node_ptr)) &
            write(self%warning_output_unit,'(a," WARNING :: there is no current node")') name
    end function

    function list_t_node_at(self, loc, name) result(node_ptr)
        !! find the node at `loc` from the nearer end. Show a warning if `loc` is out of range.
        class(node_list_t),intent(in) :: self
        integer,intent(in) :: loc
        character(len=*),intent(in) :: name !! name of the operation for the message
        class(node_t),pointer :: node_ptr
        integer :: i
        node_ptr => null()
        if(loc<=0 .or. self%n_elements < loc)then
            write(self%warning_output_unit,'(a," WARNING :: index[",i0,"] is out of range[",i0,"]")') &
                name,loc,self%n_elements
            return
        end if
        if(loc<=self%n_elements/2)then
            node_ptr => self%list_head_
            do i=2,loc
                node_ptr => node_ptr%node_link_%nxt
            end do
        else
            node_ptr => self%list_tail_
            do i=int(self%n_elements)-1,loc,-1
                node_ptr => node_ptr%node_link_%bef
            end do
        end if
    end function

    recursive subroutine list_t_clear(self)
        !! deallocate all nodes. The finalizer of a node may use this list, which is already empty, or
        !! call `clear` of another list.
        class(node_list_t),intent(inout) :: self
        class(node_t),pointer :: node_ptr, node_ptr_nxt
        node_ptr => self%list_head_
        ! make the list empty first, so that a finalizer can not reach deallocated nodes
        call self%nullify()
        do while(associated(node_ptr))
            node_ptr_nxt => node_ptr%node_link_%nxt
            deallocate(node_ptr)
            node_ptr => node_ptr_nxt
        end do
    end subroutine

    recursive subroutine list_t_remove_idx(self, loc)
        !! deallocate the node at `loc`. The finalizer of a node may call `erase` of another list.
        class(node_list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),pointer :: node_ptr
        node_ptr => list_t_node_at(self, loc, "ERASE")
        if(.not.associated(node_ptr)) return
        call list_t_unlink(self, node_ptr)
        deallocate(node_ptr)
    end subroutine

    subroutine list_t_get_node_ptr(self, loc, node_ptr)
        !! get a pointer to the node at `loc`. `node_ptr` is null if `loc` is out of range.
        !! This follows the links from the nearer end of the list. Use `head` and `next` to visit all nodes of a long
        !! list, since they are much faster.
        class(node_list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),pointer,intent(inout) :: node_ptr
        node_ptr => list_t_node_at(self, loc, "GET")
    end subroutine

    recursive subroutine list_t_get_node_allocatable(self, loc, node_allocatable)
        !! get a copy of the node at `loc`. `node_allocatable` is not allocated if `loc` is out of range.
        !! If the node has a list as its component, the elements of the inner list are not copied but shared.
        !! Get a pointer to such a node instead.
        ! `recursive`, since the finalizer of the old value may call this for another list
        class(node_list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),allocatable,intent(inout) :: node_allocatable
        class(node_t),pointer :: node_ptr
        type(old_node_t),pointer :: old
        ! the old value may have this list, so that it is deallocated after the copy
        allocate(old)
        if(allocated(node_allocatable)) call move_alloc(node_allocatable, old%val)
        node_ptr => list_t_node_at(self, loc, "GET")
        if(associated(node_ptr)) allocate(node_allocatable, source = node_ptr)
        deallocate(old)
    end subroutine

    subroutine list_t_set_current_node_to_head(self)
        !! start an iteration from the head. There is no current node if the list is empty.
        class(node_list_t),intent(inout) :: self
        self%current_node => self%list_head_
    end subroutine

    subroutine list_t_set_current_node_to_tail(self)
        !! start an iteration from the tail. There is no current node if the list is empty.
        class(node_list_t),intent(inout) :: self
        self%current_node => self%list_tail_
    end subroutine

    subroutine list_t_next_node(self, status)
        !! move to the next node. After the tail, there is no current node.
        class(node_list_t),intent(inout) :: self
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
        class(node_list_t),intent(inout) :: self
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
        class(node_list_t),intent(inout) :: self
        class(node_t),pointer,intent(inout) :: node_ptr
        node_ptr => self%current_node
    end subroutine

    recursive subroutine list_t_get_current_node_allocatable(self, node_allocatable)
        !! get a copy of the current node. `node_allocatable` is not allocated if there is no current node.
        !! If the node has a list as its component, the elements of the inner list are not copied but shared.
        !! Get a pointer to such a node instead.
        ! `recursive`, since the finalizer of the old value may call this for another list
        class(node_list_t),intent(inout) :: self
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
        class(node_list_t), intent(in) :: self
        if(associated(self%current_node))then
            list_t_is_current_node_null = .false.
        else
            list_t_is_current_node_null = .true.
        end if
    end function

    subroutine list_t_get_pointers(self, nodes)
        !! make an array of pointers to all nodes, in the order from the head
        class(node_list_t),intent(in) :: self
        type(node_pointer_t),allocatable,intent(out) :: nodes(:)
        class(node_t),pointer :: node_ptr
        integer :: i
        allocate(nodes(self%n_elements))
        node_ptr => self%list_head_
        do i=1,size(nodes)
            nodes(i)%ptr => node_ptr
            node_ptr => node_ptr%node_link_%nxt
        end do
    end subroutine

    recursive subroutine list_t_sort(self, passdata, comp)
        !! sort the nodes (merge sort). The order of two nodes is kept if they are equal.
        !!
        !! Use it with the keyword of the argument, such as `call list%sort(comp=is_less)`. `comp(one,two)` is true
        !! if `one` must be before `two`, like the comparison function of `std::list` of C++.
        !!
        !! `comp` must give the order of any two nodes, since not all pairs are compared.
        !!
        !! The nodes are not copied, and pointers to them are still available. The current node is the same node
        !! after the sort.
        !!
        !! `comp` must not add nodes to this list or remove them. If it does, a warning is shown and the nodes are
        !! not sorted.
        ! `comp` is not the first argument, so that a call without the keyword is an error. `sort` of
        ! `any_list_t` takes a function with the opposite meaning without the keyword.
        class(node_list_t),intent(inout),target :: self
        class(*),intent(in),optional :: passdata !! additional data given to `comp`
        procedure(node_comp_func) :: comp !! function which has the `node_comp_func` interface
        type(node_pointer_t),allocatable :: nodes(:), work(:)
        class(node_t),pointer :: bef
        integer(int64) :: n_changes
        integer :: i
        logical :: is_changed
        if(self%n_elements<=1) return
        n_changes = self%n_changes_
        call list_t_get_pointers(self, nodes)
        allocate(work(size(nodes)/2))
        call sort_nodes(self, n_changes, nodes, work, comp, is_changed, passdata)
        if(is_changed)then
            ! no link has been changed here, so that the list can be used as it is
            write(self%warning_output_unit,'("SORT WARNING :: the list was changed by `comp`, and is not sorted")')
            return
        end if
        ! connect the nodes in the new order
        bef => null()
        do i=1,size(nodes)
            nodes(i)%ptr%node_link_%bef => bef
            nodes(i)%ptr%node_link_%nxt => null()
            if(associated(bef)) bef%node_link_%nxt => nodes(i)%ptr
            bef => nodes(i)%ptr
        end do
        self%list_head_ => nodes(1)%ptr
        self%list_tail_ => bef
        self%n_sorts_ = self%n_sorts_ + 1
    end subroutine

    recursive subroutine sort_nodes(list, n_changes, nodes, work, comp, is_changed, passdata)
        !! sort an array of pointers by merge sort.
        !! It stops when `comp` changed the list, since the pointers may point to deallocated nodes.
        class(node_list_t),intent(in),target :: list !! list which has the nodes
        integer(int64),intent(in) :: n_changes !! `n_changes_` of the list before the sort
        type(node_pointer_t),intent(inout) :: nodes(:)
        type(node_pointer_t),intent(inout) :: work(:) !! work area, which needs a half size of `nodes`
        procedure(node_comp_func) :: comp
        logical,intent(out) :: is_changed !! true if `comp` changed the list. `nodes` is not sorted then
        class(*),intent(in),optional :: passdata
        integer :: half, left, right, i
        logical :: is_swap
        is_changed = .false.
        half = size(nodes)/2
        if(half==0) return
        call sort_nodes(list, n_changes, nodes(:half), work, comp, is_changed, passdata)
        if(is_changed) return
        call sort_nodes(list, n_changes, nodes(half+1:), work, comp, is_changed, passdata)
        if(is_changed) return
        is_swap = comp(nodes(half+1)%ptr, nodes(half)%ptr, passdata)
        is_changed = list%n_changes_/=n_changes
        ! nothing to do if the two halves are already in the correct order
        if(is_changed .or. .not.is_swap) return
        ! merge the left half, which is moved to `work`, and the right half
        do i=1,half
            work(i)%ptr => nodes(i)%ptr
        end do
        left = 1
        right = half+1
        do i=1,size(nodes)
            if(left>half) exit ! the rest of the right half is already in place
            if(right<=size(nodes))then
                is_swap = comp(nodes(right)%ptr, work(left)%ptr, passdata)
                is_changed = list%n_changes_/=n_changes
                if(is_changed) return
                if(is_swap)then
                    nodes(i)%ptr => nodes(right)%ptr
                    right = right+1
                    cycle
                end if
            end if
            nodes(i)%ptr => work(left)%ptr
            left = left+1
        end do
    end subroutine

    recursive subroutine list_t_remove_if(self, pred, passdata, n_removed)
        !! deallocate all nodes for which `pred` returns true. If the current node is deallocated, the next one which
        !! is left in the list is the current node.
        !!
        !! `pred` is called once for each node in the order from the head, before any node is deallocated.
        !!
        !! `pred` must not add nodes to this list, remove them or sort the list. If it does, a warning is shown and
        !! `remove_if` deallocates no node.
        class(node_list_t),intent(inout),target :: self
        procedure(node_pred_func) :: pred !! function which has the `node_pred_func` interface
        class(*),intent(in),optional :: passdata !! additional data given to `pred`
        integer,intent(out),optional :: n_removed !! number of deallocated nodes
        type(node_list_t) :: removed
        logical,allocatable :: is_removed(:)
        class(node_t),pointer :: node_ptr, nxt
        integer(int64) :: n_changes, n_sorts
        integer :: i
        n_changes = self%n_changes_
        n_sorts = self%n_sorts_
        allocate(is_removed(self%n_elements))
        node_ptr => self%list_head_
        do i=1,size(is_removed)
            is_removed(i) = pred(node_ptr, passdata)
            if(self%n_changes_/=n_changes .or. self%n_sorts_/=n_sorts)then
                ! `node_ptr` may be deallocated here, or `is_removed` belongs to the old order
                write(self%warning_output_unit,'("REMOVE WARNING :: the list was changed by `pred`. No node is removed")')
                if(present(n_removed)) n_removed = 0
                return
            end if
            node_ptr => node_ptr%node_link_%nxt
        end do
        ! move the nodes to another list, and deallocate them last, since their finalizers may use this list
        call removed%nullify()
        node_ptr => self%list_head_
        do i=1,size(is_removed)
            nxt => node_ptr%node_link_%nxt
            if(is_removed(i))then
                call list_t_unlink(self, node_ptr)
                call list_t_link(removed, node_ptr, null())
            end if
            node_ptr => nxt
        end do
        if(present(n_removed)) n_removed = removed%size()
        call removed%clear()
    end subroutine

    recursive subroutine list_t_apply(self, applyproc, passdata, parallel)
        !! call `applyproc` for each node of the list
        !!
        !! The nodes are processed in the order from the head. If `parallel` is true, they are processed by the
        !! threads of OpenMP in any order. This library must be compiled with OpenMP (`-fopenmp`) for that.
        !! Otherwise `parallel` has no effect.
        !!
        !! `applyproc` must not add nodes to this list or remove them. If it does, a warning is shown and the rest
        !! of the nodes are not processed. This can not be detected safely if `parallel` is true.
        !!
        !! If `parallel` is true, `applyproc` is called by several threads at the same time. Use `critical` or
        !! `atomic` of OpenMP in it to change a variable other than `node` and local variables. Do not use
        !! procedures which move the current node of this list, such as `next`.
        class(node_list_t),intent(inout),target :: self
        procedure(node_apply_proc) :: applyproc !! procedure which has the `node_apply_proc` interface
        class(*),intent(in),optional :: passdata !! additional data given to `applyproc`
        logical,intent(in),optional :: parallel !! true to use OpenMP. The default is false
        type(node_pointer_t),allocatable :: nodes(:)
        integer(int64) :: n_changes
        integer :: chunk, i
        logical :: is_parallel
        is_parallel = .false.
        if(present(parallel)) is_parallel = parallel
        n_changes = self%n_changes_
        ! threads can not share the work by following the links, so that an array is used
        call list_t_get_pointers(self, nodes)
        if(is_parallel)then
            ! The time for each node may differ, so that a thread takes the next nodes when it is free.
            ! It takes several nodes at once from a long list, since taking them one by one is slow.
            chunk = max(1, size(nodes)/1000)
            !$omp parallel do schedule(dynamic,chunk)
            do i=1,size(nodes)
                call applyproc(nodes(i)%ptr, passdata)
            end do
            !$omp end parallel do
        else
            do i=1,size(nodes)
                call applyproc(nodes(i)%ptr, passdata)
                ! the rest of `nodes` may point to deallocated nodes
                if(self%n_changes_/=n_changes) exit
            end do
        end if
        if(self%n_changes_/=n_changes) &
            write(self%warning_output_unit,'("APPLY WARNING :: the list was changed by `applyproc`")')
    end subroutine
end module

module m_linkedlist
    !! deprecated: true
    !!
    !! old names of the types in `flinkedlist__node`. Use the module `flinkedlist` instead.
    !!
    !! `list_t` is `node_list_t`. It is not another type but only another name, so that a list can be passed between
    !! programs which use the old name and the new name.
    ! deprecated: delete this module in version 2.0, and rename this file to `flinkedlist__node.f90`. Until then the
    ! file has the old name, since it may be compiled without fpm.
    use flinkedlist__node, list_t => node_list_t
    implicit none
    public
end module
