module m_linkedlist
    use iso_fortran_env
    implicit none
    private

    public node_t, list_t

    type,abstract :: node_t
        class(node_t),pointer,private :: nxt => null()
        class(node_t),pointer,private :: bef => null()
    end type

    type :: list_t
        !! doubly linked list of nodes which extend `node_t`
        !!
        !! @note
        !! Nodes are not deallocated automatically. Call `clear` before a list goes out of scope.
        integer(int64),private :: n_elements = 0
        class(node_t),pointer,private :: head => null()
        class(node_t),pointer,private :: tail => null()
        class(node_t),pointer,private :: current_node => null() ! for iteration
        integer,private :: warning_output_unit = error_unit
    contains
        ! private procedures
        procedure,private :: get_current_node_ptr => list_t_get_current_node_ptr
        procedure,private :: get_current_node_allocatable => list_t_get_current_node_allocatable
        procedure,private :: get_node_ptr => list_t_get_node_ptr
        procedure,private :: get_node_allocatable => list_t_get_node_allocatable
        procedure,non_overridable,private :: nullify => list_t_nullify
        procedure,non_overridable,private :: unlink => list_t_unlink
        procedure,non_overridable,private :: copy => list_t_copy
        ! public procedures
        procedure,non_overridable,public :: entries => get_the_numver_of_entries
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
        generic,public :: assignment(=) => copy ! deep copy
        generic,public :: get_nodeclass => get_node_ptr, get_node_allocatable
        generic,public :: get_current_nodeclass => get_current_node_ptr, get_current_node_allocatable 
    end type

    contains

    integer(int64) function get_the_numver_of_entries(self)
        class(list_t),intent(in) :: self
        get_the_numver_of_entries = self%n_elements
    end function

    subroutine list_t_pop_tail(self, node_ptr)
        !! take the last node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%tail
        if(associated(node_ptr)) call self%unlink(node_ptr)
    end subroutine

    subroutine list_t_pop_head(self, node_ptr)
        !! take the first node out of the list. `node_ptr` is null if the list is empty.
        !! The node must be deallocated by the caller.
        class(list_t), intent(inout) :: self
        class(node_t), pointer :: node_ptr
        node_ptr => self%head
        if(associated(node_ptr)) call self%unlink(node_ptr)
    end subroutine

    subroutine list_t_unlink(self, node_ptr)
        !! detach a node from the list without deallocating it.
        !! The current node moves to the next one if it is detached.
        class(list_t), intent(inout) :: self
        class(node_t), pointer, intent(in) :: node_ptr
        if(associated(self%current_node, node_ptr)) self%current_node => node_ptr%nxt
        if(associated(node_ptr%bef))then
            node_ptr%bef%nxt => node_ptr%nxt
        else
            self%head => node_ptr%nxt
        end if
        if(associated(node_ptr%nxt))then
            node_ptr%nxt%bef => node_ptr%bef
        else
            self%tail => node_ptr%bef
        end if
        node_ptr%nxt => null()
        node_ptr%bef => null()
        self%n_elements = self%n_elements - 1
    end subroutine

    subroutine list_t_copy(left, right)
        !! copy all nodes. The nodes which `left` has are deallocated.
        class(list_t), intent(inout) :: left
        type(list_t), intent(in) :: right
        type(list_t) :: copied
        class(node_t), pointer :: node_ptr
        ! copy before `clear`, since `left` and `right` may be the same list
        node_ptr => right%head
        do while(associated(node_ptr))
            call copied%append(node_ptr)
            node_ptr => node_ptr%nxt
        end do
        call left%clear()
        left%head => copied%head
        left%tail => copied%tail
        left%n_elements = copied%n_elements
    end subroutine

    subroutine list_t_append(self, node)
        class(list_t),intent(inout) :: self
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_copy
        allocate(node_copy,source=node)
        ! `node` may be a copy of a node in a list, so that its links must be reset
        node_copy%nxt => null()
        node_copy%bef => null()
        ! add data to the tail position
        if(.not.associated(self%tail))then
            self%head => node_copy
            self%tail => node_copy
        else
            node_copy%bef => self%tail
            self%tail%nxt => node_copy
            self%tail => node_copy
        endif
        self%n_elements = self%n_elements + 1
    end subroutine

    subroutine list_t_extend(self, extend_list)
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
            self%tail%nxt => extend_list%head
            extend_list%head%bef => self%tail
            self%tail => extend_list%tail
        end if
        self%n_elements = self%n_elements + extend_list%n_elements
        call extend_list%nullify()
    end subroutine

    subroutine list_t_nullify(self)
        class(list_t),intent(inout) :: self
        ! nullify extend_list
        self%head => null()
        self%tail => null()
        self%current_node => null()
        self%n_elements = 0
    end subroutine

    subroutine list_t_insert(self, loc, node)
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),intent(in) :: node
        class(node_t),pointer :: node_ptr
        class(node_t),pointer :: node_copy
        integer :: i
        allocate(node_copy,source=node)
        ! add data to the tail position
        if(loc<=0 .or. self%n_elements < loc)then
            write(self%warning_output_unit,'("INSERT WARNING :: index[",i0,"] is out of range[",i0,"]")') loc,self%n_elements
            return
        end if
        if(loc==1)then
            node_copy%bef => null()
            node_copy%nxt => self%head
            self%head => node_copy
            node_copy%nxt%bef => node_copy
            self%n_elements = self%n_elements + 1
            return
        end if
        node_ptr => self%head
        do i=2,loc-1
            node_ptr => node_ptr%nxt
        end do
        node_copy%bef => node_ptr
        node_copy%nxt => node_ptr%nxt
        node_ptr%nxt%bef => node_copy
        node_ptr%nxt => node_copy
        self%n_elements = self%n_elements + 1
    end subroutine

    subroutine list_t_clear(self)
        class(list_t),intent(inout) :: self
        class(node_t),pointer :: node_ptr, node_ptr_nxt
        node_ptr => self%head
        do while(associated(node_ptr)) 
            node_ptr_nxt => node_ptr%nxt
            deallocate(node_ptr)
            self%n_elements = self%n_elements - 1
            node_ptr => node_ptr_nxt
        end do
        self%head => null()
        self%tail => null()
        self%current_node => null()
    end subroutine

    subroutine list_t_remove_idx(self, loc)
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
                node_ptr => node_ptr%nxt
            end do
        end if
        call self%unlink(node_ptr)
        deallocate(node_ptr)
    end subroutine

    subroutine list_t_get_node_ptr(self, loc, node_ptr)
        !! `node_ptr` is null if `loc` is out of range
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
            node_ptr => node_ptr%nxt
        end do
    end subroutine

    subroutine list_t_get_node_allocatable(self, loc, node_allocatable)
        !! `node_allocatable` is not allocated if `loc` is out of range
        class(list_t),intent(inout) :: self
        integer,intent(in) :: loc
        class(node_t),allocatable,intent(inout) :: node_allocatable
        class(node_t),pointer :: node_ptr
        if(allocated(node_allocatable)) deallocate(node_allocatable)
        call self%get_nodeclass(loc, node_ptr)
        if(associated(node_ptr)) allocate(node_allocatable, source = node_ptr)
    end subroutine

    subroutine list_t_set_current_node_to_head(self)
        class(list_t),intent(inout) :: self
        self%current_node => self%head
    end subroutine

    subroutine list_t_set_current_node_to_tail(self)
        class(list_t),intent(inout) :: self
        self%current_node => self%tail
    end subroutine

    subroutine list_t_next_node(self, status)
        class(list_t),intent(inout) :: self
        integer,intent(out),optional :: status
        integer :: i_status
        if(.not.associated(self%current_node))then
          if(present(status)) status = 1
          return
        end if
        if(associated(self%current_node%nxt))then
          self%current_node => self%current_node%nxt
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
        class(list_t),intent(inout) :: self
        integer,intent(out),optional :: status
        integer :: i_status
        if(.not.associated(self%current_node))then
          if(present(status)) status = 1
          return
        end if
        if(associated(self%current_node%bef))then
          self%current_node => self%current_node%bef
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
        class(list_t),intent(inout) :: self
        class(node_t),pointer,intent(inout) :: node_ptr
        node_ptr => self%current_node
    end subroutine

    subroutine list_t_get_current_node_allocatable(self, node_allocatable)
        class(list_t),intent(inout) :: self
        class(node_t),allocatable,intent(inout) :: node_allocatable
        class(node_t),pointer :: node_ptr
        node_ptr => self%current_node
        if(allocated(node_allocatable)) deallocate(node_allocatable)
        if(associated(node_ptr))then
            allocate(node_allocatable, source = node_ptr)
        end if
    end subroutine

    logical function list_t_is_current_node_null(self)
        class(list_t), intent(in) :: self
        if(associated(self%current_node))then
            list_t_is_current_node_null = .false.
        else
            list_t_is_current_node_null = .true.
        end if
    end function
end module