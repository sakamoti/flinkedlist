module flinkedlist__any
  !! list whose elements can be data of any type (`any_list_t`)
  !!
  !! Use the module `flinkedlist`, which has this module and `flinkedlist__node`.
  use iso_fortran_env
  implicit none
  private
  !-- subroutines
  public any_show        ! the routine showing `class(*)` data
  !-- function interfaces
  public any_comp_func   ! function interface for `comp` of `sort`
  public any_pred_func   ! function interface for `remove_if`
  public any_apply_proc  ! subroutine interface for a procedure applied to each element
  public any_show_proc   ! function interface for print `class(*)` data object

  !-- reasons why `any_iterator_t` points no element
  integer,parameter :: not_positioned = 0  ! initialized with an empty list
  integer,parameter :: past_the_end = 1    ! the last element was deleted
  integer,parameter :: element_removed = 2 ! the element was deleted by another operation
  !-- quadruple precision. real64 is used as a dummy if real128 is not supported
  integer,parameter :: quad = merge(real128,real64,real128>0)
  !-- UCS-4 character. the default kind is used as a dummy if it is not supported
  integer,parameter :: ucs4 = merge(selected_char_kind("ISO_10646"),kind("a"),selected_char_kind("ISO_10646")>0)
  !-- the newest number given by `new_serial`
  integer(int64),save :: last_serial = 0

  ! Note: the names of private components and procedures also collide with the names in extended types.
  ! When you add one to a type which users can extend, choose an unusual name such as `list_version_`.

  type,private :: node
    !* Objects of list elements
    ! 
    !  this is internal data structure in the list
    ! @note fortran2003 and 2008 features are needed
    ! @note do not assign a node to another node. `obj` would be shared and deallocated twice.
    class(*)  ,pointer,private :: obj=>null() !! data pointer
    type(node),pointer,private :: nxt=>null() !! link to the next node
    type(node),pointer,private :: bef=>null() !! link to the before(previous) node
    integer(int64),private :: id=0            !! unique number in the program
    contains
      final :: node_final
  end type

  type,private :: obj_pointer_type
    !! pointer to the data of an element, which is used by `sort` and `apply`
    ! `node` can not be used for this, since its finalizer deallocates `obj`
    class(*),pointer :: obj=>null()
  end type

  type,private :: old_value_type
    !! the old value of a variable which was given a new value
    ! This is always allocated by a pointer. A local variable `class(*),allocatable` is not initialized in a
    ! `recursive` procedure, if gfortran 15.2 is used with `-fno-automatic`.
    class(*),allocatable :: val
  end type

  type,public :: any_iterator_t
    !* operator which points to an element of a list
    ! 
    ! It must be initialized before use, so that it points to an element of a list.
    ! Call `init` to initialize it.
    ! 
    ! If the element is deleted by another operation, it points to nothing until `head`, `tail` or `init` is called.
    ! However, it can not detect that the list itself no longer exists.
    ! After the list is deallocated, call `init` before use, even if the list is allocated again.
    ! 
    ! If elements are lists, do not assign an array made by `listarray` to another variable.
    ! The inner lists would be shared and deallocated twice. Call `listarray` again instead.
    ! An empty string in the array also stops the program with gfortran 15.2.
    ! (A defined assignment can not solve this, since `x=x` then accesses freed memory with gfortran 15.2.
    ! For a similar reason there is no finalizer: gfortran 15.2 finalizes the array which a function returned
    ! after it was deallocated)
    type(node)  ,pointer,private :: pos => null()  !! pointer to the element of the list
    class(any_list_t),pointer,private :: parent=>null() !! pointer to the parent list
    class(*),allocatable,private :: op_copied_ !! copy of an element made by `listarray` (it does not belong to the list)
    integer(int64),private :: op_pos_id_=0       !! number of the element
    integer(int64),private :: op_list_version_=0 !! `list_version_` of the parent list when the element was checked last
    integer,private :: op_null_reason_=not_positioned !! reason why `pos` is null
    contains
      procedure,non_overridable,public :: init    => node_operator_type_init !! initialization
      procedure,non_overridable,public :: head    => node_operator_type_head !! move to the head of the list
      procedure,non_overridable,public :: tail    => node_operator_type_tail !! move to the tail of the list
      procedure,non_overridable,public :: next    => node_operator_type_next !! move to the next element
      procedure,non_overridable,public :: prev    => node_operator_type_previous !! move to the previous element
      procedure,non_overridable,public :: show => node_show !! show node value
      procedure,non_overridable,public :: get_ptr  => node_operator_type_getobj_ptr   !! get a pointer to the element
      procedure,non_overridable,public :: get_alloc  => node_operator_type_getobj_alloc   !! get a copy of the element
  end type

  type,public :: any_list_t
    !! doubly linked list object
    !!
    !! @note
    !! `any_list_t` can be an element (it is copied), but a type which has `any_list_t` as its component can not.
    !! The list in the component would be shared without being copied, and deallocated twice.
    !! For the same reason, a type whose finalizer deallocates its pointer component can not be an element.
    !!
    !! @note
    !! With gfortran 15.2, use `class(your_type),allocatable` for a component of its own type (such as a tree),
    !! since the inner values of `type(your_type),allocatable` are shared without being copied. An element can
    !! not have an empty string in a `class(*),allocatable` component. Use `character(:),allocatable` instead.
    !!
    !! @note
    !! If a type has `any_list_t` as its component or extends `any_list_t`, call `clear` for the left side before
    !! an assignment of the type, or assign each component. Otherwise gfortran 15.2 deallocates the old elements
    !! twice. It also deallocates the elements of the original lists after `cshift`, `reshape`, `pack` or
    !! `spread` of an array of lists, and after an array constructor of a type which has a list.
    !!
    !! @note
    !! Do not change a list which is a dummy argument with the `value` attribute, since it shares the elements
    !! with the actual argument. Do not use a list in a `private` or `firstprivate` clause of OpenMP. Declare it in
    !! a `block` or a procedure inside the parallel region, since gfortran 15.2 does not initialize a `private` list.
    !!
    !! @note
    !! If a function returns `any_list_t`, assign the result to a variable first (`b=f()`). gfortran 15.2 does not
    !! deallocate the elements of the result if the function is called in an expression or an array constructor.
    !!
    !! @note
    !! Avoid `clear`, an assignment to a list, and `init` and `head` of an operator in the finalizer of an
    !! element. They are not `recursive`, but the finalizer may be called in the same procedure.
    type(node),pointer,private :: head=>null() !! list head
    type(node),pointer,private :: list_tail_=>null() !! list tail
    integer,private :: num=0         !! number of elements in the list
    integer(int64),private :: list_version_=0 !! changed when elements are removed. 0 if no element was ever added
    ! This is separate from `list_version_`, since the list can be sorted in the procedure given to `apply` or `sort`.
    integer(int64),private :: list_n_sorts_=0 !! number of times the elements were sorted
    contains
      final :: list_final !! destructor of any_list_t
      ! `recursive` with `elemental` is a feature of Fortran 2018, so that there is a procedure for each rank
      final :: list_final1,list_final2,list_final3,list_final4,list_final5,list_final6,list_final7
      final :: list_final8,list_final9,list_final10,list_final11,list_final12,list_final13,list_final14,list_final15
      ! The names are the same as those of `std::list` of C++, if it has the same operation
      procedure,non_overridable,public :: size      => list_count_node
        !! number of elements in the list (function,pure elemental)
      procedure,non_overridable,public :: clear     => list_delall
        !! delete all elements (subroutine,impure elemental)
      procedure,non_overridable,public :: push_front => list_push_front
        !! add an element to the head (subroutine)
      procedure,non_overridable,public :: push_back => list_push_back
        !! add an element to the tail (subroutine)
      procedure,non_overridable,public :: pop_front => list_pop_front
        !! take the first element out of the list (subroutine)
      procedure,non_overridable,public :: pop_back  => list_pop_back
        !! take the last element out of the list (subroutine)
      ! A position is an operator or an index, which is 1 for the head
      procedure,non_overridable,private :: list_insert_node_        => list_insert
      procedure,non_overridable,private :: list_insert_index_       => list_insert_index
      procedure,non_overridable,private :: list_insert_after_node_  => list_insert_after
      procedure,non_overridable,private :: list_insert_after_index_ => list_insert_after_index
      procedure,non_overridable,private :: list_erase_node_         => node_delete
      procedure,non_overridable,private :: list_erase_index_        => list_erase_index
      generic,public :: insert       => list_insert_node_,list_insert_index_
        !! add an element before the specified position (subroutine)
      generic,public :: insert_after => list_insert_after_node_,list_insert_after_index_
        !! add an element after the specified position (subroutine)
      generic,public :: erase        => list_erase_node_,list_erase_index_
        !! delete an element (subroutine)
      procedure,non_overridable,public :: remove_if => list_remove_if
        !! delete all elements which match a condition (subroutine)
      procedure,non_overridable,public :: get_ptr   => list_get_ptr
        !! get a pointer to the element at an index (subroutine)
      procedure,non_overridable,public :: get_alloc => list_get_alloc
        !! get a copy of the element at an index (subroutine)
      procedure,non_overridable,public :: splice    => list_splice
        !! move all elements of another list to the tail (subroutine)
      procedure,non_overridable,public :: sort      => list_sort
        !! sort elements by using a user defined function (subroutine)
      procedure,non_overridable,public :: apply     => list_apply
        !! call a user defined procedure for each element, also in parallel (subroutine)
      procedure,non_overridable,public :: showall   => list_showall
        !! show all elements (subroutine)
      procedure,non_overridable,public :: listarray => list_elem_pointer_array
        !! make an array of copies of the elements (function)
      procedure,non_overridable,public :: listarray_ptr => list_elem_pointer_array_ptr
        !! make an array of pointers to the elements (function)
      procedure,non_overridable,nopass,public :: show => node_show
        !! show one specified element (subroutine)
      ! old names, which are kept for compatibility. `deprecated: true` is shown as a label by ford
      procedure,non_overridable,public :: append    => list_append
        !! deprecated: true
        !!
        !! use `push_front`, or `insert_after` instead of `addloc` (subroutine)
      procedure,non_overridable,public :: delete    => node_delete
        !! deprecated: true
        !!
        !! use `erase` (subroutine)
      procedure,non_overridable,public :: delall    => list_delall
        !! deprecated: true
        !!
        !! use `clear` (subroutine,impure elemental)
      procedure,non_overridable,public :: count     => list_count_node
        !! deprecated: true
        !!
        !! use `size` (function,pure elemental)
      procedure,non_overridable,private :: copy      => list_copy
        !! procedure for the user defined assignment
      generic :: assignment(=) => copy
        !! user defined assignment (copy of a list)
  end type

  interface
    function any_comp_func(one,two,passdata)result(is_less)
      !! function interface to sort a list (`comp` of `sort`), like the comparison function of `std::list` of C++
      class(*),intent(in) :: one !! element 1 to compare
      class(*),intent(in) :: two !! element 2 to compare
      class(*),intent(in),optional :: passdata !! additional data for the comparison
      logical :: is_less !! TRUE if `one` must be before `two`. FALSE if they are equal, to keep their order
    end function
    function list_sort_func(one,two,passdata)result(is_swap)
      !! deprecated: true
      !!
      !! function interface to sort a list (`func` of `sort`). Its result has the opposite meaning
      ! This is private. `m_unlimited_polymorphic_linkedlist` has the same interface for users
      class(*),intent(in) :: one !! element 1 to compare
      class(*),intent(in) :: two !! element 2 to compare
      class(*),intent(in),optional :: passdata !! additional data for the comparison
      logical :: is_swap !! TRUE if `two` should be before `one`. FALSE if they are equal, to keep their order
    end function
    function any_pred_func(obj,passdata)result(is_removed)
      !! function interface to choose the elements which `remove_if` deletes
      class(*),intent(in) :: obj !! data of an element
      class(*),intent(in),optional :: passdata !! used if additional data is needed
      logical :: is_removed !! TRUE to delete the element
    end function
    subroutine any_apply_proc(obj,passdata)
      !! procedure which `apply` calls for each element
      class(*),intent(inout) :: obj !! element of a list. Its value can be changed, but its type can not
      class(*),intent(in),optional :: passdata !! used if additional data is needed
    end subroutine
    subroutine any_show_proc(obj,passdata,fid)
      !! procedure to show a user defined type in `any_show`
      class(*),intent(in) :: obj !! object to show (element of a list)
      class(*),intent(in),optional :: passdata !! used if additional data is needed
      integer ,intent(in),optional :: fid !! file id
    end subroutine
  end interface

  !------------------------------------------------------------
  contains
    function new_serial()result(n)
      !* return a number which is unique in the program
      !
      !  If each list counted from 0, a list reset by `intent(out)` etc. would use the same numbers again,
      !  and `any_iterator_t` could not detect that it points to a deallocated element.
      integer(int64) :: n
      !$omp atomic capture
      last_serial=last_serial+1
      n=last_serial
      !$omp end atomic
    end function
    !--------------------------------
    impure elemental subroutine node_operator_type_init(self,list)
      class(any_iterator_t),intent(inout) :: self
      class(any_list_t),intent(in),target :: list
      self%parent=>list
      call self%head() ! `pos` is null if the list is empty
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_head(self)
      !! move to the head of the list
      class(any_iterator_t),intent(inout) :: self !! any_iterator_t
      call node_operator_type_check_parent(self)
      if(allocated(self%op_copied_))deallocate(self%op_copied_)
      self%op_list_version_=self%parent%list_version_
      self%op_null_reason_=not_positioned
      self%pos=>null()
      if(associated(self%parent%head))call node_operator_type_move(self,self%parent%head)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_tail(self)
      !! move to the tail of the list
      class(any_iterator_t),intent(inout) :: self
      type(node),pointer :: inode
      if(allocated(self%op_copied_))return ! the parent list may no longer exist
      call node_operator_type_update(self)
      if(.not.associated(self%pos))call self%head()
      if(.not.associated(self%pos))return
      inode=>self%parent%list_tail_
      call node_operator_type_move(self,inode)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_next(self)
      !! move to the next element. If there is no next element, the operator stays at the tail.
      class(any_iterator_t),intent(inout),target :: self
      if(allocated(self%op_copied_))return ! the parent list may no longer exist
      call node_operator_type_update(self)
      if(.not.associated(self%pos))then
        call node_operator_type_restart(self)
      else if(associated(self%pos%nxt))then
        call node_operator_type_move(self,self%pos%nxt)
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_previous(self)
      !! move to the previous element. If there is no previous element, the operator stays at the head.
      class(any_iterator_t),intent(inout),target :: self
      if(allocated(self%op_copied_))return ! the parent list may no longer exist
      call node_operator_type_update(self)
      if(.not.associated(self%pos))then
        call node_operator_type_restart(self)
      else if(associated(self%pos%bef))then
        call node_operator_type_move(self,self%pos%bef)
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_restart(self)
      !* return an operator which points to nothing to an element, when `next` or `prev` is called
      ! 
      !  - initialized with an empty list: move to the head of the list.
      !  - the last element was deleted: move to the new tail.
      !  - the element was deleted by another operation: show an error and do nothing, since the position is unknown.
      !  .
      class(any_iterator_t),intent(inout) :: self
      select case(self%op_null_reason_)
      case(element_removed)
        write(error_unit,'("ERROR: the element was already deleted. call `head`, `tail` or `init`")')
      case(past_the_end)
        call self%tail()
      case default
        call self%head()
      end select
    end subroutine
    !--------------------------------
    subroutine node_operator_type_move(self,to)
      !! move to the element `to` of the parent list
      class(any_iterator_t),intent(inout) :: self
      type(node),pointer,intent(in) :: to
      type(node),pointer :: inode
      inode=>to ! `to` may be a component of `self%pos`
      self%pos=>inode
      self%op_pos_id_=inode%id
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_update(self)
      !* check whether the element still exists, if elements of the parent list were removed
      ! 
      !  If it does not exist, the operator points to nothing.
      class(any_iterator_t),intent(inout) :: self
      call node_operator_type_check_parent(self)
      if(self%op_list_version_==self%parent%list_version_)return
      if(associated(self%pos))then
        self%pos=>list_find_node(self%parent,self%op_pos_id_)
        if(.not.associated(self%pos))self%op_null_reason_=element_removed
      endif
      self%op_list_version_=self%parent%list_version_
    end subroutine
    !--------------------------------
    subroutine node_operator_type_getobj_ptr(self,ptr)
      !! return a pointer which directly points to the element
      !!@note
      !! This routine returns a pointer to the element itself in the list,
      !! so that a change through the pointer is directly reflected in the list.
      !! `ptr` is null if there is no element.
      class(any_iterator_t),intent(in),target :: self !! operator
      class(*),pointer,intent(inout) :: ptr !! pointer to the unlimited polymorphic object
      type(node),pointer :: inode
      ptr=>null()
      if(allocated(self%op_copied_))then
        ptr=>self%op_copied_
        return
      endif
      if(.not.associated(self%pos))return
      if(self%op_list_version_==self%parent%list_version_)then
        inode=>self%pos
      else
        inode=>list_find_node(self%parent,self%op_pos_id_)
      endif
      if(associated(inode))ptr=>inode%obj
    end subroutine
    !--------------------------------
    recursive subroutine node_operator_type_getobj_alloc(self,res)
      !! return a copy of the element
      !!@note
      !! `res` is newly allocated by this routine,
      !! so that a change of its value is not reflected in the list.
      !! `res` is not allocated if there is no element.
      class(any_iterator_t),intent(in),target :: self !! operator which points to an element of a list
      class(*),allocatable,intent(inout) :: res !! unlimited polymorphic object (copy of the element)
      class(*),pointer :: ptr
      type(old_value_type),pointer :: old
      ! `res` may have the list which has the element, so that the old value is deallocated after the copy.
      ! `move_alloc` can be used here, though it loses the length of a string, since `old` is only deallocated
      allocate(old)
      if(allocated(res))call move_alloc(res,old%val)
      call self%get_ptr(ptr)
      if(associated(ptr))call copy_to_allocatable(res,ptr)
      deallocate(old)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_check_parent(elpt)
      !! check whether the operator has a parent list. The program stops with an error if it does not.
      class(any_iterator_t),intent(in) :: elpt !! operator
      if(.not.associated(elpt%parent))then
        error stop "ERROR: any_iterator_t is not initialized. call `init` first"
      endif
    end subroutine
    !--------------------------------
    recursive subroutine node_final(self)
      !! destructor for a node type
      type(node),intent(inout) :: self !< self object
      if(associated(self%obj))deallocate(self%obj)
      self%nxt=>null()
      self%bef=>null()
    end subroutine
    !--------------------------------
    recursive subroutine node_show(mydata,showproc,passdata,fid)
      !! show the object which the operator points to
      class(any_iterator_t),intent(inout),target :: mydata !! operator
      procedure(any_show_proc),optional :: showproc !! procedure which has the `any_show_proc` interface
      class(*),intent(in),optional :: passdata !! optional data used to show the object
      integer ,intent(in),optional :: fid !! file id
      class(*),pointer :: ptr
      call mydata%get_ptr(ptr)
      if(.not.associated(ptr))return
      call any_show(ptr,printobj=showproc,passdata=passdata,fid=fid)
    end subroutine
    !--------------------------------
    impure elemental subroutine list_delall(self)
      !* delete all elements of the list
      !
      !  Do not call this for another list in the finalizer of an element, since it would be a recursive call.
      !  A list becomes empty automatically when it is deallocated.
      class(any_list_t),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_remove_all(self)
      !! deallocate all elements. If an element is a list, this is called again by the finalizer of the element
      class(any_list_t),intent(inout) :: self
      type(node),pointer :: tmp,inode
      if(.not.associated(self%head))return
      inode=>self%head
      ! make the list empty first, so that the finalizer of an element can not reach deallocated elements
      call list_nullify(self)
      self%list_version_=new_serial()
      do while(associated(inode))
        tmp=>inode%nxt
        deallocate(inode)
        inode=>tmp
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final(self)
      !! destructor of any_list_t
      type(any_list_t),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_final1(self)
      !! destructor of a rank 1 array of any_list_t
      type(any_list_t),intent(inout) :: self(:)
      integer :: i
      do i=1,size(self)
        call list_remove_all(self(i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final2(self)
      !! destructor of a rank 2 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:)
      integer :: i
      do i=1,size(self,2)
        call list_final1(self(:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final3(self)
      !! destructor of a rank 3 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:)
      integer :: i
      do i=1,size(self,3)
        call list_final2(self(:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final4(self)
      !! destructor of a rank 4 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:)
      integer :: i
      do i=1,size(self,4)
        call list_final3(self(:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final5(self)
      !! destructor of a rank 5 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:)
      integer :: i
      do i=1,size(self,5)
        call list_final4(self(:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final6(self)
      !! destructor of a rank 6 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,6)
        call list_final5(self(:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final7(self)
      !! destructor of a rank 7 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,7)
        call list_final6(self(:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final8(self)
      !! destructor of a rank 8 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,8)
        call list_final7(self(:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final9(self)
      !! destructor of a rank 9 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,9)
        call list_final8(self(:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final10(self)
      !! destructor of a rank 10 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,10)
        call list_final9(self(:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final11(self)
      !! destructor of a rank 11 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,11)
        call list_final10(self(:,:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final12(self)
      !! destructor of a rank 12 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,12)
        call list_final11(self(:,:,:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final13(self)
      !! destructor of a rank 13 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,13)
        call list_final12(self(:,:,:,:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final14(self)
      !! destructor of a rank 14 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,14)
        call list_final13(self(:,:,:,:,:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final15(self)
      !! destructor of a rank 15 array of any_list_t
      type(any_list_t),intent(inout) :: self(:,:,:,:,:,:,:,:,:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,15)
        call list_final14(self(:,:,:,:,:,:,:,:,:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    subroutine list_push_front(self,obj)
      !! add a copy of `obj` to the head of the list
      !!
      !! Do not give a function result which is `class(...),allocatable` directly to `obj`, since gfortran 15.2 does
      !! not deallocate it. Assign it to a variable first. This is the same for the other procedures which add `obj`.
      class(any_list_t),intent(inout) :: self  !! list
      class(*),intent(in) :: obj  !! data to add
      type(node),pointer :: add,bef
      call list_new_node(self,obj,add)
      bef=>null()
      call list_link(self,add,bef)
    end subroutine
    !--------------------------------
    subroutine list_push_back(self,obj)
      !! add a copy of `obj` to the tail of the list
      class(any_list_t),intent(inout) :: self  !! list
      class(*),intent(in) :: obj  !! data to add
      type(node),pointer :: add,bef
      call list_new_node(self,obj,add)
      bef=>self%list_tail_
      call list_link(self,add,bef)
    end subroutine
    !--------------------------------
    subroutine list_insert(self,loc,obj)
      !! add a copy of `obj` before the element which `loc` points to. `loc` stays at the same element
      !!
      !! If `loc` points to nothing since the tail was deleted by it, `obj` is added to the tail.
      !! If the list is empty, `obj` is added even if `loc` points to no element.
      class(any_list_t),intent(inout),target :: self  !! list
      class(any_iterator_t),intent(inout) :: loc !! position in this list
      class(*),intent(in) :: obj  !! data to add
      call list_insert_at(self,loc,obj,.false.)
    end subroutine
    !--------------------------------
    subroutine list_insert_after(self,loc,obj)
      !! add a copy of `obj` after the element which `loc` points to. `loc` stays at the same element
      !!
      !! If the list is empty, `obj` is added even if `loc` points to no element.
      class(any_list_t),intent(inout),target :: self  !! list
      class(any_iterator_t),intent(inout) :: loc !! position in this list
      class(*),intent(in) :: obj  !! data to add
      call list_insert_at(self,loc,obj,.true.)
    end subroutine
    !--------------------------------
    subroutine list_insert_index(self,loc,obj)
      !! add a copy of `obj` before the element at the index `loc`, so that the copy is at `loc`
      !!
      !! `loc` must be the index of an existing element. Use `push_back` to add an element to the tail.
      class(any_list_t),intent(inout) :: self  !! list
      integer,intent(in) :: loc !! index, which is 1 for the head
      class(*),intent(in) :: obj  !! data to add
      type(node),pointer :: inode,add,bef
      inode=>list_node_at(self,loc,"insert")
      if(.not.associated(inode))return
      bef=>inode%bef
      call list_new_node(self,obj,add)
      call list_link(self,add,bef)
    end subroutine
    !--------------------------------
    subroutine list_insert_after_index(self,loc,obj)
      !! add a copy of `obj` after the element at the index `loc`, so that the copy is at `loc+1`
      class(any_list_t),intent(inout) :: self  !! list
      integer,intent(in) :: loc !! index, which is 1 for the head
      class(*),intent(in) :: obj  !! data to add
      type(node),pointer :: inode,add
      inode=>list_node_at(self,loc,"insert_after")
      if(.not.associated(inode))return
      call list_new_node(self,obj,add)
      call list_link(self,add,inode)
    end subroutine
    !--------------------------------
    recursive subroutine list_erase_index(self,loc)
      !! delete the element at the index `loc`. Operators which point to other elements stay there
      class(any_list_t),intent(inout) :: self  !! list
      integer,intent(in) :: loc !! index, which is 1 for the head
      type(node),pointer :: inode
      inode=>list_node_at(self,loc,"erase")
      if(.not.associated(inode))return
      call list_unlink(self,inode)
      ! deallocate the element last, since its finalizer may delete other elements of this list
      deallocate(inode)
    end subroutine
    !--------------------------------
    subroutine list_get_ptr(self,loc,ptr)
      !! get a pointer to the element at the index `loc`. `ptr` is null if `loc` is out of range
      !!
      !! This follows the links from the nearer end of the list. Use an operator to visit all elements of a long
      !! list, since it is much faster.
      class(any_list_t),intent(in) :: self  !! list
      integer,intent(in) :: loc !! index, which is 1 for the head
      class(*),pointer,intent(inout) :: ptr !! pointer to the element in the list
      type(node),pointer :: inode
      ptr=>null()
      inode=>list_node_at(self,loc,"get_ptr")
      if(associated(inode))ptr=>inode%obj
    end subroutine
    !--------------------------------
    recursive subroutine list_get_alloc(self,loc,res)
      !! get a copy of the element at the index `loc`. `res` is not allocated if `loc` is out of range
      class(any_list_t),intent(in) :: self  !! list
      integer,intent(in) :: loc !! index, which is 1 for the head
      class(*),allocatable,intent(inout) :: res !! copy of the element
      type(node),pointer :: inode
      type(old_value_type),pointer :: old
      ! `res` may have this list, so that the old value is deallocated after the copy, as in `get_alloc` of an operator
      allocate(old)
      if(allocated(res))call move_alloc(res,old%val)
      inode=>list_node_at(self,loc,"get_alloc")
      if(associated(inode))call copy_to_allocatable(res,inode%obj)
      deallocate(old)
    end subroutine
    !--------------------------------
    function list_node_at(self,loc,name)result(inode)
      !! find the element at the index `loc` from the nearer end. Show an error if `loc` is out of range
      class(any_list_t),intent(in) :: self
      integer,intent(in) :: loc
      character(len=*),intent(in) :: name !! name of the procedure for the message
      type(node),pointer :: inode
      integer :: i
      inode=>null()
      if(loc<1.or.loc>self%num)then
        write(error_unit,'("ERROR: index[",i0,"] is out of range[",i0,"]")')loc,self%num
        write(error_unit,'("ERROR: fail to execute `",a,"`")')name
        return
      endif
      if(loc<=self%num/2)then
        inode=>self%head
        do i=2,loc
          inode=>inode%nxt
        enddo
      else
        inode=>self%list_tail_
        do i=self%num-1,loc,-1
          inode=>inode%bef
        enddo
      endif
    end function
    !--------------------------------
    subroutine list_append(self,obj,addloc)
      !! deprecated: true
      !!
      !! add a copy of `obj` to the head of the list, or after the element which `addloc` points to
      !!
      !! This name is not used any more, since `append` of `node_list_t` adds a node to the tail. Use `push_front`, or
      !! `insert_after` instead of `addloc`.
      class(any_list_t),intent(inout),target :: self  !! list
      class(*),intent(in) :: obj  !! data to append
      type(any_iterator_t),intent(inout),optional :: addloc !! `obj` is added after this element
      if(present(addloc))then
        call list_insert_at(self,addloc,obj,.true.)
      else
        call list_push_front(self,obj)
      endif
    end subroutine
    !--------------------------------
    subroutine list_insert_at(self,loc,obj,is_after)
      !! add a copy of `obj` after or before the element which `loc` points to
      class(any_list_t),intent(inout),target :: self
      class(any_iterator_t),intent(inout) :: loc
      class(*),intent(in) :: obj
      logical,intent(in) :: is_after !! TRUE to add `obj` after the element
      type(node),pointer :: add,bef
      if(.not.associated(loc%parent))then
        write(error_unit,'("ERROR: the operator is not initialized. call `init` first")')
        write(error_unit,'("ERROR: fail to add the data to the list")')
        return
      endif
      if(allocated(loc%op_copied_).or..not.associated(loc%parent,target=self))then
        write(error_unit,'("ERROR: the operator does not point to an element of this list")')
        write(error_unit,'("ERROR: fail to add the data to the list")')
        return
      endif
      call node_operator_type_update(loc)
      bef=>null()
      if(.not.associated(self%head))then
        ! `loc` moves to the added element by `next`, `prev` or `tail`
        loc%op_null_reason_=not_positioned
      else if(associated(loc%pos))then
        if(is_after)then
          bef=>loc%pos
        else
          bef=>loc%pos%bef
        endif
      else if(.not.is_after.and.loc%op_null_reason_==past_the_end)then
        bef=>self%list_tail_
      else
        write(error_unit,'("ERROR: the operator points to no element")')
        write(error_unit,'("ERROR: fail to add the data to the list")')
        return
      endif
      call list_new_node(self,obj,add)
      call list_link(self,add,bef)
    end subroutine
    !--------------------------------
    subroutine list_pop_front(self,ptr)
      !! take the first element out of the list. `ptr` is null if the list is empty.
      !! The data must be deallocated by the caller (`deallocate(ptr)`).
      class(any_list_t),intent(inout) :: self  !! list
      class(*),pointer,intent(out) :: ptr !! pointer to the data, which does not belong to the list any more
      type(node),pointer :: inode
      inode=>self%head
      call list_take_out(self,inode,ptr)
    end subroutine
    !--------------------------------
    subroutine list_pop_back(self,ptr)
      !! take the last element out of the list. `ptr` is null if the list is empty.
      !! The data must be deallocated by the caller (`deallocate(ptr)`).
      class(any_list_t),intent(inout) :: self  !! list
      class(*),pointer,intent(out) :: ptr !! pointer to the data, which does not belong to the list any more
      type(node),pointer :: inode
      inode=>self%list_tail_
      call list_take_out(self,inode,ptr)
    end subroutine
    !--------------------------------
    subroutine list_take_out(self,inode,ptr)
      !! detach an element from the list, and return its data without deallocating it
      ! Do not give a component of the list such as `self%head` to `inode`, since it is changed here.
      class(any_list_t),intent(inout) :: self
      type(node),pointer,intent(inout) :: inode
      class(*),pointer,intent(out) :: ptr
      ptr=>null()
      if(.not.associated(inode))return
      call list_unlink(self,inode)
      ptr=>inode%obj
      inode%obj=>null() ! the finalizer of the node would deallocate the data
      deallocate(inode)
    end subroutine
    !--------------------------------
    subroutine list_splice(self,other)
      !! move all elements of `other` to the tail of the list without copying them. `other` becomes empty.
      !!
      !! Operators which point to elements of `other` point to nothing after that.
      class(any_list_t),intent(inout) :: self  !! list
      class(any_list_t),intent(inout) :: other !! list which gives its elements
      if(.not.associated(other%head))return
      if(associated(self%head,other%head))then
        write(error_unit,'("ERROR: the elements of a list can not be moved to the list itself")')
        return
      endif
      if(associated(self%head))then
        self%list_tail_%nxt=>other%head
        other%head%bef=>self%list_tail_
      else
        self%head=>other%head
      endif
      self%list_tail_=>other%list_tail_
      self%num=self%num+other%num
      if(self%list_version_==0)self%list_version_=new_serial()
      ! this also resets `list_version_`, so that operators notice that the elements were removed from `other`
      call list_nullify(other)
    end subroutine
    !--------------------------------
    subroutine list_link(self,add,bef)
      !! put an element which is not in a list next to `bef`, or at the head if `bef` is null
      ! Do not give a component of the list such as `self%head` to `bef`, since it is changed here.
      class(any_list_t),intent(inout) :: self
      type(node),pointer,intent(in) :: add
      type(node),pointer,intent(in) :: bef
      type(node),pointer :: nxt
      if(associated(bef))then
        nxt=>bef%nxt
        bef%nxt=>add
      else
        nxt=>self%head
        self%head=>add
      endif
      add%bef=>bef
      add%nxt=>nxt
      if(associated(nxt))then
        nxt%bef=>add
      else
        self%list_tail_=>add
      endif
      self%num=self%num+1
    end subroutine
    !--------------------------------
    subroutine list_unlink(self,inode)
      !! take an element out of the list without deallocating it
      class(any_list_t),intent(inout) :: self
      type(node),pointer,intent(in) :: inode
      if(associated(inode%bef))then
        inode%bef%nxt=>inode%nxt
      else
        self%head=>inode%nxt
      endif
      if(associated(inode%nxt))then
        inode%nxt%bef=>inode%bef
      else
        self%list_tail_=>inode%bef
      endif
      inode%nxt=>null()
      inode%bef=>null()
      self%num=self%num-1
      ! operators which point to this element must notice that it was removed
      self%list_version_=new_serial()
    end subroutine
    !--------------------------------
    subroutine list_nullify(self)
      !! initialize the list without deallocating its elements
      class(any_list_t),intent(inout) :: self
      self%head=>null()
      self%list_tail_=>null()
      self%num=0
      self%list_version_=0
    end subroutine
    !--------------------------------
    recursive subroutine list_new_node(self,obj,add)
      !! make a node which has a copy of `obj`. it is not linked to the list yet
      class(any_list_t),intent(inout) :: self
      class(*),intent(in) :: obj
      type(node),pointer,intent(out) :: add
      allocate(node::add)
      call copy_to_pointer(add%obj,obj)
      add%id=new_serial()
      if(self%list_version_==0)self%list_version_=new_serial()
    end subroutine
    !--------------------------------
    recursive subroutine copy_to_pointer(copied,original)
      !! make a copy of `original`. If it is a list, its elements are also copied
      class(*),pointer,intent(out) :: copied
      class(*),intent(in) :: original
      integer :: empty_kind
      empty_kind=empty_string_kind(original)
      if(empty_kind==kind("a"))then
        allocate(character(len=0)::copied)
      else if(empty_kind==ucs4)then
        allocate(character(kind=ucs4,len=0)::copied)
      else
        allocate(copied,source=original)
        call separate_list(copied,original)
      endif
    end subroutine
    !--------------------------------
    recursive subroutine copy_to_allocatable(copied,original)
      !! make a copy of `original`. If it is a list, its elements are also copied
      ! keep this the same as `copy_to_pointer`. The result of one can not be moved to the other by `move_alloc`,
      ! since the length of a string in `class(*)` then becomes 0 with gfortran 15.2.
      class(*),allocatable,intent(out) :: copied
      class(*),intent(in) :: original
      integer :: empty_kind
      empty_kind=empty_string_kind(original)
      if(empty_kind==kind("a"))then
        allocate(character(len=0)::copied)
      else if(empty_kind==ucs4)then
        allocate(character(kind=ucs4,len=0)::copied)
      else
        allocate(copied,source=original)
        call separate_list(copied,original)
      endif
    end subroutine
    !--------------------------------
    integer function empty_string_kind(obj)
      !* return the kind of the character if `obj` is an empty string, otherwise return -1
      !
      !  With gfortran 15.2, a program crashes if an empty string in `class(*)` is given to `source` or `mold` of
      !  `allocate`, so that it must be allocated with an explicit kind and length.
      !  This is not `pure`, since gfortran 15.2 could not compile it with `-fno-automatic`.
      class(*),intent(in) :: obj
      empty_string_kind=-1
      select type(obj)
      type is(character(len=*))
        if(len(obj)==0)empty_string_kind=kind("a")
      end select
      select type(obj)
      type is(character(kind=ucs4,len=*))
        if(len(obj)==0)empty_string_kind=ucs4
      end select
    end function
    !--------------------------------
    recursive subroutine separate_list(copied,original)
      !* if an element copied by `allocate(copied,source=original)` is a list, copy its elements too
      !
      !  `source` copies only the pointers, so that the two lists would share the same elements.
      class(*),intent(inout) :: copied
      class(*),intent(in) :: original
      select type(copied)
      class is(any_list_t)
        select type(original)
        class is(any_list_t)
          call list_nullify(copied)
          call list_copy_elements(copied,original)
        end select
      end select
    end subroutine
    !--------------------------------
    recursive subroutine list_copy_elements(left,right)
      !! add copies of all elements of `right` to the empty list `left` in the same order
      class(any_list_t),intent(inout) :: left
      class(any_list_t),intent(in) :: right
      type(node),pointer :: inode,add,last
      last=>null()
      inode=>right%head
      do while(associated(inode))
        call list_new_node(left,inode%obj,add)
        call list_link(left,add,last)
        last=>add
        inode=>inode%nxt
      enddo
    end subroutine
    !--------------------------------
    function list_find_node(self,id)result(inode)
      !! find the element whose number is `id`. The result is null if it does not exist
      class(any_list_t),intent(in) :: self
      integer(int64),intent(in) :: id
      type(node),pointer :: inode
      inode=>self%head
      do while(associated(inode))
        if(inode%id==id)return
        inode=>inode%nxt
      enddo
    end function
    !--------------------------------
    recursive subroutine list_showall(self,showproc,passdata,fid)
      !! show all elements of the list with their indexes. The index is 1 for the head
      class(any_list_t),intent(in),target :: self !! list
      procedure(any_show_proc),optional :: showproc !! routine to show user defined types
      class(*),intent(in),optional :: passdata !! additional data used to show elements
      integer,intent(in),optional :: fid !! file id
      type(any_iterator_t) :: ipt
      integer :: i,fileid
      if(present(fid))then
        fileid=fid
      else
        fileid=output_unit
      endif
      call ipt%init(self)
      do i=1,self%num
        write(fileid,'(1X,"Item ",I0,"/",I0,";",2X)',advance="no") &
          i,self%num
        call self%show(ipt,showproc=showproc,passdata=passdata,fid=fileid)
        call ipt%next()
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine node_delete(self,delnode)
      !* delete an element from the list
      !
      ! The element which `delnode` points to is deleted from the list.
      ! Then `delnode` moves to the next element. If the tail was deleted, it is null, and next/prev move it to the new tail.
      class(any_list_t),intent(inout),target :: self !! list
      class(any_iterator_t),intent(inout) :: delnode !! operator which points to the element to delete
      type(node),pointer :: nxt,deleted
      ! check the element
      if(allocated(delnode%op_copied_))then
        write(error_unit,'("ERROR: delnode is a copy made by `listarray`. use `listarray_ptr`")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      endif
      if(.not.associated(delnode%parent))then
        write(error_unit,'("ERROR: delnode is not initialized. call `init` first")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      endif
      if(.not.associated(delnode%parent,target=self))then
        write(error_unit,'("ERROR: delnode does not point to an element of this list")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      endif
      call node_operator_type_update(delnode)
      if(.not.associated(delnode%pos))then
        ! there is nothing to delete if the list was empty or the tail was deleted
        if(delnode%op_null_reason_/=element_removed)return
        write(error_unit,'("ERROR: the element was already deleted")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      endif
      deleted=>delnode%pos
      nxt=>deleted%nxt
      call list_unlink(self,deleted)
      ! move to the next element
      delnode%op_list_version_=self%list_version_
      if(associated(nxt))then
        call node_operator_type_move(delnode,nxt)
      else
        delnode%pos=>null()
        delnode%op_null_reason_=merge(past_the_end,not_positioned,associated(self%head))
      endif
      ! deallocate the element last, since its finalizer may delete other elements of this list
      deallocate(deleted)
    end subroutine
    !--------------------------------
    pure elemental function list_count_node(self)result(n)
      !! return the number of elements in the list
      class(any_list_t),intent(in) :: self !! list
      integer :: n
      n=self%num
    end function
    !--------------------------------
    impure elemental subroutine list_copy(left,right)
      !! copy a list (memory is newly allocated)
      ! not `recursive`, since `recursive` with `elemental` is a feature of Fortran 2018
      class(any_list_t),intent(inout) :: left !! left side of the assignment
      type(any_list_t),intent(in) :: right !! right side of the assignment
        !! If this is `class`, components added in an extended type are not copied by an assignment of the type
      type(any_list_t) :: copied
      type(node),pointer :: old
      ! If `left` is a component or the parent of another type, gfortran 15.2 finalizes a copy of `left` before
      ! this is called, so that `left%head` points to deallocated elements. It can not be detected here.
      ! do nothing if both are the same list. `right` must be kept, since it is used again for the other
      ! elements in an assignment to an array such as `a=a(1)`
      if(associated(left%head,right%head))return
      ! `copied` keeps its old value with an option such as `-fno-automatic`
      call list_nullify(copied)
      ! copy before deleting the elements of `left`, since `right` may be an element of `left`
      call list_copy_elements(copied,right)
      ! exchange the elements first, since the finalizers of the old ones may use `left`
      old=>left%head
      left%head=>copied%head
      left%list_tail_=>copied%list_tail_
      left%num=copied%num
      left%list_version_=copied%list_version_
      copied%head=>old
      call list_remove_all(copied)
    end subroutine
    !--------------------------------
    recursive subroutine list_sort(self,func,passdata,comp)
      !! sort the elements (merge sort). The order of two elements is kept if they are equal.
      !!
      !! Use it with the keyword of the argument, such as `call list%sort(comp=is_less)`. `comp(one,two)` is TRUE if
      !! `one` must be before `two`, like the comparison function of `std::list` of C++.
      !!
      !! `func` is deprecated. `func(one,two)` is TRUE if `two` must be before `one`, which is the opposite of `comp`.
      !! It is the first argument, so that existing programs which call `list%sort(func)` work as before.
      !!
      !! The function must give the order of any two elements, since not all pairs are compared. If the list has
      !! data of several types, decide also the order between the types, for example numbers before strings.
      !!
      !! Only the data is moved. An operator stays at the same position in the list, so that it points to
      !! another element after the sort.
      !!
      !! The function must not add elements to this list or delete them. If it does, an error is shown and the
      !! elements are not sorted.
      class(any_list_t),intent(inout),target :: self
      procedure(list_sort_func),optional :: func !! **deprecated**. function which has the interface
        !! `list_sort_func` of `m_unlimited_polymorphic_linkedlist`
      class(*),intent(in),optional :: passdata !! additional parameter
      procedure(any_comp_func),optional :: comp !! function which has the `any_comp_func` interface
        ! It is optional only for the deprecated `func`. Without `func`, the arguments are the same as those of
        ! `sort` of `node_list_t`, `(self,passdata,comp)`. Keep `comp` after `passdata`, so that an old call
        ! `list%sort(func)` is an error and does not sort the list in the opposite order.
      type(obj_pointer_type),allocatable :: objs(:),work(:)
      type(node),pointer :: inode
      integer(int64) :: version
      integer :: num,i
      logical :: is_changed
      if(present(comp).eqv.present(func))then
        write(error_unit,'("ERROR: `sort` needs the function `comp` (or the deprecated `func`)")')
        write(error_unit,'("ERROR: fail to sort the list")')
        return
      endif
      if(self%num<=1)return
      num=self%num
      version=self%list_version_
      call list_get_objects(self,objs)
      allocate(work(num/2))
      if(present(comp))then
        call sort_objects(self,num,version,objs,work,comp,.true.,is_changed,passdata)
      else
        call sort_objects(self,num,version,objs,work,func,.false.,is_changed,passdata)
      endif
      if(is_changed)then
        ! the elements still have their own data here, so that the list can be used as it is
        write(error_unit,'("ERROR: the list was changed by the function given to `sort`")')
        write(error_unit,'("ERROR: fail to sort the list")')
        return
      endif
      inode=>self%head
      do i=1,size(objs)
        inode%obj=>objs(i)%obj
        inode=>inode%nxt
      enddo
      self%list_n_sorts_=self%list_n_sorts_+1
    end subroutine
    !--------------------------------
    recursive subroutine sort_objects(list,num,version,objs,work,func,is_comp,is_changed,passdata)
      !* sort an array of pointers by merge sort
      !
      !  It stops when `func` changed the list, since the pointers may point to deallocated data.
      class(any_list_t),intent(in),target :: list !! list which has the data
      integer,intent(in) :: num !! number of elements in the list before the sort
      integer(int64),intent(in) :: version !! `list_version_` before the sort
      type(obj_pointer_type),intent(inout) :: objs(:)
      type(obj_pointer_type),intent(inout) :: work(:) !! work area, which needs a half size of `objs`
      procedure(list_sort_func) :: func !! `func` or `comp` of `sort`
      logical,intent(in) :: is_comp !! TRUE if `func` is `comp` of `sort`, FALSE if it is the deprecated `func`
      logical,intent(out) :: is_changed !! TRUE if `func` changed the list. `objs` is not sorted then
      class(*),intent(in),optional :: passdata
      integer :: half,left,right,i
      logical :: is_swap
      is_changed=.false.
      half=size(objs)/2
      if(half==0)return
      call sort_objects(list,num,version,objs(:half),work,func,is_comp,is_changed,passdata)
      if(is_changed)return
      call sort_objects(list,num,version,objs(half+1:),work,func,is_comp,is_changed,passdata)
      if(is_changed)return
      if(is_comp)then
        is_swap=func(objs(half+1)%obj,objs(half)%obj,passdata)
      else
        is_swap=func(objs(half)%obj,objs(half+1)%obj,passdata)
      endif
      is_changed=list%num/=num.or.list%list_version_/=version
      ! nothing to do if the two halves are already in the correct order
      if(is_changed.or..not.is_swap)return
      ! merge the left half, which is moved to `work`, and the right half
      do i=1,half
        work(i)%obj=>objs(i)%obj
      enddo
      left=1
      right=half+1
      do i=1,size(objs)
        if(left>half)exit ! the rest of the right half is already in place
        if(right<=size(objs))then
          if(is_comp)then
            is_swap=func(objs(right)%obj,work(left)%obj,passdata)
          else
            is_swap=func(work(left)%obj,objs(right)%obj,passdata)
          endif
          is_changed=list%num/=num.or.list%list_version_/=version
          if(is_changed)return
          if(is_swap)then
            objs(i)%obj=>objs(right)%obj
            right=right+1
            cycle
          endif
        endif
        objs(i)%obj=>work(left)%obj
        left=left+1
      enddo
    end subroutine
    !--------------------------------
    subroutine list_get_objects(self,objs)
      !! make an array of pointers to the data of all elements, in the order from the head
      class(any_list_t),intent(in) :: self
      type(obj_pointer_type),allocatable,intent(out) :: objs(:)
      type(node),pointer :: inode
      integer :: i
      allocate(objs(self%num))
      inode=>self%head
      do i=1,size(objs)
        objs(i)%obj=>inode%obj
        inode=>inode%nxt
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_remove_if(self,pred,passdata,n_removed)
      !! delete all elements for which `pred` returns TRUE. Operators which point to other elements stay there
      !!
      !! `pred` is called once for each element in the order from the head, before any element is deleted.
      !!
      !! `pred` must not add elements to this list, delete them or sort the list. If it does, an error is shown and
      !! `remove_if` deletes no element.
      class(any_list_t),intent(inout),target :: self
      procedure(any_pred_func) :: pred !! function which has the `any_pred_func` interface
      class(*),intent(in),optional :: passdata !! additional data given to `pred`
      integer,intent(out),optional :: n_removed !! number of deleted elements
      type(any_list_t) :: removed
      logical,allocatable :: is_removed(:)
      type(node),pointer :: inode,nxt,bef
      integer(int64) :: version,n_sorts
      integer :: num,i
      num=self%num
      version=self%list_version_
      n_sorts=self%list_n_sorts_
      allocate(is_removed(num))
      inode=>self%head
      do i=1,num
        is_removed(i)=pred(inode%obj,passdata)
        if(self%num/=num.or.self%list_version_/=version.or.self%list_n_sorts_/=n_sorts)then
          ! `inode` may be deallocated here, or `is_removed` belongs to the old order
          write(error_unit,'("ERROR: the list was changed by the function given to `remove_if`")')
          write(error_unit,'("ERROR: fail to remove the elements")')
          if(present(n_removed))n_removed=0
          return
        endif
        inode=>inode%nxt
      enddo
      ! move the elements to another list, and deallocate them last, since their finalizers may use this list
      call list_nullify(removed)
      inode=>self%head
      do i=1,num
        nxt=>inode%nxt
        if(is_removed(i))then
          call list_unlink(self,inode)
          bef=>removed%list_tail_
          call list_link(removed,inode,bef)
        endif
        inode=>nxt
      enddo
      if(present(n_removed))n_removed=removed%num
      call list_remove_all(removed)
    end subroutine
    !--------------------------------
    recursive subroutine list_apply(self,applyproc,passdata,parallel)
      !! call `applyproc` for each element of the list
      !!
      !! The elements are processed in the order from the head. If `parallel` is TRUE, they are processed by the
      !! threads of OpenMP in any order. This library must be compiled with OpenMP (`-fopenmp`) for that.
      !! Otherwise `parallel` has no effect.
      !!
      !! `applyproc` must not add elements to this list or delete them. If it does, an error is shown and the
      !! rest of the elements are not processed. This can not be detected safely if `parallel` is TRUE.
      !!
      !! If `parallel` is TRUE, `applyproc` is called by several threads at the same time. Use `critical` or
      !! `atomic` of OpenMP in it to change a variable other than `obj` and local variables.
      class(any_list_t),intent(inout),target :: self
      procedure(any_apply_proc) :: applyproc !! procedure which has the `any_apply_proc` interface
      class(*),intent(in),optional :: passdata !! additional data given to `applyproc`
      logical,intent(in),optional :: parallel !! TRUE to use OpenMP. The default is FALSE
      type(obj_pointer_type),allocatable :: objs(:)
      integer(int64) :: version
      integer :: num,chunk,i
      logical :: is_parallel
      is_parallel=.false.
      if(present(parallel))is_parallel=parallel
      num=self%num
      version=self%list_version_
      ! threads can not share the work by following the links, so that an array is used
      call list_get_objects(self,objs)
      if(is_parallel)then
        ! The time for each element may differ, so that a thread takes the next elements when it is free.
        ! It takes several elements at once from a long list, since taking them one by one is slow.
        chunk=max(1,num/1000)
        !$omp parallel do schedule(dynamic,chunk)
        do i=1,num
          call applyproc(objs(i)%obj,passdata)
        enddo
        !$omp end parallel do
      else
        do i=1,num
          call applyproc(objs(i)%obj,passdata)
          ! the rest of `objs` may point to deallocated data
          if(self%num/=num.or.self%list_version_/=version)exit
        enddo
      endif
      if(self%num/=num.or.self%list_version_/=version)then
        write(error_unit,'("ERROR: the list was changed by the procedure given to `apply`")')
        write(error_unit,'("ERROR: fail to apply the procedure to all elements")')
      endif
    end subroutine
    !--------------------------------
    function list_elem_pointer_array_ptr(self)result(res)
      !! make an array of operators which point to the elements in the list
      class(any_list_t),intent(in),target :: self
      type(any_iterator_t),dimension(:),allocatable :: res !! operators in the order from the head
      type(node),pointer :: i_ptr
      integer :: i
      allocate(res(self%num))
      i_ptr => self%head
      do i=1,self%num
        call res(i)%init(self)
        call node_operator_type_move(res(i),i_ptr)
        i_ptr => i_ptr%nxt
      end do
    end function
    !--------------------------------
    function list_elem_pointer_array(self)result(res)
      !! make an array of operators which have copies of the elements
      class(any_list_t),intent(in),target :: self
      type(any_iterator_t),dimension(:),allocatable :: res !! operators in the order from the head
      type(node),pointer :: i_ptr
      integer :: i
      allocate(res(self%num))
      i_ptr => self%head
      do i=1,self%num
        call res(i)%init(self)
        res(i)%pos => null() ! the copy does not belong to the list
        call copy_to_allocatable(res(i)%op_copied_,i_ptr%obj)
        i_ptr => i_ptr%nxt
      end do
    end function
    !--------------------------------
    recursive subroutine any_show(obj,printobj,passdata,fid)
      !! show an unlimited polymorphic object
      class(*),intent(in)::obj !! element
      procedure(any_show_proc),optional::printobj
        !! procedure to show user defined types, which has the `any_show_proc` interface
      class(*),intent(in),optional :: passdata !! additional data used in `printobj`
      integer ,intent(in),optional :: fid !! file id
      integer :: fileid
      logical :: is_shown
      ! set the file id
      if(present(fid))then
        fileid=fid
      else
        fileid=output_unit
      endif
      !showing procedure
      select type(x=>obj)
      type is(integer(kind=int8))
        write(fileid,'(1X,G0)')x
      type is(integer(kind=int16))
        write(fileid,'(1X,G0)')x
      type is(integer(kind=int32))
        write(fileid,'(1X,G0)')x
      type is(integer(kind=int64))
        write(fileid,'(1X,G0)')x
      type is(logical)
        write(fileid,'(1X,G0)')x
      type is(character(len=*))
        write(fileid,'(1X,G0)')x
      class default
        call show_floating_point(obj,fileid,is_shown)
        if(is_shown)return
        if(present(printobj))then
          call printobj(obj,passdata=passdata,fid=fid)
        else
          write(fileid,*)"unrecognised item"
        endif
      end select
    end subroutine
    !--------------------------------
    subroutine show_floating_point(obj,fileid,is_shown)
      !* show the object if it is a real or complex number
      !
      ! Several kinds become the same type if quadruple precision is not supported, or if an option such as
      ! `-freal-4-real-8` changes the precision. If they were in one `select type`, the overlapping branches
      ! could not be compiled. This is why each kind has its own `select type`.
      class(*),intent(in) :: obj
      integer,intent(in) :: fileid
      logical,intent(out) :: is_shown
      is_shown=.true.
      select type(x=>obj)
      type is(real(kind=real32))
        write(fileid,'(1X,G0)')x
        return
      end select
      select type(x=>obj)
      type is(real(kind=real64))
        write(fileid,'(1X,G0)')x
        return
      end select
      select type(x=>obj)
      type is(real(kind=quad))
        write(fileid,'(1X,G0)')x
        return
      end select
      select type(x=>obj)
      type is(complex)
        write(fileid,'(1X,"(",G0,",",G0,")")')real(x),aimag(x)
        return
      end select
      select type(x=>obj)
      type is(complex(kind(0d0)))
        write(fileid,'(1X,"(",G0,",",G0,")")')real(x),aimag(x)
        return
      end select
      is_shown=.false.
    end subroutine
end module

module m_unlimited_polymorphic_linkedlist
  !! deprecated: true
  !!
  !! old names of the types and procedures in `flinkedlist__any`. Use the module `flinkedlist` instead.
  !!
  !! `list_type` is `any_list_t`, and `node_operator_type` is `any_iterator_t`. They are not other types but only other
  !! names, so that a list can be passed between programs which use the old names and the new names.
  ! deprecated: delete this module in version 2.0, and rename this file to `flinkedlist__any.f90`. Until then the file
  ! has the old name, since it may be compiled without fpm.
  use flinkedlist__any, &
    list_type => any_list_t, &
    node_operator_type => any_iterator_t, &
    list_comp_func => any_comp_func, &
    list_pred_func => any_pred_func, &
    list_apply_proc => any_apply_proc, &
    obj_show => any_show, &
    obj_show_proc => any_show_proc
  implicit none
  public

  abstract interface
    function list_sort_func(one,two,passdata)result(is_swap)
      !! deprecated: true
      !!
      !! function interface to sort a list (`func` of `sort`). Its result has the opposite meaning of `list_comp_func`
      class(*),intent(in) :: one !! element 1 to compare
      class(*),intent(in) :: two !! element 2 to compare
      class(*),intent(in),optional :: passdata !! additional data for the comparison
      logical :: is_swap !! TRUE if `two` should be before `one`. FALSE if they are equal, to keep their order
    end function
  end interface
end module
