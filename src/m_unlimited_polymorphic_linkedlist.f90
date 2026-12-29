module m_unlimited_polymorphic_linkedlist
  !$ use omp_lib
  use iso_fortran_env
  implicit none
  private
  !--subroutinies
  public obj_show        ! the routine showing `class(*)` data
  !-- function interfaces
  public list_sort_func  ! function interface for sort inside a list
  !public list_apply_proc ! interface for apply function to each elements
  public obj_show_proc   ! function interface for print `class(*)` data object

  !-- reasons why `node_operator_type` points no element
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
    class(*)  ,pointer,private :: obj=>null() !! data pointer
    type(node),pointer,private :: nxt=>null() !! link to the next node
    type(node),pointer,private :: bef=>null() !! link to the before(previous) node
    integer(int64),private :: id=0            !! unique number in the program
    contains
      final :: node_final
      procedure,private :: node_equal !! user defined assignment procedure
      generic :: assignment(=) => node_equal !! user defined assignemet (generic)
  end type

  type,public :: node_operator_type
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
    ! (A defined assignment can not solve this, since `x=x` then accesses freed memory with gfortran 15.2)
    type(node)  ,pointer,private :: pos => null()  !! pointer to the element of the list
    class(list_type),pointer,private :: parent=>null() !! pointer to the parent list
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

  type,public :: list_type
    !! doubly linked list object
    !!
    !! @note
    !! `list_type` can be an element (it is copied), but a type which has `list_type` as its component can not.
    !! The list in the component would be shared without being copied, and deallocated twice.
    type(node),pointer,private :: head=>null() !! list head
    integer,private :: num=0         !! number of elements in the list
    integer(int64),private :: list_version_=0 !! changed when elements are removed. 0 if no element was ever added
    contains
      final :: list_final !! destructor of list_type
      ! `recursive` with `elemental` is a feature of Fortran 2018, so that there is a procedure for each rank
      final :: list_final1,list_final2,list_final3,list_final4,list_final5,list_final6,list_final7
      procedure,non_overridable,public :: append    => list_append
        !!append a element (subroutine,impure elemental)
      procedure,non_overridable,public :: delete    => node_delete
        !!delete a element (subroutine,impure elemental)
      procedure,non_overridable,public :: delall    => list_delall
        !!delete all elements (subroutine,impure elemental)
      procedure,non_overridable,public :: count     => list_count_node
        !!count how many elements are there (subroutine,pure elemental)
      procedure,non_overridable,public :: showall   => list_showall
        !!show all elements (subroutine)
      !procedure,non_overridable,public :: apply     => list_apply
        !!apply user defined routine in each elements (subroutine)
      procedure,non_overridable,public :: sort      => list_sort
        !!sort elements by using user defined routine (subroutine)
      procedure,non_overridable,public :: listarray => list_elem_pointer_array
        !! make an array of copies of the elements (function)
      procedure,non_overridable,public :: listarray_ptr => list_elem_pointer_array_ptr
        !! make an array of pointers to the elements (function)
      procedure,non_overridable,nopass,public :: show => node_show
        !! show one specified element (subroutine)
      procedure,non_overridable,private :: copy      => list_copy
        !! procedure for the user defined assignment
      generic :: assignment(=) => copy
        !! user defined assignment (copy of a list)
  end type

  interface
    function list_sort_func(one,two,passdata)result(is_swap)
      !! function interface to sort a list
      class(*),intent(in) :: one !! element 1 to compare
      class(*),intent(in) :: two !! element 2 to compare
      class(*),intent(in),optional :: passdata !! additional data for the comparison
      logical :: is_swap !! TRUE if `one` and `two` should be swapped
    end function
   !subroutine list_apply_proc(obj,passdata)
   !  !! type of the function passed to `apply`
   !  class(*),intent(inout),pointer :: obj !! object to operate on (element of a list)
   !  class(*),intent(in),optional :: passdata !! used if additional data is needed
   !end subroutine
    subroutine obj_show_proc(obj,passdata,fid)
      !! procedure to show a user defined type in `obj_show`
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
      !  and `node_operator_type` could not detect that it points to a deallocated element.
      integer(int64) :: n
      !$omp atomic capture
      last_serial=last_serial+1
      n=last_serial
      !$omp end atomic
    end function
    !--------------------------------
    impure elemental subroutine node_operator_type_init(self,list)
      class(node_operator_type),intent(inout) :: self
      class(list_type),intent(in),target :: list
      self%parent=>list
      call self%head() ! `pos` is null if the list is empty
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_head(self)
      !! move to the head of the list
      class(node_operator_type),intent(inout) :: self !! node_operator_type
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
      class(node_operator_type),intent(inout) :: self
      type(node),pointer :: inode
      if(allocated(self%op_copied_))return ! the parent list may no longer exist
      call node_operator_type_update(self)
      if(.not.associated(self%pos))call self%head()
      if(.not.associated(self%pos))return
      inode=>self%pos
      do while(associated(inode%nxt))
        inode=>inode%nxt
      enddo
      call node_operator_type_move(self,inode)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_next(self)
      !! move to the next element
      class(node_operator_type),intent(inout),target :: self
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
      !! move to the previous element
      class(node_operator_type),intent(inout),target :: self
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
      class(node_operator_type),intent(inout) :: self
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
      class(node_operator_type),intent(inout) :: self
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
      class(node_operator_type),intent(inout) :: self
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
      class(node_operator_type),intent(in),target :: self !! operator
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
    subroutine node_operator_type_getobj_alloc(self,res)
      !! return a copy of the element
      !!@note
      !! `res` is newly allocated by this routine,
      !! so that a change of its value is not reflected in the list.
      !! `res` is not allocated if there is no element.
      class(node_operator_type),intent(in),target :: self !! operator which points to an element of a list
      class(*),allocatable,intent(inout) :: res !! unlimited polymorphic object (copy of the element)
      class(*),pointer :: ptr
      if(allocated(res))deallocate(res)
      call self%get_ptr(ptr)
      if(.not.associated(ptr))return
      call copy_to_allocatable(res,ptr)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_check_parent(elpt)
      !! check whether the operator has a parent list. The program stops with an error if it does not.
      class(node_operator_type),intent(in) :: elpt !! operator
      if(.not.associated(elpt%parent))then
        error stop "ERROR: node_operator_type is not initialized. call `init` first"
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_equal(left,right)
      !* copy an element of a list by the assignment operator
      ! 
      !  The links to the neighboring nodes of the original list are not copied
      class(node),intent(out) :: left  !! left side of the assignment
      class(node),intent(in)  :: right !! right side of the assignment
      if(associated(right%obj))call copy_to_pointer(left%obj,right%obj)
      left%nxt=> null()
      left%bef=> null()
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
      class(node_operator_type),intent(inout),target :: mydata !! operator
      procedure(obj_show_proc),optional :: showproc !! procedure which has the `obj_show_proc` interface
      class(*),intent(in),optional :: passdata !! optional data used to show the object
      integer ,intent(in),optional :: fid !! file id
      class(*),pointer :: ptr
      call mydata%get_ptr(ptr)
      if(.not.associated(ptr))return
      call obj_show(ptr,printobj=showproc,passdata=passdata,fid=fid)
    end subroutine
    !--------------------------------
    impure elemental subroutine list_delall(self)
      !* delete all elements of the list
      !
      !  Do not call this for another list in the finalizer of an element, since it would be a recursive call.
      !  A list becomes empty automatically when it is deallocated.
      class(list_type),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_remove_all(self)
      !! deallocate all elements. If an element is a list, this is called again by the finalizer of the element
      class(list_type),intent(inout) :: self
      type(node),pointer :: tmp,inode
      if(.not.associated(self%head))return
      inode=>self%head
      do while(associated(inode))
        tmp=>inode%nxt
        deallocate(inode)
        inode=>tmp
      enddo
      self%num=0
      self%head=>null()
      self%list_version_=new_serial()
    end subroutine
    !--------------------------------
    recursive subroutine list_final(self)
      !! destructor of list_type
      type(list_type),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_final1(self)
      !! destructor of a rank 1 array of list_type
      type(list_type),intent(inout) :: self(:)
      integer :: i
      do i=1,size(self)
        call list_remove_all(self(i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final2(self)
      !! destructor of a rank 2 array of list_type
      type(list_type),intent(inout) :: self(:,:)
      integer :: i
      do i=1,size(self,2)
        call list_final1(self(:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final3(self)
      !! destructor of a rank 3 array of list_type
      type(list_type),intent(inout) :: self(:,:,:)
      integer :: i
      do i=1,size(self,3)
        call list_final2(self(:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final4(self)
      !! destructor of a rank 4 array of list_type
      type(list_type),intent(inout) :: self(:,:,:,:)
      integer :: i
      do i=1,size(self,4)
        call list_final3(self(:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final5(self)
      !! destructor of a rank 5 array of list_type
      type(list_type),intent(inout) :: self(:,:,:,:,:)
      integer :: i
      do i=1,size(self,5)
        call list_final4(self(:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final6(self)
      !! destructor of a rank 6 array of list_type
      type(list_type),intent(inout) :: self(:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,6)
        call list_final5(self(:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final7(self)
      !! destructor of a rank 7 array of list_type
      type(list_type),intent(inout) :: self(:,:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,7)
        call list_final6(self(:,:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    subroutine list_append(self,obj,addloc)
      !<@brief append data to the list
      !<
      !< data is newly allocated and insert into the list. (default is head position)
      !< If the list is empty, data is added even if `addloc` points no element.
      class(list_type),intent(inout),target :: self  !! list
      class(*),intent(in) :: obj  !! unlimited polimorphic type to append the list
      type(node_operator_type),intent(inout),optional :: addloc !! obj is added next to this pointer
      type(node),pointer :: add,tmp
      logical :: is_next
      is_next=.false.
      if(present(addloc))then
        ! insert data next to the position `addloc`
        if(.not.associated(addloc%parent))then
          write(error_unit,*)"ERROR: Though addloc optional parameter is added, not associated to `list_type`"
          write(error_unit,*)"ERROR: Fail to append the data to the list"
          return
        endif
        if(allocated(addloc%op_copied_).or..not.associated(addloc%parent,target=self))then
          write(error_unit,*)"ERROR: addloc does not point own elements"
          write(error_unit,*)"ERROR: Fail to append the data to the list"
          return
        endif
        call node_operator_type_update(addloc)
        is_next=associated(addloc%pos)
        if(.not.is_next)then
          if(associated(self%head))then
            write(error_unit,*)"ERROR: NULL POINTER (addloc%pos)"
            write(error_unit,*)"ERROR: Fail to append the data to the list"
            return
          endif
          ! the list is empty. `addloc` moves to the added element by `next`, `prev` or `tail`
          addloc%op_null_reason_=not_positioned
        endif
      endif
      call list_new_node(self,obj,add)
      if(is_next)then
        add%nxt=>addloc%pos%nxt
        add%bef=>addloc%pos
        if(associated(add%nxt)) add%nxt%bef=>add
        addloc%pos%nxt=>add      !addloc pointer is changed
      else
        !add data to the head position
        if(.not.associated(self%head))then
          self%head=>add
        else
          tmp=>self%head
          self%head=>add
          self%head%nxt=>tmp
          tmp%bef=>self%head
        endif
      endif
      self%num=self%num+1
    end subroutine
    !--------------------------------
    recursive subroutine list_new_node(self,obj,add)
      !! make a node which has a copy of `obj`. it is not linked to the list yet
      class(list_type),intent(inout) :: self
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
    pure integer function empty_string_kind(obj)
      !* return the kind of the character if `obj` is an empty string, otherwise return -1
      !
      !  With gfortran 15.2, a program crashes if an empty string in `class(*)` is given to `source` or `mold` of
      !  `allocate`, so that it must be allocated with an explicit kind and length.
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
      class is(list_type)
        select type(original)
        class is(list_type)
          copied%head=>null()
          copied%num=0
          copied%list_version_=0
          call list_copy_elements(copied,original)
        end select
      end select
    end subroutine
    !--------------------------------
    recursive subroutine list_copy_elements(left,right)
      !! add copies of all elements of `right` to the empty list `left` in the same order
      class(list_type),intent(inout) :: left
      class(list_type),intent(in) :: right
      type(node),pointer :: inode,add,last
      last=>null()
      inode=>right%head
      do while(associated(inode))
        call list_new_node(left,inode%obj,add)
        add%bef=>last
        if(associated(last))then
          last%nxt=>add
        else
          left%head=>add
        endif
        last=>add
        left%num=left%num+1
        inode=>inode%nxt
      enddo
    end subroutine
    !--------------------------------
    function list_find_node(self,id)result(inode)
      !! find the element whose number is `id`. The result is null if it does not exist
      class(list_type),intent(in) :: self
      integer(int64),intent(in) :: id
      type(node),pointer :: inode
      inode=>self%head
      do while(associated(inode))
        if(inode%id==id)return
        inode=>inode%nxt
      enddo
    end function
    !--------------------------------
   !subroutine list_apply(self,applyproc,passdata,parallel)
   !  !! apply the procedure `applyproc` to all elements of the list
   !  !! @note 
   !  !! This is intended to work like the apply function of R.
   !  class(list_type),intent(inout) :: self !! list
   !  procedure(list_apply_proc) :: applyproc !! user defined routine which has the `list_apply_proc` interface
   !  class(*),intent(in),optional :: passdata !! used if `applyproc` needs additional data
   !  logical,intent(in),optional :: parallel !! specify .TRUE. to run in parallel with OpenMP
   !  type(node_operator_type) :: ipt
   !  integer :: i
   !  logical :: do_para
   !  type(node_operator_type),dimension(:),allocatable :: temp

   !  do_para=.false.
   !  if(present(parallel))then
   !    if(parallel) do_para=.true.
   !  endif

   !  if(do_para)then
   !    !with OpenMP
   !    temp=self%listarray_ptr()
   !    !$omp parallel
   !    !$omp do
   !    do i=1,size(temp)
   !      !apply function to list elements
   !      call applyproc(temp(i)%pos%obj,passdata=passdata)
   !    enddo
   !    !$omp end do
   !    !$omp end parallel
   !    !print *, "Hello! N =", omp_get_num_threads(), " and I am ", omp_get_thread_num()
   !  else
   !    !sequential
   !    call ipt%init(self)
   !    do i=1,self%num
   !      call applyproc(ipt%pos%obj,passdata=passdata)
   !      call ipt%next()
   !    enddo
   !  endif
   !end subroutine
    !--------------------------------
    recursive subroutine list_showall(self,showproc,passdata,fid)
      !! show all elements of the list
      class(list_type),intent(in),target :: self !! list
      procedure(obj_show_proc),optional :: showproc !! routine to show user defined types
      class(*),intent(in),optional :: passdata !! additional data used to show elements
      integer,intent(in),optional :: fid !! file id
      type(node_operator_type) :: ipt
      integer :: i,fileid
      if(present(fid))then
        fileid=fid
      else
        fileid=output_unit
      endif
      call ipt%init(self)
      do i=1,self%num
        write(fileid,'(1X,"Item ",I0,"/",I0,";",2X)',advance="no") &
          self%num-i+1,self%num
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
      class(list_type),intent(inout),target :: self !! list
      class(node_operator_type),intent(inout) :: delnode !! operator which points to the element to delete
      type(node),pointer :: bef,nxt
      ! check the element
      if(allocated(delnode%op_copied_))then
        write(error_unit,'("ERROR: delnode is a copy made by `listarray`. use `listarray_ptr`")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      endif
      if(.not.associated(delnode%pos))return
      if(.not.associated(delnode%parent,target=self))then
        write(error_unit,'("ERROR: delnode is not point own elements")')
        write(error_unit,'("ERROR: fail to delete@node_delete")')
        return
      else
        call node_operator_type_update(delnode)
        if(.not.associated(delnode%pos))then
          write(error_unit,'("ERROR: the element was already deleted")')
          write(error_unit,'("ERROR: fail to delete@node_delete")')
          return
        endif
        !delete
        self%num=self%num-1
        self%list_version_=new_serial()
        bef=>delnode%pos%bef
        nxt=>delnode%pos%nxt
        if(associated(bef))then
          bef%nxt=>nxt
        else
          ! head pointer needs to be fix
          self%head=>nxt
        endif
        if(associated(nxt)) nxt%bef=>bef
        deallocate(delnode%pos)
        !move to the next element
        delnode%op_list_version_=self%list_version_
        if(associated(nxt))then
          call node_operator_type_move(delnode,nxt)
        else
          delnode%pos=>null()
          delnode%op_null_reason_=merge(past_the_end,not_positioned,associated(self%head))
        endif
      endif
    end subroutine
    !--------------------------------
    pure elemental function list_count_node(self)result(n)
      !! return the number of elements in the list
      class(list_type),intent(in) :: self !! list
      integer :: n
      n=self%num
    end function
    !--------------------------------
    impure elemental subroutine list_copy(left,right)
      !! copy a list (memory is newly allocated)
      class(list_type),intent(inout) :: left !! left side of the assignment
      type(list_type),intent(in) :: right !! right side of the assignment
        !! If this is `class`, components added in an extended type are not copied by an assignment of the type
      type(list_type) :: copied
      ! copy before deleting the elements of `left`, since `left` and `right` may be the same list
      call list_copy_elements(copied,right)
      call list_remove_all(left)
      left%head=>copied%head
      left%num=copied%num
      left%list_version_=copied%list_version_
      copied%head=>null() ! the elements now belong to `left`, so that the finalizer of `copied` must not deallocate them
    end subroutine
    !--------------------------------
    recursive subroutine list_sort(self,func,passdata)
      !! do bubble sort
      class(list_type),intent(inout),target :: self
      procedure(list_sort_func) :: func !! subroutine which has list_sort_func interface
      class(*),intent(in),optional :: passdata !! additional parameter
      class(node),pointer :: ipt
      class(node),pointer :: jpt
      class(*),pointer :: tmpptr
      ! if list node is less than 1, sort is not needed
      if(self%num<=1)return
      ipt=>null()
      jpt=>null()
      !func(one,two)result(is_swap)
      ! is_swap is TRUE if `one` and `two` should be swapped
      ipt=>self%head
      do
        if(.not.associated(ipt))exit
        jpt=>ipt%nxt
        do
          if(.not.associated(jpt))exit
          ! check swapping
          if(func(ipt%obj,jpt%obj,passdata))then
            tmpptr=>ipt%obj
            ipt%obj=>jpt%obj
            jpt%obj=>tmpptr
          endif
          ! next pointer
          jpt=>jpt%nxt
        enddo
        ipt=>ipt%nxt
      enddo
    end subroutine
    !--------------------------------
    function list_elem_pointer_array_ptr(self)result(res)
      !! make an array of node_operator_type to use the elements of a list as an array
      class(list_type),intent(in),target :: self
      type(node_operator_type),dimension(:),allocatable :: res !! array of node_operator_type (pointers to the original elements)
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
      !! make an array of node_operator_type to use the elements of a list as an array
      class(list_type),intent(in),target :: self
      type(node_operator_type),dimension(:),allocatable :: res 
        !! array of node_operator_type (copies of the original elements)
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
    recursive subroutine obj_show(obj,printobj,passdata,fid)
      !! show an unlimited polymorphic object
      class(*),intent(in)::obj !! element
      procedure(obj_show_proc),optional::printobj
        !! procedure to show user defined types, which has the `obj_show_proc` interface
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
