module polymorphic_regression_types
  !! types and procedures for the regression tests of `m_unlimited_polymorphic_linkedlist`
  !!
  !! gfortran 15.2 can not pass internal procedures if AddressSanitizer is enabled, so that
  !! the procedures passed to the library are here.
  use m_unlimited_polymorphic_linkedlist
  implicit none
  public

  type,extends(list_type) :: named_list_type
    !! private names in the library must not collide with these names
    integer :: last_id=0
    integer :: n_removal=0
  end type

  type,extends(node_operator_type) :: named_operator_type
    !! this only needs to be compiled
    integer :: copied=0
    integer :: pos_id=0
    integer :: n_removal=0
    integer :: null_reason=0
  end type

  contains
    recursive subroutine show_inner_list(obj,passdata,fid)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      integer,intent(in),optional :: fid
      select type(obj)
      class is(list_type)
        write(fid,*)"list"
        call obj%showall(showproc=show_inner_list,fid=fid)
      class default
        write(fid,*)"unrecognised"
      end select
    end subroutine

    logical function is_larger(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_larger=.false.
      select type(one)
      type is(integer)
        select type(two)
        type is(integer)
          is_larger=one>two
        end select
      end select
    end function

    logical function is_larger_with_inner_sort(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      type(list_type) :: inner
      call inner%append(1)
      call inner%append(2)
      call inner%sort(is_larger)
      is_larger_with_inner_sort=is_larger(one,two)
    end function
end module

program test_m_unlimited_polymorphic_linkedlist_regression
  !! Regression tests for `m_unlimited_polymorphic_linkedlist`.
  !! Stops with a non-zero status on failure.
  use m_unlimited_polymorphic_linkedlist
  use polymorphic_regression_types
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
  call append_empty_string()
  call append_to_empty_list_by_addloc()
  call assign_extended_list()
  call use_operator_after_reinitialization()
  call move_copied_element_without_list()
  call show_nested_list()
  call sort_nested_list()
  call finalize_arrays()
  call show_floating_points()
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

    subroutine append_empty_string()
      !! gfortran 15.2 can not copy an empty string by `allocate(..., source=)`
      type(list_type),target :: list,copied
      type(node_operator_type) :: node
      type(node_operator_type),allocatable :: array(:)
      class(*),allocatable :: var
      character(len=5) :: line
      line=" "
      call list%append("abc")
      call list%append(trim(line))
      copied=list
      if(copied%count()/=2)call fail("empty string: count")
      call node%init(copied)
      call node%get_alloc(var)
      if(length_of(var)/=0)call fail("empty string: get_alloc")
      call node%next()
      call node%get_alloc(var)
      if(length_of(var)/=3)call fail("empty string: next element")
      array=copied%listarray()
      call array(1)%get_alloc(var)
      if(length_of(var)/=0)call fail("empty string: listarray")
    end subroutine

    subroutine append_to_empty_list_by_addloc()
      type(list_type),target :: list,other
      type(node_operator_type) :: node
      integer :: i
      call node%init(list)
      do i=1,3
        call node%tail()
        call list%append(i,addloc=node)
      end do
      call check(list,[1,2,3],"append: tail of an empty list")
      ! the operator points a deleted element
      call list%delall()
      call list%append(4,addloc=node)
      call node%next()
      if(value_of(node)/=4)call fail("append: next after an empty list")
      call check(list,[4],"append: emptied list")
      ! an operator of another list must be refused
      call other%append(5,addloc=node)
      call check(other,[integer ::],"append: empty list and addloc of another list")
    end subroutine

    subroutine assign_extended_list()
      type(named_list_type) :: list,other
      call fill(list%list_type,[1,2])
      list%last_id=7
      other=list
      if(other%last_id/=7)call fail("extended list: component")
      call list%delall()
      call check(other%list_type,[1,2],"extended list: elements")
    end subroutine

    subroutine use_operator_after_reinitialization()
      !! an operator must not point an element which was deallocated by `intent(out)`
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1,2])
      call node%init(list)
      call refill(list,[3,4])
      if(.not.is_null(node))call fail("reinitialized list: element was deleted")
      call node%next()
      if(.not.is_null(node))call fail("reinitialized list: must not move")
      call node%head()
      if(value_of(node)/=3)call fail("reinitialized list: head")
    end subroutine

    subroutine refill(list,values)
      type(list_type),intent(out) :: list
      integer,intent(in) :: values(:)
      call fill(list,values)
    end subroutine

    subroutine move_copied_element_without_list()
      !! elements of `listarray` are available after the list is deallocated
      type(list_type),allocatable,target :: list
      type(node_operator_type),allocatable :: array(:)
      allocate(list)
      call fill(list,[1,2])
      array=list%listarray()
      deallocate(list)
      call array(1)%next()
      call array(1)%prev()
      call array(2)%tail()
      if(value_of(array(1))/=1)call fail("copied element: next and prev")
      if(value_of(array(2))/=2)call fail("copied element: tail")
    end subroutine

    subroutine show_nested_list()
      !! `showproc` calls `showall`. This needs `-fcheck=all` to be detected
      type(list_type),target :: list,inner
      call fill(inner,[1,2])
      call fill(list,[3,4])
      call list%append(inner)
      if(count_lines(list)/=5)call fail("nested list: showall")
    end subroutine

    integer function count_lines(list)
      !! number of lines which `showall` writes
      type(list_type),intent(in) :: list
      character(len=80) :: line
      integer :: unit,istat
      open(newunit=unit,status="scratch",action="readwrite")
      call list%showall(showproc=show_inner_list,fid=unit)
      rewind(unit)
      count_lines=0
      do
        read(unit,"(a)",iostat=istat)line
        if(istat/=0)exit
        if(index(line,"unrecognised")>0)call fail("showall: unrecognised item")
        count_lines=count_lines+1
      end do
      close(unit)
    end function

    subroutine sort_nested_list()
      !! the comparison function sorts another list. This needs `-fcheck=all` to be detected
      type(list_type),target :: list
      call fill(list,[2,3,1])
      call list%sort(is_larger_with_inner_sort)
      call check(list,[1,2,3],"sort: another list is sorted in the comparison")
    end subroutine

    subroutine finalize_arrays()
      !! elements must be deallocated for each rank. This is detected as a memory leak
      type(list_type) :: a1(2),a2(2,2),a3(1,2,1),a7(1,1,1,1,1,1,2)
      type(list_type),allocatable :: b2(:,:)
      allocate(b2(2,2))
      call a1(2)%append(1)
      call a2(1,2)%append(1)
      call a3(1,2,1)%append(1)
      call a7(1,1,1,1,1,1,2)%append(1)
      call b2(2,1)%append(1)
      call b2(2,2)%append(1)
      call b2%delall()
      if(any(b2%count()/=0))call fail("delall: array")
      call b2(2,2)%append(1)
    end subroutine

    subroutine show_floating_points()
      type(list_type) :: list
      call list%append(1.0_real32)
      call list%append(1.0_real64)
      call list%append((1.0_real32,2.0_real32))
      call list%append((1.0_real64,2.0_real64))
      if(count_lines(list)/=4)call fail("showall: floating point")
    end subroutine

    integer function length_of(var)
      !! length of a string, or -1 if it is not a string
      class(*),intent(in) :: var
      length_of=-1
      select type(var)
      type is(character(len=*))
        length_of=len(var)
      end select
    end function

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
