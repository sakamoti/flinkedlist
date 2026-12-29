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

  type :: watcher_type
    !! the finalizer uses a list
    type(list_type),pointer :: list=>null()
    integer :: action=0
    contains
      final :: watcher_final
  end type
  integer,parameter :: action_none=0,action_count=1,action_delete_head=2,action_get_alloc=3,action_append=4

  type :: holder_type
    type(list_type) :: list
    integer :: id=0
  end type
  integer :: n_elements=0
  integer :: n_compared=0
  type(list_type),pointer :: sorted_list=>null() !! list which is changed by the function for `sort`
  type(list_type),pointer :: applied_list=>null() !! list which is changed by the procedure for `apply`
  integer :: applied_values(3)=0 !! first values given to the procedure for `apply`
  integer :: n_applied=0
  logical :: is_multithread=.false. !! TRUE if the procedure for `apply` was called by several threads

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

    recursive subroutine watcher_final(self)
      type(watcher_type),intent(inout) :: self
      type(node_operator_type) :: node
      class(*),allocatable :: var
      select case(self%action)
      case(action_count)
        n_elements=self%list%count()
        call self%list%showall()
      case(action_delete_head)
        call node%init(self%list)
        call self%list%delete(node)
      case(action_get_alloc)
        n_elements=self%list%count()
        call node%init(self%list)
        call node%get_alloc(var)
      case(action_append)
        call self%list%append(99)
      end select
    end subroutine

    subroutine show_with_passdata(obj,passdata,fid)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      integer,intent(in),optional :: fid
      if(.not.present(passdata))then
        write(fid,*)"no passdata"
        return
      end if
      select type(passdata)
      type is(integer)
        write(fid,'(a,i0)')"passdata=",passdata
      end select
    end subroutine

    logical function is_larger_with_count(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      n_compared=n_compared+1
      is_larger_with_count=is_larger(one,two)
    end function

    logical function is_larger_with_append(one,two,passdata)
      !! append an element to the list which is being sorted at the third comparison
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_larger_with_append=is_larger_with_count(one,two)
      if(n_compared==3)call sorted_list%append(99)
    end function

    logical function is_larger_with_delete(one,two,passdata)
      !! delete the head of the list which is being sorted at the third comparison
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      type(node_operator_type) :: node
      is_larger_with_delete=is_larger_with_count(one,two)
      if(n_compared/=3)return
      call node%init(sorted_list)
      call sorted_list%delete(node)
    end function

    logical function is_less_tens(one,two,passdata)
      !! compare numbers without their last digits, for `comp` of `sort`
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_less_tens=.false.
      select type(one)
      type is(integer)
        select type(two)
        type is(integer)
          is_less_tens=one/10<two/10
        end select
      end select
    end function

    logical function is_less_with_push(one,two,passdata)
      !! add an element to the list which is being sorted
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_less_with_push=is_less_tens(one,two)
      call sorted_list%push_back(99)
    end function

    logical function is_even(obj,passdata)
      !! for `remove_if`. If `passdata` is present, the head of `sorted_list` is replaced at the call of the number
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      is_even=.false.
      select type(obj)
      type is(integer)
        is_even=mod(obj,2)==0
      end select
      n_compared=n_compared+1
      if(.not.present(passdata))return
      select type(passdata)
      type is(integer)
        if(n_compared/=passdata)return
      end select
      call sorted_list%erase(1)
      call sorted_list%push_front(98)
    end function

    logical function is_even_with_sort(obj,passdata)
      !! for `remove_if`. `sorted_list` is sorted at the call of the number `passdata`
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      is_even_with_sort=is_even(obj)
      select type(passdata)
      type is(integer)
        if(n_compared==passdata)call sorted_list%sort(comp=is_less_tens)
      end select
    end function

    logical function is_not_integer(obj,passdata)
      class(*),intent(in) :: obj
      class(*),intent(in),optional :: passdata
      select type(obj)
      type is(integer)
        is_not_integer=.false.
      class default
        is_not_integer=.true.
      end select
    end function

    recursive subroutine add_value(obj,passdata)
      !! add `passdata` (or 1) to an integer. Append 0 to an inner list, and add the value to its elements
      !$ use omp_lib,only:omp_get_num_threads
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      integer :: n,val
      val=1
      if(present(passdata))then
        select type(passdata)
        type is(integer)
          val=passdata
        end select
      endif
      select type(obj)
      type is(integer)
        !$omp atomic capture
        n_applied=n_applied+1
        n=n_applied
        !$omp end atomic
        if(n<=size(applied_values))applied_values(n)=obj
        !$ if(omp_get_num_threads()>1)then
        !$omp atomic write
        !$ is_multithread=.true.
        !$ endif
        obj=obj+val
      type is(character(len=*))
        obj=repeat("x",len(obj))
      class is(list_type)
        call obj%append(0)
        call obj%apply(add_value,passdata=passdata)
      end select
    end subroutine

    subroutine add_value_with_sort(obj,passdata)
      !! sort the list at the first element
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      call add_value(obj,passdata)
      if(n_applied==1)call applied_list%sort(comp=is_less_tens)
    end subroutine

    subroutine add_value_with_append(obj,passdata)
      !! append an element to the list at the second element
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      call add_value(obj,passdata)
      if(n_applied==2)call applied_list%append(99)
    end subroutine

    subroutine add_value_with_delete(obj,passdata)
      !! delete the tail of the list at the second element
      class(*),intent(inout) :: obj
      class(*),intent(in),optional :: passdata
      type(node_operator_type) :: node
      call add_value(obj,passdata)
      if(n_applied/=2)return
      call node%init(applied_list)
      call node%tail()
      call applied_list%delete(node)
    end subroutine

    logical function is_larger_tens(one,two,passdata)
      !! compare numbers without their last digits
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_larger_tens=.false.
      select type(one)
      type is(integer)
        select type(two)
        type is(integer)
          is_larger_tens=one/10>two/10
        end select
      end select
    end function

    logical function is_longer(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      is_longer=.false.
      select type(one)
      type is(character(len=*))
        select type(two)
        type is(character(len=*))
          is_longer=len(one)>len(two)
        end select
      end select
    end function

    logical function compare_by_passdata(one,two,passdata)
      class(*),intent(in) :: one,two
      class(*),intent(in),optional :: passdata
      compare_by_passdata=is_larger(one,two)
      if(present(passdata))compare_by_passdata=.not.compare_by_passdata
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
  call delete_by_operator_of_another_list()
  call delete_element_twice()
  call append_by_uninitialized_operator()
  call append_by_copied_element()
  call show_no_element()
  call move_after_deleting_only_element()
  call reset_assigned_list()
  call append_empty_ucs4_string()
  call sort_with_passdata()
  call sort_lists_of_each_length()
  call sort_equal_elements()
  call sort_strings()
  call sort_long_list()
  call sort_with_operator()
  call sort_with_change_of_list()
  call apply_to_elements()
  call apply_in_parallel()
  call apply_to_inner_lists()
  call apply_with_change_of_list()
  call insert_elements()
  call insert_with_wrong_operator()
  call use_operator_with_index()
  call get_alloc_with_index()
  call pop_elements()
  call remove_if_with_operators()
  call remove_if_with_change_of_list()
  call remove_if_with_sort_in_function()
  call apply_with_sort_in_procedure()
  call remove_if_with_finalizer()
  call splice_lists()
  call sort_with_comp()
  call show_contents()
  call show_with_additional_data()
  call move_from_deleted_element(.true.)
  call move_from_deleted_element(.false.)
  call delete_by_uninitialized_operator()
  call assign_element_to_whole_array()
  call use_list_in_finalizer()
  call delete_next_element_in_finalizer()
  call get_alloc_in_finalizer()
  call get_alloc_from_list_in_same_variable()
  call get_alloc_from_holder_in_same_variable()
  call append_in_finalizer_during_assignment()
  call assign_holder()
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
      type(list_type) :: a1(2),a2(2,2),a3(1,1,2),a4(1,1,1,2),a5(1,1,1,1,2),a6(1,1,1,1,1,2),a7(1,1,1,1,1,1,2)
      type(list_type) :: a15(1,1,1,1,1,1,1,1,1,1,1,1,1,1,2) ! this uses the procedures of all lower ranks
      type(list_type),allocatable :: b2(:,:)
      allocate(b2(2,2))
      call a1(2)%append(1)
      call a2(1,2)%append(1)
      call a3(1,1,2)%append(1)
      call a4(1,1,1,2)%append(1)
      call a5(1,1,1,1,2)%append(1)
      call a6(1,1,1,1,1,2)%append(1)
      call a7(1,1,1,1,1,1,2)%append(1)
      call a15(1,1,1,1,1,1,1,1,1,1,1,1,1,1,2)%append(1)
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

    subroutine delete_by_operator_of_another_list()
      type(list_type),target :: list,other
      type(node_operator_type) :: node
      call fill(list,[1,2])
      call fill(other,[3,4])
      call node%init(other)
      call list%delete(node)
      call check(list,[1,2],"delete: operator of another list")
      call check(other,[3,4],"delete: list which the operator points")
    end subroutine

    subroutine delete_element_twice()
      type(list_type),target :: list
      type(node_operator_type) :: node,other
      call fill(list,[1,2,3])
      call node%init(list)
      call other%init(list)
      call list%delete(node)
      call list%delete(other)
      call check(list,[2,3],"delete: element already deleted")
    end subroutine

    subroutine move_from_deleted_element(is_tail)
      logical,intent(in) :: is_tail
      type(list_type),target :: list
      type(node_operator_type) :: node,other
      call fill(list,[1,2,3])
      call node%init(list)
      call other%init(list)
      call list%delete(node)
      if(is_tail)then
        call other%tail()
        if(value_of(other)/=3)call fail("tail: element already deleted")
      else
        call other%prev()
        if(.not.is_null(other))call fail("prev: element already deleted")
      end if
    end subroutine

    subroutine append_by_uninitialized_operator()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1])
      call list%append(2,addloc=node)
      call check(list,[1],"append: operator is not initialized")
    end subroutine

    subroutine append_by_copied_element()
      type(list_type),target :: list
      type(node_operator_type),allocatable :: array(:)
      call fill(list,[1])
      array=list%listarray()
      call list%delall()
      call list%append(2,addloc=array(1))
      call check(list,[integer ::],"append: copy as addloc of an empty list")
    end subroutine

    subroutine show_no_element()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call node%init(list)
      call node%show()
    end subroutine

    subroutine move_after_deleting_only_element()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1])
      call node%init(list)
      call list%delete(node)
      call fill(list,[2,3])
      call node%next()
      if(value_of(node)/=2)call fail("next: after the only element was deleted")
    end subroutine

    subroutine reset_assigned_list()
      type(list_type),target :: list,other
      type(node_operator_type) :: node
      call fill(list,[1,2])
      other=list
      call node%init(other)
      call reset(other)
      if(.not.is_null(node))call fail("assigned list: element was deleted by intent(out)")
    end subroutine

    subroutine reset(list)
      type(list_type),intent(out) :: list
      if(list%count()/=0)call fail("reset")
    end subroutine

    subroutine append_empty_ucs4_string()
      integer,parameter :: ucs4=selected_char_kind("ISO_10646")
      type(list_type),target :: list
      type(node_operator_type) :: node
      class(*),allocatable :: var
      character(kind=ucs4,len=3) :: line
      line=ucs4_"   "
      call list%append(trim(line))
      call node%init(list)
      call node%get_alloc(var)
      if(.not.allocated(var))call fail("empty UCS-4 string")
    end subroutine

    subroutine sort_lists_of_each_length()
      type(list_type) :: list
      integer :: values(20),n,i,j,k,tmp,seed
      seed=1
      do n=0,size(values)
        do k=1,5
          values=[(i,i=1,size(values))]
          do i=n,2,-1
            seed=mod(seed*137+29,4096)
            j=1+mod(seed/8,i)
            tmp=values(i)
            values(i)=values(j)
            values(j)=tmp
          end do
          call list%delall()
          call fill(list,values(:n))
          call list%sort(is_larger)
          call check(list,[(i,i=1,n)],"sort: list of each length")
        end do
      end do
    end subroutine

    subroutine sort_equal_elements()
      type(list_type),target :: list
      type(node_operator_type) :: node
      integer,parameter :: expected(5)=[2,2,1,1,1]
      integer :: i
      call fill(list,[31,12,33,14,25,16,32])
      call list%sort(is_larger_tens)
      call check(list,[12,14,16,25,31,33,32],"sort: order of equal elements")
      ! the function returns TRUE for equal elements in both directions
      call list%delall()
      call fill(list,[1,2,1,2,1])
      call list%sort(compare_by_passdata,1)
      if(list%count()/=size(expected))call fail("sort: number of equal elements")
      call node%init(list)
      do i=1,size(expected)
        if(value_of(node)/=expected(i))call fail("sort: TRUE for equal elements")
        call node%next()
      end do
    end subroutine

    subroutine sort_strings()
      !! each string must keep its length
      type(list_type),target :: list
      type(node_operator_type) :: node
      class(*),pointer :: ptr
      integer :: i
      call list%append("ccc")
      call list%append("")
      call list%append("dddd")
      call list%append("a")
      call list%append("bb")
      call list%sort(is_longer)
      call node%init(list)
      do i=0,4
        call node%get_ptr(ptr)
        select type(ptr)
        type is(character(len=*))
          if(len(ptr)/=i.or.ptr/=repeat(achar(96+max(i,1)),i))call fail("sort: string")
        class default
          call fail("sort: type of a string")
        end select
        call node%next()
      end do
    end subroutine

    subroutine sort_long_list()
      !! the number of comparisons must not be proportional to the square of the number of elements
      type(list_type) :: list
      integer,parameter :: n=1008 ! a prime number minus 1, so that the values are all different
      integer :: i
      call fill(list,[(mod(i*387,n+1),i=1,n)])
      n_compared=0
      call list%sort(is_larger_with_count)
      call check(list,[(i,i=1,n)],"sort: long list")
      if(n_compared>10*n)call fail("sort: too many comparisons")
    end subroutine

    subroutine sort_with_operator()
      !! an operator stays at the same position, and it still works after the sort
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[3,1,2])
      call node%init(list)
      call list%sort(is_larger)
      if(value_of(node)/=1)call fail("sort: operator at the head")
      call list%delete(node)
      call check(list,[2,3],"sort: delete after sort")
    end subroutine

    subroutine sort_with_change_of_list()
      !! the list must be kept if the function given to `sort` changes it
      type(list_type),target :: list
      call fill(list,[5,4,3,2,1])
      sorted_list=>list
      n_compared=0
      call list%sort(is_larger_with_append)
      if(n_compared/=3)call fail("sort: comparison after append")
      call check(list,[99,5,4,3,2,1],"sort: append in the function")
      n_compared=0
      call list%sort(is_larger_with_delete)
      if(n_compared/=3)call fail("sort: comparison after delete")
      call check(list,[5,4,3,2,1],"sort: delete in the function")
      call list%sort(is_larger)
      call check(list,[1,2,3,4,5],"sort: after the list was changed")
      sorted_list=>null()
    end subroutine

    subroutine apply_to_elements()
      !! the elements are processed in the order from the head
      type(list_type) :: list
      class(*),pointer :: ptr
      type(node_operator_type) :: node
      n_applied=0
      call list%apply(add_value)
      if(n_applied/=0)call fail("apply: empty list")
      call fill(list,[1,2,3])
      call list%apply(add_value)
      if(n_applied/=3.or.any(applied_values/=[1,2,3]))call fail("apply: order")
      call check(list,[2,3,4],"apply: values")
      call list%apply(add_value,passdata=10,parallel=.false.)
      call check(list,[12,13,14],"apply: passdata")
      call list%delall()
      call list%append("abc")
      call list%append("")
      call list%apply(add_value)
      call node%init(list)
      call node%tail()
      call node%get_ptr(ptr)
      select type(ptr)
      type is(character(len=*))
        if(ptr/="xxx".or.len(ptr)/=3)call fail("apply: string")
      class default
        call fail("apply: type of a string")
      end select
    end subroutine

    subroutine apply_in_parallel()
      !! each element must be processed once. This runs in parallel only if it is compiled with OpenMP
      !$ use omp_lib,only:omp_get_max_threads
      type(list_type) :: list
      integer :: i,k
      integer,parameter :: sizes(4)=[0,1,20,5000]
      is_multithread=.false.
      do i=1,size(sizes)
        call list%delall()
        call fill(list,[(k,k=1,sizes(i))])
        n_applied=0
        call list%apply(add_value,parallel=.true.)
        call list%apply(add_value,passdata=10000,parallel=.true.)
        if(n_applied/=2*sizes(i))call fail("parallel apply: number of calls")
        call check(list,[(k+10001,k=1,sizes(i))],"parallel apply")
      end do
      !$ if(omp_get_max_threads()>1.and..not.is_multithread)call fail("parallel apply: number of threads")
    end subroutine

    subroutine apply_to_inner_lists()
      !! `apply` is called for inner lists in the procedure given to `apply`
      integer,parameter :: n_inner=200
      type(list_type),target :: list
      type(list_type) :: inner
      type(node_operator_type) :: node
      class(*),pointer :: ptr
      logical :: is_parallel
      integer :: i,j
      call fill(inner,[1,2,3])
      do i=1,2
        is_parallel=i==2
        call list%delall()
        do j=1,n_inner
          call list%append(inner)
        end do
        call list%apply(add_value,passdata=5,parallel=is_parallel)
        call node%init(list)
        do j=1,n_inner
          call node%get_ptr(ptr)
          select type(ptr)
          type is(list_type)
            call check(ptr,[5,6,7,8],"apply: inner list")
          class default
            call fail("apply: type of an inner list")
          end select
          call node%next()
        end do
      end do
      call check(inner,[1,2,3],"apply: original of the inner lists")
    end subroutine

    subroutine apply_with_change_of_list()
      !! the list must be kept if the procedure given to `apply` changes it
      type(list_type),target :: list
      call fill(list,[1,2,3,4])
      applied_list=>list
      n_applied=0
      call list%apply(add_value_with_append)
      if(n_applied/=2)call fail("apply: calls after append")
      call check(list,[99,2,3,3,4],"apply: append in the procedure")
      n_applied=0
      call list%apply(add_value_with_delete)
      if(n_applied/=2)call fail("apply: calls after delete")
      call check(list,[100,3,3,3],"apply: delete in the procedure")
      applied_list=>null()
    end subroutine

    subroutine insert_elements()
      !! the operator must stay at the same element
      type(list_type),target :: list
      type(node_operator_type) :: node
      call node%init(list)
      call list%insert(node,2) ! the list is empty
      call check(list,[2],"insert: empty list")
      call node%head()
      call list%insert(node,1)
      call check(list,[1,2],"insert: before the head")
      call list%insert_after(node,4)
      call check(list,[1,2,4],"insert_after: after the tail")
      if(value_of(node)/=2)call fail("insert: position of the operator")
      call node%next()
      call list%insert(node,3)
      call check(list,[1,2,3,4],"insert: middle")
      call node%head()
      call list%insert_after(node,15)
      call check(list,[1,15,2,3,4],"insert_after: middle")
      ! the operator is past the end after the tail was deleted
      call node%tail()
      call list%erase(node)
      call list%insert(node,6)
      call check(list,[1,15,2,3,6],"insert: past the end")
      call node%prev()
      if(value_of(node)/=6)call fail("insert: move from the end")
      call list%push_back(7)
      call list%push_front(0)
      call check(list,[0,1,15,2,3,6,7],"push after insert")
    end subroutine

    subroutine insert_with_wrong_operator()
      !! an error is shown, and the list is not changed
      type(list_type),target :: list,other
      type(node_operator_type) :: node,node2,not_initialized
      call fill(list,[1,2,3])
      call fill(other,[4])
      call list%insert(not_initialized,9)
      call list%insert_after(not_initialized,9)
      call node%init(other)
      call list%insert(node,9)
      call list%insert_after(node,9)
      call node%init(list)
      call node2%init(list)
      call list%erase(node)
      call list%insert(node2,9) ! the element was deleted by `node`
      call node%tail()
      call list%erase(node)
      call list%insert_after(node,9) ! past the end
      call check(list,[2],"insert: wrong operator")
      call check(other,[4],"insert: other list")
    end subroutine

    subroutine use_operator_with_index()
      !! operators must stay at the same elements if the list is changed with an index
      type(list_type),target :: list
      type(node_operator_type) :: node,node2
      call fill(list,[1,2,3])
      call node%init(list)
      call node%next()
      call node2%init(list)
      call node2%tail()
      call list%insert(1,0)
      call list%erase(2)
      if(value_of(node)/=2.or.value_of(node2)/=3)call fail("index: other elements")
      call list%erase(2)
      if(value_of(node)/=-huge(1))call fail("index: operator to the deleted element")
      if(value_of(node2)/=3)call fail("index: operator after a deletion")
      call list%insert_after(2,4)
      call node2%next()
      if(value_of(node2)/=4)call fail("index: move after an insertion")
      call check(list,[0,3,4],"index: operators")
    end subroutine

    subroutine get_alloc_with_index()
      !! the copy must be independent of the list. The old value may be the list which has the element
      type(list_type),target :: inner
      type(list_type) :: list
      class(*),allocatable :: res
      call list%push_back("")
      call list%push_back("text")
      call list%get_alloc(1,res)
      select type(res)
      type is(character(len=*))
        if(len(res)/=0)call fail("get_alloc with an index: empty string")
      class default
        call fail("get_alloc with an index: type")
      end select
      call list%get_alloc(2,res)
      call list%clear()
      select type(res)
      type is(character(len=*))
        if(res/="text")call fail("get_alloc with an index: string")
      class default
        call fail("get_alloc with an index: type")
      end select
      call fill(inner,[1,2])
      deallocate(res)
      call list%push_back(inner)
      call list%get_alloc(1,res)
      call get_from_itself(res)
      select type(res)
      type is(integer)
        if(res/=2)call fail("get_alloc with an index: value of the inner list")
      class default
        call fail("get_alloc with an index: type")
      end select
    end subroutine

    subroutine get_from_itself(res)
      !! replace the list in `res` with its second element
      class(*),allocatable,target,intent(inout) :: res
      type(list_type),pointer :: list
      list=>null()
      select type(res)
      type is(list_type)
        list=>res
      end select
      call list%get_alloc(2,res)
    end subroutine

    subroutine pop_elements()
      type(list_type),target :: list
      type(list_type) :: inner
      type(node_operator_type) :: node
      class(*),pointer :: ptr
      call fill(list,[1,2,3])
      call node%init(list)
      call node%tail()
      call list%pop_back(ptr)
      call check_popped(ptr,3)
      call node%get_ptr(ptr)
      if(associated(ptr))call fail("pop: operator to the element taken out")
      call check(list,[1,2],"pop_back")
      call list%pop_front(ptr)
      call check_popped(ptr,1)
      call list%pop_front(ptr)
      call check_popped(ptr,2)
      call check(list,[integer ::],"pop: last element")
      call list%push_back(4)
      call check(list,[4],"pop: use the list again")
      call fill(inner,[5,6])
      call list%push_back("")
      call list%push_back(inner)
      call list%pop_back(ptr)
      select type(ptr)
      type is(list_type)
        call check(ptr,[5,6],"pop: inner list")
      class default
        call fail("pop: type of an inner list")
      end select
      deallocate(ptr)
      call list%pop_back(ptr)
      select type(ptr)
      type is(character(len=*))
        if(len(ptr)/=0)call fail("pop: empty string")
      class default
        call fail("pop: type of an empty string")
      end select
      deallocate(ptr)
      call check(list,[4],"pop: rest")
    end subroutine

    subroutine check_popped(ptr,expected)
      class(*),pointer,intent(inout) :: ptr
      integer,intent(in) :: expected
      if(.not.associated(ptr))call fail("pop: no element")
      select type(ptr)
      type is(integer)
        if(ptr/=expected)call fail("pop: value")
      class default
        call fail("pop: type")
      end select
      deallocate(ptr)
    end subroutine

    subroutine remove_if_with_operators()
      !! operators which point to other elements must stay there
      type(list_type),target :: list
      type(node_operator_type) :: node,node2,node3
      call fill(list,[2,4,5,6,7,8])
      call node%init(list)
      call node2%init(list)
      call node2%next()
      call node2%next()
      call node3%init(list)
      call node3%tail()
      call list%remove_if(is_even)
      if(value_of(node)/=-huge(1).or.value_of(node3)/=-huge(1))call fail("remove_if: operator to a deleted element")
      if(value_of(node2)/=5)call fail("remove_if: operator to another element")
      call node2%next()
      if(value_of(node2)/=7)call fail("remove_if: move after the deletion")
      call list%push_back(9)
      call check(list,[5,7,9],"remove_if: operators")
    end subroutine

    subroutine remove_if_with_change_of_list()
      !! no element must be deleted if the function changes the list
      type(list_type),target :: list
      integer :: i,n
      sorted_list=>list
      do i=1,4
        call list%clear()
        call fill(list,[2,3,4,5])
        n_compared=0
        n=-1
        call list%remove_if(is_even,passdata=i,n_removed=n)
        if(n/=0)call fail("remove_if: number of elements after a change of the list")
        if(n_compared/=i)call fail("remove_if: calls after a change of the list")
        call check(list,[98,3,4,5],"remove_if: change of the list in the function")
      end do
      sorted_list=>null()
    end subroutine

    subroutine remove_if_with_sort_in_function()
      !! no element must be deleted if the function sorts the list, since the results belong to the old order
      type(list_type),target :: list
      integer :: i,n
      sorted_list=>list
      do i=1,4
        call list%clear()
        call fill(list,[41,12,33,24])
        n_compared=0
        n=-1
        call list%remove_if(is_even_with_sort,passdata=i,n_removed=n)
        if(n/=0)call fail("remove_if: number of elements after a sort in the function")
        if(n_compared/=i)call fail("remove_if: calls after a sort in the function")
        call check(list,[12,24,33,41],"remove_if: sort in the function")
      end do
      call list%remove_if(is_even)
      call check(list,[33,41],"remove_if: after a sort in the function")
      sorted_list=>null()
    end subroutine

    subroutine apply_with_sort_in_procedure()
      !! all elements must be processed once, even if the procedure sorts the list
      type(list_type),target :: list
      call fill(list,[41,12,33,24])
      applied_list=>list
      n_applied=0
      call list%apply(add_value_with_sort)
      if(n_applied/=4)call fail("apply: number of calls after a sort")
      call check(list,[13,25,34,42],"apply: sort in the procedure")
      applied_list=>null()
    end subroutine

    subroutine remove_if_with_finalizer()
      !! the finalizers of the deleted elements delete the head of the same list
      type(list_type),target :: list
      type(list_type) :: inner
      type(watcher_type) :: watcher
      call fill(inner,[1,2])
      call fill(list,[1,2,3])
      ! the deleted elements are at the head, so that the finalizer of the first one must not reach the second one
      watcher%list=>list
      watcher%action=action_delete_head
      call list%push_front(watcher)
      call list%push_front(watcher)
      watcher%action=action_none ! this variable is also finalized
      call list%push_back(inner)
      call list%push_back("")
      call list%push_back(4)
      call list%remove_if(is_not_integer)
      call check(list,[3,4],"remove_if: finalizers which use the list")
    end subroutine

    subroutine splice_lists()
      type(list_type),target :: list,other,third
      type(node_operator_type) :: node,node_other
      call fill(list,[1,2])
      call fill(other,[3,4])
      call node%init(list)
      call node_other%init(other)
      call list%splice(other)
      call check(list,[1,2,3,4],"splice")
      call check(other,[integer ::],"splice: other list")
      if(value_of(node)/=1)call fail("splice: operator of the list")
      if(value_of(node_other)/=-huge(1))call fail("splice: operator of the other list")
      call other%push_back(5)
      call node_other%head()
      if(value_of(node_other)/=5)call fail("splice: use the other list again")
      call list%splice(list)
      call check(list,[1,2,3,4],"splice: list itself")
      call list%splice(third)
      call check(list,[1,2,3,4],"splice: empty list")
      call third%splice(list) ! no element was ever added to `third`
      call node%init(third)
      call node%tail()
      call third%erase(node)
      call third%push_back(6)
      call check(third,[1,2,3,6],"splice: to an empty list")
    end subroutine

    subroutine sort_with_comp()
      !! the order of equal elements must be kept. `comp` has the opposite meaning of `func`
      type(list_type),target :: list
      call fill(list,[21,12,31,11,22,15])
      call list%sort(comp=is_less_tens)
      call check(list,[12,11,15,21,22,31],"sort: comp")
      call list%sort(is_less_tens) ! `func`
      call check(list,[31,21,22,12,11,15],"sort: func")
      call list%sort()
      call list%sort(is_less_tens,comp=is_less_tens)
      call check(list,[31,21,22,12,11,15],"sort: wrong arguments")
      sorted_list=>list
      call list%sort(comp=is_less_with_push)
      call check(list,[31,21,22,12,11,15,99],"sort: change of the list in comp")
      sorted_list=>null()
    end subroutine

    subroutine sort_with_passdata()
      type(list_type),target :: list
      call fill(list,[2,3,1])
      call list%sort(compare_by_passdata)
      call check(list,[1,2,3],"sort: without passdata")
      call list%sort(compare_by_passdata,1)
      call check(list,[3,2,1],"sort: with passdata")
    end subroutine

    subroutine show_contents()
      type(list_type),target :: list
      ! the number is the index of the element, which is 1 for the head
      character(len=80),parameter :: expected(12)=[character(len=80) :: &
        " Item 1/12;   1", " Item 2/12;   2", " Item 3/12;   3", " Item 4/12;   4", &
        " Item 5/12;   T", " Item 6/12;   abc", " Item 7/12;   1.50000000", " Item 8/12;   2.5000000000000000", &
        " Item 9/12;   3.50000000000000000000000000000000000", " Item 10/12;   (1.00000000,2.00000000)", &
        " Item 11/12;   (3.0000000000000000,4.0000000000000000)", " Item 12/12;   unrecognised item"]
      character(len=80) :: line
      type :: other_type
        integer :: i=0
      end type
      integer :: unit,i,istat
      call list%append(other_type())
      call list%append((3.0_real64,4.0_real64))
      call list%append((1.0_real32,2.0_real32))
      call list%append(3.5_real128)
      call list%append(2.5_real64)
      call list%append(1.5_real32)
      call list%append("abc")
      call list%append(.true.)
      call list%append(4_int64)
      call list%append(3_int32)
      call list%append(2_int16)
      call list%append(1_int8)
      open(newunit=unit,status="scratch",action="readwrite")
      call list%showall(fid=unit)
      rewind(unit)
      do i=1,12
        read(unit,"(a)",iostat=istat)line
        if(istat/=0)call fail("showall: too few lines")
        if(squeeze(line)/=squeeze(expected(i)))call fail("showall: got '"//trim(line)//"', expected '"//trim(expected(i))//"'")
      end do
      close(unit)
    end subroutine

    subroutine show_with_additional_data()
      type(list_type),target :: list,inner
      type(node_operator_type) :: node
      character(len=80) :: line
      integer :: unit
      call list%append(inner) ! not an intrinsic type, so that showproc is called
      open(newunit=unit,status="scratch",action="readwrite")
      call list%showall(showproc=show_with_passdata,passdata=5,fid=unit)
      call node%init(list)
      call node%show(showproc=show_with_passdata,passdata=6,fid=unit)
      rewind(unit)
      read(unit,"(a)")line
      if(index(line,"passdata=5")==0)call fail("showall: passdata")
      read(unit,"(a)")line
      if(index(line,"passdata=6")==0)call fail("show: passdata")
      close(unit)
    end subroutine

    function squeeze(line)result(res)
      character(len=*),intent(in) :: line
      character(len=len(line)) :: res
      integer :: i,n
      res=" "
      n=0
      do i=1,len(line)
        if(line(i:i)==" ")cycle
        n=n+1
        res(n:n)=line(i:i)
      end do
    end function

    subroutine delete_by_uninitialized_operator()
      type(list_type),target :: list
      type(node_operator_type) :: node
      call fill(list,[1])
      call list%delete(node)
      call check(list,[1],"delete: operator is not initialized")
    end subroutine

    subroutine assign_element_to_whole_array()
      !! the right side is also one of the elements which are assigned
      type(list_type) :: lists(3)
      integer :: i
      call fill(lists(1),[1])
      call fill(lists(2),[2,3])
      lists=lists(2)
      do i=1,3
        call check(lists(i),[2,3],"assignment: an element to the whole array")
      end do
      lists(1)=lists(1)
      call check(lists(1),[2,3],"assignment: a list to itself")
    end subroutine

    subroutine use_list_in_finalizer()
      !! the list must be empty when the finalizers of its elements are called by `delall`
      type(list_type),target :: list
      type(watcher_type) :: element
      call list%append(0)
      element%list=>list
      element%action=action_count
      call list%append(element)
      element%action=action_none
      call list%append(0)
      n_elements=-1
      call list%delall()
      if(n_elements/=0)call fail("delall: list in a finalizer")
    end subroutine

    subroutine delete_next_element_in_finalizer()
      type(list_type),target :: list
      type(node_operator_type) :: node
      type(watcher_type) :: element
      call fill(list,[2,3])
      element%list=>list
      element%action=action_delete_head
      call list%append(element)
      element%action=action_none
      call node%init(list)
      call list%delete(node) ! the finalizer deletes `2`, which is the new head
      call check(list,[3],"delete: next element is deleted in a finalizer")
      if(.not.is_null(node))call fail("delete: next element was deleted in a finalizer")
      call node%head()
      if(value_of(node)/=3)call fail("delete: head after a finalizer")
    end subroutine

    subroutine get_alloc_in_finalizer()
      !! the finalizer of the old value calls `get_alloc`, too. This needs `-fcheck=all` to be detected
      type(list_type),target :: list,other
      type(node_operator_type) :: node
      type(watcher_type) :: element
      class(*),allocatable :: var
      call fill(list,[1])
      call fill(other,[2])
      element%list=>other
      element%action=action_get_alloc
      allocate(var,source=element)
      element%action=action_none
      n_elements=-1
      call node%init(list)
      call node%get_alloc(var)
      if(n_elements/=1)call fail("get_alloc: finalizer of the old value")
      select type(var)
      type is(integer)
        if(var/=1)call fail("get_alloc: value")
      class default
        call fail("get_alloc: type")
      end select
    end subroutine

    subroutine get_alloc_from_list_in_same_variable()
      !! the variable for the result has the list which the operator points to
      type(list_type),target :: list,inner
      type(node_operator_type) :: node
      class(*),allocatable,target :: var
      call fill(inner,[7,8])
      call list%append(inner)
      call node%init(list)
      call node%get_alloc(var)
      select type(var)
      class is(list_type)
        call node%init(var)
      class default
        call fail("get_alloc: list")
      end select
      call node%get_alloc(var)
      select type(var)
      type is(integer)
        if(var/=7)call fail("get_alloc: element of the list in the same variable")
      class default
        call fail("get_alloc: type of the element of the list in the same variable")
      end select
      ! a list is replaced with nothing
      call list%delall()
      call list%append(inner)
      call node%init(list)
      call node%get_alloc(var)
      call list%delall()
      call node%get_alloc(var)
      if(allocated(var))call fail("get_alloc: list must be deallocated if there is no element")
    end subroutine

    subroutine get_alloc_from_holder_in_same_variable()
      !! the list which the operator points to is a component of the value which is replaced
      type(node_operator_type) :: node
      class(*),allocatable,target :: var
      allocate(holder_type::var)
      select type(var)
      type is(holder_type)
        call fill(var%list,[7,8])
        call node%init(var%list)
      end select
      call node%get_alloc(var)
      select type(var)
      type is(integer)
        if(var/=7)call fail("get_alloc: element of a list in the old value")
      class default
        call fail("get_alloc: type of the element of a list in the old value")
      end select
    end subroutine

    subroutine append_in_finalizer_during_assignment()
      !! the element which a finalizer appends to the left side must not be lost
      type(list_type),target :: list,other
      type(watcher_type) :: element
      call fill(other,[1,2])
      element%list=>list
      element%action=action_append
      call list%append(element)
      element%action=action_none
      list=other
      call check(list,[99,1,2],"assignment: append in a finalizer")
      call check(other,[1,2],"assignment: right side after a finalizer")
    end subroutine

    subroutine assign_holder()
      !! the ways written in README to assign a type which has a list, if the left side has elements
      type(holder_type) :: holder,other
      type(named_list_type) :: list,copied
      call fill(holder%list,[1,2])
      holder%id=5
      call fill(other%list,[3])
      call other%list%delall()
      other=holder
      call check(other%list,[1,2],"holder: assignment after delall")
      if(other%id/=5)call fail("holder: component")
      other%list=holder%list
      call check(other%list,[1,2],"holder: assignment of the component")
      call fill(list%list_type,[1,2])
      call fill(copied%list_type,[3])
      copied%list_type=list%list_type
      call check(copied%list_type,[1,2],"extended list: assignment of the parent")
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
