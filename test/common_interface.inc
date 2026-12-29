    ! Operations which must give the same result in both modules. This is included by `test_common_interface.f90`.
    !   list,other,third : lists
    !   pos              : list (`m_linkedlist`) or operator of `list` (`m_unlimited_polymorphic_linkedlist`)
    !   ptr,other_ptr    : pointers to an element
    !   copy             : allocatable variable

    ! empty list
    if(list%size()/=0) call fail(name//": size of an empty list")
    call list%pop_front(ptr)
    if(associated(ptr)) call fail(name//": pop_front of an empty list")
    call list%pop_back(ptr)
    if(associated(ptr)) call fail(name//": pop_back of an empty list")
    call list%sort(comp=is_less)
    call list%apply(add_value)
    call pos%head()
    call pos%get_ptr(ptr)
    if(associated(ptr)) call fail(name//": get_ptr of an empty list")

    ! add elements to both ends, and visit them in both directions
    call list%push_back(item(2))
    call list%push_front(item(1))
    call list%push_back(item(3))
    if(list%size()/=3) call fail(name//": size")
    call pos%head()
    do i=1,list%size()
      call pos%get_ptr(ptr)
      if(value(ptr)/=i) call fail(name//": head to tail")
      call pos%next()
    end do
    call pos%tail()
    do i=list%size(),1,-1
      call pos%get_alloc(copy)
      if(value(copy)/=i) call fail(name//": tail to head")
      call pos%prev()
    end do

    ! copy, move and clear
    other = list
    call other%push_back(item(4))
    if(list%size()/=3 .or. other%size()/=4) call fail(name//": copy")
    call list%splice(other)
    if(list%size()/=7 .or. other%size()/=0) call fail(name//": splice")
    call list%push_back(item(5))
    call third%splice(list)
    if(third%size()/=8 .or. list%size()/=0) call fail(name//": splice to an empty list")
    call list%splice(third)

    ! sort 1,2,3,1,2,3,4,5
    call list%sort(comp=is_less)
    call check_order([1,1,2,2,3,3,4,5])
    call list%sort(comp=is_less, passdata=.true.) ! reversed
    call check_order([5,4,3,3,2,2,1,1])

    ! change all elements
    call list%apply(add_value)
    call check_order([6,5,4,4,3,3,2,2])
    call list%apply(add_value, passdata=10, parallel=.true.)
    call check_order([16,15,14,14,13,13,12,12])

    ! take elements out of both ends
    call list%pop_front(ptr)
    if(value(ptr)/=16) call fail(name//": pop_front")
    deallocate(ptr)
    call list%pop_back(ptr)
    if(value(ptr)/=12) call fail(name//": pop_back")
    deallocate(ptr)
    call check_order([15,14,14,13,13,12])

    ! delete elements by a condition
    call list%remove_if(is_multiple, passdata=5)
    call check_order([14,14,13,13,12])
    call list%remove_if(is_multiple, passdata=5, n_removed=i)
    if(i/=0) call fail(name//": remove_if for no element")
    call check_order([14,14,13,13,12])
    call list%remove_if(is_multiple, n_removed=i) ! even numbers
    if(i/=3) call fail(name//": number of elements deleted by remove_if")
    call check_order([13,13])
    call list%remove_if(is_multiple, passdata=13, n_removed=i) ! all elements
    if(i/=2 .or. list%size()/=0) call fail(name//": remove_if for all elements")
    call list%remove_if(is_multiple, n_removed=i)
    if(i/=0) call fail(name//": remove_if for an empty list")
    call list%push_back(item(13))
    call list%push_back(item(12))
    call list%push_front(item(13))
    call list%push_front(item(14))
    call list%push_front(item(14))
    call list%push_front(item(15))
    call check_order([15,14,14,13,13,12])

    ! use an index as the position
    call list%insert(1, item(21))       ! before the head
    call list%insert(7, item(27))       ! before the tail
    call list%insert(3, item(23))       ! middle
    call check_order([21,15,23,14,14,13,13,27,12])
    call list%insert_after(9, item(30)) ! after the tail
    call list%insert_after(1, item(22)) ! after the head
    call list%insert_after(6, item(26)) ! middle
    call check_order([21,22,15,23,14,14,26,13,13,27,12,30])
    call list%erase(12)
    call list%erase(1)
    call list%erase(6)
    call check_order([22,15,23,14,14,13,13,27,12])
    call pos%head()
    do i=1,list%size()
      call pos%get_ptr(ptr)
      call list%get_alloc(i, copy)
      if(value(copy)/=value(ptr)) call fail(name//": get_alloc with an index")
      call list%get_ptr(i, other_ptr)
      if(.not.associated(other_ptr, ptr)) call fail(name//": get_ptr with an index")
      call pos%next()
    end do

    ! an index out of range shows a message, and does not change the list
    do i=0,10,10
      call list%insert(i, item(99))
      call list%insert_after(i, item(99))
      call list%erase(i)
      call list%get_ptr(i, ptr)
      if(associated(ptr)) call fail(name//": get_ptr out of range")
      call list%get_alloc(1, copy)
      call list%get_alloc(i, copy)
      if(allocated(copy)) call fail(name//": get_alloc out of range")
    end do
    call check_order([22,15,23,14,14,13,13,27,12])

    ! `clear`, and use the list again
    call list%clear()
    if(list%size()/=0) call fail(name//": clear")
    call list%insert(1, item(99))
    call list%erase(1)
    if(list%size()/=0) call fail(name//": index of an empty list")
    call list%push_back(item(7))
    call list%push_front(item(6))
    call check_order([6,7])
    call list%clear()
    call other%clear()
    call third%clear()
