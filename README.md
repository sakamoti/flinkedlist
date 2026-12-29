# flinkedlist

## flinkedlist, Fortran Linked List modules

- flinkedlist is a pure Fortran library providing simple linked lists.
- flinkedlist has two different types of linked lists. You can choose one of them.
  - `m_unlimited_polymorphic_linkedlist.f90`
    - this module define the linked list with node `class(*)`.
  - `m_linkedlist.f90`
    - this module define the linked list with node `type,abstract :: node_t`.
    - user must define your own extends type of `node_t`.

## Which module to use
The two modules differ in where the links to the neighboring elements are stored.

- `m_unlimited_polymorphic_linkedlist` is a non-intrusive list. The links are in an internal node which points to your data, like `GList` of GLib. Your data types need no change, unless they deallocate their own pointer components (see [NOTES](#notes)).
- `m_linkedlist` is an intrusive list. The links are in your own type, since it extends `node_t`. This is similar to `struct list_head` of the Linux kernel, but the list has copies of the nodes you append.

Both modules can hold elements of different types in one list.

| | `m_unlimited_polymorphic_linkedlist` | `m_linkedlist` |
|---|---|---|
| Use it when | you want to store built-in types or existing types as they are | you design the types of the elements, and they share type-bound procedures |
| Preparation | nothing | define types which extend `node_t` |
| Use of a value | `select type` for each type | `select type` for each type, or only for your base type to call its type-bound procedures |
| `append` adds to | the head, or next to a specified element (`addloc`) | the tail |
| Useful operations | sort, apply a procedure to all elements (also in parallel), show all elements, convert to an array | pop from both ends, insert and remove by index, join two lists |
| Iteration | any number of positions at the same time | one position for each list |
| Deallocation | automatic | call `clear` |

For example, `m_linkedlist` is suitable for a queue, a stack, or a list of shapes which have their own `area` function.

## Build
This repository is built using [fpm](https://fpm.fortran-lang.org/).
You can also use this library by compiling `f90` code with your main program source code, since it is no dependency other than fortran code.

If you use fpm, do the following.
```bash
# clone repository
git clone https://github.com/sakamoti/flinkedlist.git
cd flinkedlist

# install fpm from python package index
pip install fpm
# build and run test program
fpm test
# build and run example programs
fpm run --example "*"
```

To use `flinkedlist` within your fpm project, add the following to your `fpm.toml` file:
```toml
[dependencies]
flinkedlist = {git = "https://github.com/sakamoti/flinkedlist.git"}
```

## DOCUMENT (API)
(Not yet fully prepared)
If you don't have documentation tool, you should first install
[`ford`](https://forddocs.readthedocs.io/en/latest/index.html).
```bash
pip install ford
```
Then, auto generated documentation is available.
```bash
ford flinkedlist-doc-ford-settings.md
```

## USAGE
`m_unlimited_polymorphic_linkedlist` can hold data of any type.
```fortran
program example_polymorphic
  use m_unlimited_polymorphic_linkedlist
  implicit none
  type(list_type),target :: list
  type(node_operator_type) :: node
  class(*),pointer :: ptr
  integer :: i
  call list%append(3)       ! data is added to the head
  call list%append("text")
  call list%append(1.5)
  call node%init(list)      ! `node` points to the head
  do i=1,list%count()
    call node%get_ptr(ptr)
    select type(ptr)
    type is(integer)
      print *,"integer:",ptr
    type is(real)
      print *,"real:",ptr
    type is(character(len=*))
      print *,"string: ",ptr
    end select
    call node%next()
  end do
end program
```

`m_linkedlist` holds data of the types which extend `node_t`.
```fortran
module my_node
  use m_linkedlist
  implicit none
  type,extends(node_t) :: point_t
    real :: x = 0.0
    real :: y = 0.0
  end type
end module

program example_linkedlist
  use m_linkedlist
  use my_node
  implicit none
  type(list_t) :: list
  class(node_t),pointer :: node
  call list%append(point_t(x=1.0, y=2.0)) ! a node is added to the tail
  call list%append(point_t(x=3.0, y=4.0))
  call list%set_current_node_to_head()
  do while(.not.list%is_current_node_null())
    call list%get_current_nodeclass(node)
    select type(node)
    type is(point_t)
      print *,node%x,node%y
    end select
    call list%next()
  end do
  call list%clear()                       ! nodes are not deallocated automatically
end program
```

### Apply a procedure to all elements
`apply` of `m_unlimited_polymorphic_linkedlist` calls your procedure for each element. With `parallel=.true.`, the elements are processed in parallel by OpenMP.
```fortran
module my_procedure
  implicit none
  type :: vector_t
    real,allocatable :: x(:)
    real :: norm = 0.0
  end type
contains
  subroutine calc_norm(obj, passdata)
    class(*),intent(inout) :: obj
    class(*),intent(in),optional :: passdata ! data given to `passdata` of `apply`
    select type(obj)
    type is(vector_t)
      obj%norm = norm2(obj%x)
    end select
  end subroutine
end module

program example_apply
  use m_unlimited_polymorphic_linkedlist
  use my_procedure
  implicit none
  type(list_type) :: list
  type(node_operator_type) :: node
  type(vector_t) :: vector
  class(*),pointer :: ptr
  integer :: i
  do i=1,100
    vector%x = [real(i), real(i)]
    call list%append(vector)
  end do
  call list%apply(calc_norm, parallel=.true.)
  call node%init(list)
  call node%get_ptr(ptr)
  select type(ptr)
  type is(vector_t)
    print *,"norm of the last vector:",ptr%norm
  end select
end program
```
Compile your program and this library with OpenMP. Otherwise `parallel` has no effect, and the elements are processed one by one.
```bash
fpm run --profile release --flag "-fopenmp"
```
The number of threads can be set by the environment variable `OMP_NUM_THREADS`. This is useful if each element needs much calculation. It is not for very light work such as an addition, since following the links takes most of the time.

### More examples
Please check these codes for more examples.
- Usage of `m_unlimited_polymorphic_linkedlist.f90`
  - `example/example_m_unlimited_polymorphic_linkedlist.f90`
- Usage of `m_linkedlist.f90`
  - `example/example_m_linkedlist.f90`
  - `example/m_linkedlist_node_definitioin.f90`

## NOTES
- Both modules
  - `b = a` copies all elements. If `b` is allocatable, allocate it with the shape of `a` before the assignment.
  - Do not assign overlapping parts of an array of lists, such as `a = a(2:1:-1)`. Copy them to another array first. `a = a(1)` is available. An assignment of a list to itself does nothing.
  - If a list is an allocatable component of a derived type, an assignment of the derived type does not copy the elements with gfortran 15.2. Both variables share them, and they are deallocated twice. Allocate the component and assign it directly (`b%list = a%list`). An assignment to a `class(list_t),allocatable` variable has the same problem.
  - The elements are also shared, and deallocated twice, if a list is copied in one of the following ways. Declare the copy as `type(list_t)` or `type(list_type)`, and use `b = a`.
    - an assignment to a `class(*),allocatable` variable
    - `allocate(b, source=a)`
    - a structure constructor of a type which has a list as its component (`your_type(list=a)`)
    - a dummy argument which has the `value` attribute. Use `intent(in)`, and `b = a` in the procedure if you need a copy.
    - a `firstprivate` clause of OpenMP (see below)
  - Do not assign a list in the finalizer of an element. It can be a recursive call of the assignment.
  - A type whose finalizer deallocates its pointer component can not be an element. The elements are copied by `allocate(..., source=)`, which does not call the assignment defined for the type, so that the pointer is deallocated twice. Use an allocatable component instead.
  - If a type has a component of its own type (such as a tree), declare it as `class(your_type),allocatable`. With gfortran 15.2, the inner values of `type(your_type),allocatable` are not copied but shared, and deallocated twice. (If the component is an array, gfortran 15.2 does not deallocate the inner values of a local variable of the type, even without this library.)
  - With gfortran 15.2, the program crashes if an element has an empty string in a `class(*),allocatable` component. Use a `character(:),allocatable` component for strings. An empty string itself can be an element.
  - With gfortran 15.2, do not give the result of a function directly to `append` or `insert` if the result is `class(...),allocatable`. The result is not deallocated. Declare it as `type(your_type)`, or assign it to a variable first (`x = f()`).
  - Do not use a list in a `private` or `firstprivate` clause of OpenMP. With gfortran 15.2, a `private` list is not initialized, so that the program may crash, and a `firstprivate` list shares the elements with the original list. Declare a list for each thread in a `block` inside the parallel region, or in a procedure which is called there.
- `m_linkedlist.f90`
  - Nodes are not deallocated automatically. Call `clear` before a list goes out of scope.
  - Do not pass a list which has nodes to an `intent(out)` argument, since the nodes can not be deallocated any more. Use `intent(inout)` and call `clear` first.
  - Do not pass a node in a list to an `intent(out)` argument, since the list is cut there. Use `intent(inout)`, or make the new value in another variable and assign it to the node (`node = new_value`).
  - Nodes taken by `pop_head` or `pop_tail` must be deallocated by the caller.
  - `b = a` copies all nodes. Use `call b%extend(a)` to move them without copying.
  - Do not return a list from a function, since nodes of the function result can not be deallocated. Use an argument of a subroutine instead.
  - If a node has a list as its component, the following operations do not copy the elements of the inner list, and both nodes share them: `append`, `insert`, `b = a`, and `get_nodeclass` and `get_current_nodeclass` with an allocatable variable. Append the node while its inner list is empty, get a pointer to it by `get_nodeclass`, and then add elements to the inner list. Do not copy a list which has such nodes.
  - gfortran 15.2 can not compile an assignment of nodes in `where` and `forall`. Use `merge`, `do` or `do concurrent` instead.
- `m_unlimited_polymorphic_linkedlist.f90`
  - Elements are deallocated automatically.
  - Do not call `delall`, or `init` and `head` of an operator, in the finalizer of an element. They can be recursive calls, like an assignment.
  - The function given to `sort` must decide the order of any two elements, since not all pairs are compared. If a list has data of several types, decide also the order between the types, for example numbers before strings. If the function returns `.false.` for such pairs, the numbers may not be sorted, either. The function must not append elements to the list or delete them. If it does, an error is shown and the list is not sorted.
  - The procedure given to `apply` must not append elements to the list or delete them. If it does, an error is shown and the rest of the elements are not processed. With `parallel=.true.`, the program may crash instead.
  - With `parallel=.true.`, the procedure given to `apply` is called by several threads at the same time, and the order of the elements is not fixed. Change only `obj` and local variables in it, or use `critical` or `atomic` of OpenMP. A local variable with the `save` attribute or an initial value (`integer :: i = 0`) is shared by all threads.
  - If a type has a `list_type` component or extends `list_type`, do not assign it (`b = a`) while the list of `b` has elements. With gfortran 15.2, the elements of `b` are deallocated twice. Call `delall` for the list of `b` first (`call b%list%delall()`), or assign each component (`b%list = a%list`). For an extended type, assign the parent (`b%list_type = a%list_type`) and the other components.
  - With gfortran 15.2, do not use an array of lists in functions such as `cshift`, `reshape`, `pack` and `spread`, and do not put variables of a type which has a list as its component in an array constructor (`[x, y]`). The elements of the original lists are deallocated. Use `do`, or a vector subscript such as `b = a([2,1])`.
  - With gfortran 15.2, do not return a type which has a list as its component, or an allocatable array of lists, from a function. The elements are deallocated twice. Use an argument of a subroutine instead. A function can return a single `list_type`, but assign the result to a variable first (`b = f()`). If the function is called in an expression or an array constructor (such as `[f(), f()]`), the elements of the result are not deallocated.
  - `listarray` returns copies of the elements. Use `listarray_ptr` to change or delete the elements in the list.
  - If elements are lists or empty strings, do not assign the result of `listarray` to another variable (`array2 = array1`). Inner lists would be deallocated twice, and the program crashes at an empty string with gfortran 15.2. Call `listarray` again instead.
  - Call `init` of `node_operator_type` again after its list is deallocated, even if the list is allocated again.
  - `list_type` can be an element of another list, but `list_t` of `m_linkedlist` and a user defined type which has a list as its component can not.
