# flinkedlist

> **If your program was written for version 1**, it can not be compiled with version 2, since the old names such as `list_type`, `m_linkedlist` and `append` were removed.
>
> - To use your program as it is, specify `tag = "v1.1.0"` in your `fpm.toml`.
> - To use version 2, see [Changes in version 2](#changes-in-version-2).
>
> In both cases, run `fpm clean --skip` once after you change the version.

## flinkedlist, Fortran Linked List modules

- flinkedlist is a pure Fortran library providing simple linked lists.
- flinkedlist has two different types of linked lists. Both are in the module `flinkedlist`, and you can choose one of them.
    - `any_list_t`
        - the elements are `class(*)`, so that data of any type can be added.
    - `node_list_t`
        - the elements are `class(node_t)`, so that you must define your own types which extend `node_t`.

```fortran
use flinkedlist, only: any_list_t, any_iterator_t ! list of any data, and its operator
use flinkedlist, only: node_list_t, node_t        ! list of your types which extend `node_t`
```

## List or array
A list is not a faster array. If all elements have the same type, and you mostly add them to the end and read them, use an allocatable array. Double its size when it is full, since `a = [a, x]` copies all elements every time.

| Nanoseconds per element | integer array | `any_list_t` | `node_list_t` |
|---|---|---|---|
| add 1,000,000 integers to the end | 1 | 36 | 44 |
| read all of them in order | 0.4 | 9 | 5 |

A list is useful in the following cases.

- You want to keep data of different types together.
- You add or delete elements at a place which you already point to, while you visit the elements. The other elements are not moved, and pointers to them are still available. It is much faster if the elements are large: to insert an element of 8,000 bytes in the middle of 20,000 elements took 0.004 ms with `any_list_t`, and 7.6 ms with an array.

An index of a list is slow, since the links are followed. It took about 0.02 ms to get an element of a list of 20,000 elements by a random index, and an array needs only some nanoseconds.

(gfortran 15.2 with `-O2`, Ryzen 5 2600)

## Which list to use
The two lists differ in where the links to the neighboring elements are stored.

- `any_list_t` is a non-intrusive list. The links are in an internal node which points to your data, like `GList` of GLib. Your data types need no change, unless they deallocate their own pointer components (see [NOTES](#notes)).
- `node_list_t` is an intrusive list. The links are in your own type, since it extends `node_t`. This is similar to `struct list_head` of the Linux kernel, but the list has copies of the nodes you add.

Both lists can hold elements of different types in one list.

| | `any_list_t` | `node_list_t` |
|---|---|---|
| Use it when | you want to store built-in types or existing types as they are | you design the types of the elements, and they share type-bound procedures |
| Preparation | nothing | define types which extend `node_t` |
| Use of a value | `select type` for each type | `select type` for each type, or only for your base type to call its type-bound procedures |
| Position in a list | an index, or an operator (`any_iterator_t`). Any number of operators can be used at the same time | an index, or the current node, which is one for each list |
| Only in this list | show all elements, convert to an array | |
| Deallocation | automatic | call `clear` |

For example, `node_list_t` is suitable for a queue, a stack, or a list of shapes which have their own `area` function.

Both lists have the same names for the same operations. They are also the same as those of `std::list` of C++, if it has the operation.

| Operation | Function or subroutine | `any_list_t` | `node_list_t` |
|---|---|---|---|
| number of elements | function | `list%size()` | `list%size()` |
| add an element to the tail or the head | subroutine | `list%push_back(x)`, `list%push_front(x)` | `list%push_back(x)`, `list%push_front(x)` |
| take out the last or the first element | subroutine | `list%pop_back(ptr)`, `list%pop_front(ptr)` | `list%pop_back(ptr)`, `list%pop_front(ptr)` |
| add an element before a position | subroutine | `list%insert(index, x)`, `list%insert(node, x)` | `list%insert(index, x)`, `list%insert(x)` |
| add an element after a position | subroutine | `list%insert_after(index, x)`, `list%insert_after(node, x)` | `list%insert_after(index, x)`, `list%insert_after(x)` |
| delete an element | subroutine | `list%erase(index)`, `list%erase(node)` | `list%erase(index)`, `list%erase_current()` |
| delete all elements which match a condition | subroutine | `list%remove_if(is_unnecessary)` | `list%remove_if(is_unnecessary)` |
| delete all elements | subroutine | `list%clear()` | `list%clear()` |
| copy all elements | assignment | `b = a` | `b = a` |
| move all elements of `b` to the tail of `a` | subroutine | `a%splice(b)` | `a%splice(b)` |
| sort | subroutine | `list%sort(comp=is_less)` | `list%sort(comp=is_less)` |
| call a procedure for all elements | subroutine | `list%apply(proc)` | `list%apply(proc)` |
| move the operator, or the current node | subroutine | `node%head()`, `node%tail()`, `node%next()`, `node%prev()` | `list%head()`, `list%tail()`, `list%next()`, `list%prev()` |
| get a pointer to an element | subroutine | `list%get_ptr(index, ptr)`, `node%get_ptr(ptr)` | `list%get_ptr(index, ptr)`, `list%get_ptr(ptr)` |
| get a copy of an element | subroutine | `list%get_alloc(index, x)`, `node%get_alloc(x)` | `list%get_alloc(index, x)`, `list%get_alloc(x)` |

- `node` is an operator. After `erase(node)`, it points to the next element, or to nothing if the tail was deleted.
- `index` is 1 for the head, and `list%size()` for the tail. If it is out of range, a message is shown and the list is not changed.
- `insert(x)`, `insert_after(x)`, `erase_current()`, `get_ptr(ptr)` and `get_alloc(x)` of `node_list_t` use the current node. If there is no current node, the first three show a message and do not change the list. After `erase_current()`, the next node is the current node, or there is no current node if the tail was deleted.
- `list%erase()` can not be compiled. Use `clear` to delete all elements.

An index is useful to use one element, but not to visit all elements of a long list, since the links are followed from the nearer end every time. Use `next` or `prev` for that.

The following arguments are outputs.

| Output | Declaration for `any_list_t` | Declaration for `node_list_t` | If there is no element |
|---|---|---|---|
| `ptr` of `pop_back`, `pop_front` and `get_ptr` | `class(*),pointer :: ptr` | `class(node_t),pointer :: ptr` | null |
| `x` of `get_alloc` | `class(*),allocatable :: x` | `class(node_t),allocatable :: x` | not allocated |
| `n_removed` of `remove_if` (optional) | `integer :: n_removed` | `integer :: n_removed` | 0 |

- An element taken by `pop_back` or `pop_front` does not belong to the list any more. Call `deallocate(ptr)` after you use it. Do not deallocate `ptr` of `get_ptr`, since it points to the element in the list.
- `splice` also changes its argument. `b` of `a%splice(b)` becomes empty.

`next` at the tail is different. An operator stays at the tail, but `node_list_t` has no current node after that. `prev` at the head differs in the same way. A loop such as `do i=1,list%size()` works with both lists.

## Build
This repository is built using [fpm](https://fpm.fortran-lang.org/).
You can also use this library by compiling `f90` code with your main program source code, since it is no dependency other than fortran code. Compile the files in `src`, with `flinkedlist.f90` as the last one.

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
flinkedlist = {git = "https://github.com/sakamoti/flinkedlist.git", tag = "v2.0.0"}
```
Without `tag`, the newest code of the `main` branch is used. If your program uses the [names of version 1](#changes-in-version-2), specify `tag = "v1.1.0"`.

## DOCUMENT (API)
(Not yet fully prepared)
The documentation of the `main` branch is available at <https://sakamoti.github.io/flinkedlist/>.

You can also generate it on your computer. If you don't have documentation tool, you should first install
[`ford`](https://forddocs.readthedocs.io/en/latest/index.html).
```bash
pip install ford
```
Then, auto generated documentation is available.
```bash
ford flinkedlist-doc-ford-settings.md
```

## USAGE
`any_list_t` can hold data of any type.
```fortran
program example_polymorphic
  use flinkedlist
  implicit none
  type(any_list_t),target :: list
  type(any_iterator_t) :: node
  class(*),pointer :: ptr
  integer :: i
  call list%push_back(3)    ! data is added to the tail
  call list%push_back("text")
  call list%push_back(1.5)
  call node%init(list)      ! `node` points to the head
  do i=1,list%size()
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

`node_list_t` holds data of the types which extend `node_t`.
```fortran
module my_node
  use flinkedlist
  implicit none
  type,extends(node_t) :: point_t
    real :: x = 0.0
    real :: y = 0.0
  end type
end module

program example_linkedlist
  use flinkedlist
  use my_node
  implicit none
  type(node_list_t) :: list
  class(node_t),pointer :: node
  call list%push_back(point_t(x=1.0, y=2.0)) ! a node is added to the tail
  call list%push_back(point_t(x=3.0, y=4.0))
  call list%head()
  do while(.not.list%is_current_node_null())
    call list%get_ptr(node)
    select type(node)
    type is(point_t)
      print *,node%x,node%y
    end select
    call list%next()
  end do
  call list%clear()                          ! nodes are not deallocated automatically
end program
```

### Sort
`sort` needs your function, which returns `.true.` if `one` must be before `two`. This is the same as `std::list` of C++. The order of equal elements is kept.
```fortran
module my_order
  implicit none
contains
  function is_less(one, two, passdata)
    class(*),intent(in) :: one, two
    class(*),intent(in),optional :: passdata ! data given to `passdata` of `sort`
    logical :: is_less
    is_less = .false.
    select type(one)
    type is(integer)
      select type(two)
      type is(integer)
        is_less = one < two
      end select
    end select
  end function
end module

program example_sort
  use flinkedlist
  use my_order
  implicit none
  type(any_list_t) :: list
  call list%push_back(3)
  call list%push_back(1)
  call list%push_back(2)
  call list%sort(comp=is_less) ! `comp=` is necessary
  call list%showall()          ! 1, 2, 3
end program
```
With `node_list_t`, `one` and `two` are `class(node_t)`.

### Delete elements by a condition
`remove_if` needs your function, which returns `.true.` for an element to delete.
```fortran
module my_condition
  implicit none
contains
  function is_smaller(obj, passdata)
    class(*),intent(in) :: obj
    class(*),intent(in),optional :: passdata ! data given to `passdata` of `remove_if`
    logical :: is_smaller
    is_smaller = .false.
    select type(obj)
    type is(integer)
      select type(passdata)
      type is(integer)
        is_smaller = obj < passdata
      end select
    end select
  end function
end module

program example_remove_if
  use flinkedlist
  use my_condition
  implicit none
  type(any_list_t) :: list
  integer :: i
  do i=1,5
    call list%push_back(i)
  end do
  call list%remove_if(is_smaller, passdata=4)
  call list%showall() ! 4, 5
end program
```
With `node_list_t`, `obj` is `class(node_t)`.

The number of deleted elements can be obtained by `call list%remove_if(is_smaller, passdata=4, n_removed=n)`. Use the keyword `n_removed=`, since the second argument is `passdata`, which accepts a variable of any type.

### Apply a procedure to all elements
`apply` calls your procedure for each element. With `parallel=.true.`, the elements are processed in parallel by OpenMP.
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
  use flinkedlist
  use my_procedure
  implicit none
  type(any_list_t) :: list
  type(any_iterator_t) :: node
  type(vector_t) :: vector
  class(*),pointer :: ptr
  integer :: i
  do i=1,100
    vector%x = [real(i), real(i)]
    call list%push_back(vector)
  end do
  call list%apply(calc_norm, parallel=.true.)
  call node%init(list)
  call node%tail()
  call node%get_ptr(ptr)
  select type(ptr)
  type is(vector_t)
    print *,"norm of the last vector:",ptr%norm
  end select
end program
```
With `node_list_t`, `obj` is `class(node_t)`.

Compile your program and this library with OpenMP. Otherwise `parallel` has no effect, and the elements are processed one by one.
```bash
fpm run --profile release --flag "-fopenmp"
```
The number of threads can be set by the environment variable `OMP_NUM_THREADS`. This is useful if each element needs much calculation. It is not for very light work such as an addition, since following the links takes most of the time.

### Tree
A type which extends `any_list_t` can be a node of a tree. Its children are the elements of the list. `push_back` adds a branch together with all its children, and an assignment copies the whole tree.
```fortran
module my_tree
  use flinkedlist
  implicit none
  type,extends(any_list_t) :: tree_t
    character(len=:),allocatable :: name
  end type
contains
  recursive subroutine show_tree(tree, depth)
    type(tree_t),intent(in),target :: tree
    integer,intent(in) :: depth
    type(any_iterator_t) :: node
    class(*),pointer :: ptr
    integer :: i
    print '(a)',repeat("  ",depth)//tree%name
    call node%init(tree)
    do i=1,tree%size()
      call node%get_ptr(ptr)
      select type(ptr)
      type is(tree_t)
        call show_tree(ptr, depth+1)
      end select
      call node%next()
    end do
  end subroutine
end module

program example_tree
  use my_tree
  implicit none
  type(tree_t) :: root, branch, copied
  root%name = "root"
  branch%name = "branch"
  call branch%push_back(tree_t(name="leaf 1"))
  call branch%push_back(tree_t(name="leaf 2"))
  call root%push_back(branch) ! the leaves are also copied
  call root%push_back(tree_t(name="leaf 3"))
  copied = root               ! the whole tree is copied
  call root%clear()           ! `copied` does not change
  call show_tree(copied, 0)
end program
```
The output is as follows.
```
root
  branch
    leaf 1
    leaf 2
  leaf 3
```
If the variable on the left side of an assignment already has children, call `clear` for it first (see [NOTES](#notes)).

With `node_list_t`, `push_back` does not copy the children. Use `splice` to move them, as in the documentation of [`node_list_t`](https://sakamoti.github.io/flinkedlist/type/node_list_t.html).

### More examples
Please check these codes for more examples.
- Usage of `any_list_t`
    - `example/example_any_list.f90`
    - `example/example_tree.f90`: a tree
- Usage of `node_list_t`
    - `example/example_node_list.f90`
    - `example/node_definition.f90`

## NOTES
<!-- Indent inner items by 4 spaces in this file. ford shows this file, and it ignores 2 spaces. -->

- Both lists
    - `b = a` copies all elements. If `b` is allocatable, allocate it with the shape of `a` before the assignment.
    - Do not assign overlapping parts of an array of lists, such as `a = a(2:1:-1)`. Copy them to another array first. `a = a(1)` is available. An assignment of a list to itself does nothing.
    - If a list is an allocatable component of a derived type, an assignment of the derived type does not copy the elements with gfortran 15.2. Both variables share them, and they are deallocated twice. Allocate the component and assign it directly (`b%list = a%list`). An assignment to a `class(node_list_t),allocatable` variable has the same problem.
    - The elements are also shared, and deallocated twice, if a list is copied in one of the following ways. Declare the copy as `type(node_list_t)` or `type(any_list_t)`, and use `b = a`.
        - an assignment to a `class(*),allocatable` variable
        - `allocate(b, source=a)`
        - a structure constructor of a type which has a list as its component (`your_type(list=a)`)
        - a dummy argument which has the `value` attribute. Use `intent(in)`, and `b = a` in the procedure if you need a copy.
        - a `firstprivate` clause of OpenMP (see below)
    - Do not assign a list in the finalizer of an element. It can be a recursive call of the assignment.
    - A type whose finalizer deallocates its pointer component can not be an element. The elements are copied by `allocate(..., source=)`, which does not call the assignment defined for the type, so that the pointer is deallocated twice. Use an allocatable component instead.
    - If a type has a component of its own type (such as a tree), declare it as `class(your_type),allocatable`. With gfortran 15.2, the inner values of `type(your_type),allocatable` are not copied but shared, and deallocated twice. (If the component is an array, gfortran 15.2 does not deallocate the inner values of a local variable of the type, even without this library.)
    - With gfortran 15.2, the program crashes if an element has an empty string in a `class(*),allocatable` component. Use a `character(:),allocatable` component for strings. An empty string itself can be an element.
    - With gfortran 15.2, do not give the result of a function directly to `push_back` and other procedures which add an element, if the result is `class(...),allocatable`. The result is not deallocated. Declare it as `type(your_type)`, or assign it to a variable first (`x = f()`).
    - Do not use a list in a `private` or `firstprivate` clause of OpenMP. With gfortran 15.2, a `private` list is not initialized, so that the program may crash, and a `firstprivate` list shares the elements with the original list. Declare a list for each thread in a `block` inside the parallel region, or in a procedure which is called there.
    - Elements taken by `pop_front` or `pop_back` must be deallocated by the caller (`deallocate(ptr)`).
    - `b = a` copies all elements. If `a` is not used any more, use `call b%clear()` and `call b%splice(a)` to move them without copying.
    - The function given to `sort` must decide the order of any two elements, since not all pairs are compared. If a list has data of several types, decide also the order between the types, for example numbers before strings. If the function returns `.false.` for such pairs, the numbers may not be sorted, either. The function must not add elements to the list or delete them. If it does, an error is shown and the list is not sorted.
    - The function given to `remove_if` must not add elements to the list, delete them or sort the list. If it does, an error is shown and `remove_if` deletes no element.
    - The procedure given to `apply` must not add elements to the list or delete them. If it does, an error is shown and the rest of the elements are not processed. With `parallel=.true.`, the program may crash instead.
    - With `parallel=.true.`, the procedure given to `apply` is called by several threads at the same time, and the order of the elements is not fixed. Change only the element (`obj`) and local variables in it, or use `critical` or `atomic` of OpenMP. A local variable with the `save` attribute or an initial value (`integer :: i = 0`) is shared by all threads.
- `node_list_t`
    - Nodes are not deallocated automatically. Call `clear` before a list goes out of scope.
    - Do not pass a list which has nodes to an `intent(out)` argument, since the nodes can not be deallocated any more. Use `intent(inout)` and call `clear` first.
    - Do not pass a node in a list to an `intent(out)` argument, since the list is cut there. Use `intent(inout)`, or make the new value in another variable and assign it to the node (`node = new_value`).
    - Do not return a list from a function, since nodes of the function result can not be deallocated. Use an argument of a subroutine instead.
    - If a node has a list as its component, the following operations do not copy the elements of the inner list, and both nodes share them: `push_back`, `push_front`, `insert`, `b = a` and `get_alloc`. Add the node while its inner list is empty, get a pointer to it by `get_ptr`, and then add elements to the inner list. Do not copy a list which has such nodes.
    - gfortran 15.2 can not compile an assignment of nodes in `where` and `forall`. Use `merge`, `do` or `do concurrent` instead.
- `any_list_t`
    - Elements are deallocated automatically.
    - Do not call `clear`, or `init` and `head` of an operator, in the finalizer of an element. They can be recursive calls, like an assignment.
    - If a type has a `any_list_t` component or extends `any_list_t`, do not assign it (`b = a`) while the list of `b` has elements. With gfortran 15.2, the elements of `b` are deallocated twice. Call `clear` for the list of `b` first (`call b%list%clear()`), or assign each component (`b%list = a%list`). For an extended type, assign the parent (`b%any_list_t = a%any_list_t`) and the other components.
    - With gfortran 15.2, do not use an array of lists in functions such as `cshift`, `reshape`, `pack` and `spread`, and do not put variables of a type which has a list as its component in an array constructor (`[x, y]`). The elements of the original lists are deallocated. Use `do`, or a vector subscript such as `b = a([2,1])`.
    - With gfortran 15.2, do not return a type which has a list as its component, or an allocatable array of lists, from a function. The elements are deallocated twice. Use an argument of a subroutine instead. A function can return a single `any_list_t`, but assign the result to a variable first (`b = f()`). If the function is called in an expression or an array constructor (such as `[f(), f()]`), the elements of the result are not deallocated.
    - `listarray` returns copies of the elements. Use `listarray_ptr` to change or delete the elements in the list.
    - If elements are lists or empty strings, do not assign the result of `listarray` to another variable (`array2 = array1`). Inner lists would be deallocated twice, and the program crashes at an empty string with gfortran 15.2. Call `listarray` again instead.
    - Call `init` of `any_iterator_t` again after its list is deallocated, even if the list is allocated again.
    - `any_list_t` and a type which extends it can be an element of another list, but `node_list_t` and a user defined type which has a list as its component can not.

## Changes in version 2
The old names of version 1 were removed. The operations are the same. A program which uses an old name can not be compiled, so that no old name is left unnoticed.

Version 1.1 has both the old names and the new names. If your program is large, use `tag = "v1.1.0"` first, and change the names little by little.

Delete the old build before you build your program with version 2 for the first time. The source files were renamed, and fpm 0.8.0 leaves the old object files in the `build` folder, so that a program built over version 1.1 can crash.

```bash
fpm clean --skip
```

### Modules and types
| Module `m_unlimited_polymorphic_linkedlist` | Module `flinkedlist` |
|---|---|
| `list_type` | `any_list_t` |
| `node_operator_type` | `any_iterator_t` |
| `list_comp_func`, `list_pred_func`, `list_apply_proc` | `any_comp_func`, `any_pred_func`, `any_apply_proc` |
| `list_sort_func` | `any_comp_func`, which has the opposite meaning (see below) |
| `obj_show`, `obj_show_proc` | `any_show`, `any_show_proc` |

| Module `m_linkedlist` | Module `flinkedlist` |
|---|---|
| `list_t` | `node_list_t` |
| `node_t`, `node_comp_func`, `node_pred_func`, `node_apply_proc` | the same names |

If your type extends a list, the name of its parent component also changes, such as `x%list_type` to `x%any_list_t`.

### Procedures
| `any_list_t` | New name |
|---|---|
| `list%append(x)` | `list%push_front(x)` |
| `list%append(x, addloc=node)` | `list%insert_after(node, x)` |
| `list%count()` | `list%size()` |
| `list%delete(node)` | `list%erase(node)` |
| `list%delall()` | `list%clear()` |
| `list%sort(func)`, `list%sort(func, data)` | `list%sort(comp=is_less)`, `list%sort(comp=is_less, passdata=data)` |

| `node_list_t` | New name |
|---|---|
| `list%append(x)` | `list%push_back(x)` |
| `list%entries()` (64-bit integer) | `list%size()` (default integer) |
| `list%remove(index)` | `list%erase(index)` |
| `list%pop_head(ptr)`, `list%pop_tail(ptr)` | `list%pop_front(ptr)`, `list%pop_back(ptr)` |
| `list%extend(other)` | `list%splice(other)` |
| `list%set_current_node_to_head()`, `list%set_current_node_to_tail()` | `list%head()`, `list%tail()` |
| `list%before()` | `list%prev()` |
| `list%get_current_nodeclass(x)` | `list%get_ptr(x)` for a pointer, `list%get_alloc(x)` for an allocatable variable |
| `list%get_nodeclass(index, x)` | `list%get_ptr(index, x)` for a pointer, `list%get_alloc(index, x)` for an allocatable variable |

- The source files have the names of the modules. If you compile them without fpm, use `src/flinkedlist__any.f90`, `src/flinkedlist__node.f90` and `src/flinkedlist.f90`, in this order.
- `append` added an element to the head of `any_list_t`, but to the tail of `node_list_t`.
- `func` and `comp` of `sort` have the opposite meanings. `func(one, two)` was `.true.` if the two elements must be swapped, and `comp(one, two)` is `.true.` if they are in the correct order. Exchange `one` and `two` in your function (such as `one > two` to `one < two`), and give it with `comp=`.
- `showall` shows each element with its index, which is 1 for the head. In version 1.0, the numbers were in the opposite order.
- If your type extends a list, its own components and procedures can not have the new names, such as `size`.
