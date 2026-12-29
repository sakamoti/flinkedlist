# flinkedlist

## flinkedlist, Fortran Linked List modules

- flinkedlist is a pure Fortran library providing an  simple linked list.
- flinkedlist has two defferent type linked list. You can choose one of them.
  - `m_unlimited_polymorphic_linked_list.f90`
    - this module define the linked list with node `class(*)`.
  - `m_linked_list.f90`
    - this module define the linked list with node `type,abstract :: node_t`.
    - user must define your own extends type of `node_t`.

## Which module to use
The two modules differ in where the links to the neighboring elements are stored.

- `m_unlimited_polymorphic_linkedlist` is a non-intrusive list. The links are in an internal node which points to your data, like `GList` of GLib. Your data types need no change.
- `m_linkedlist` is an intrusive list. The links are in your own type, since it extends `node_t`. This is similar to `struct list_head` of the Linux kernel, but the list has copies of the nodes you append.

Both modules can hold elements of different types in one list.

| | `m_unlimited_polymorphic_linkedlist` | `m_linkedlist` |
|---|---|---|
| Use it when | you want to store built-in types or existing types as they are | you design the types of the elements, and they share type-bound procedures |
| Preparation | nothing | define types which extend `node_t` |
| Use of a value | `select type` for each type | `select type` for each type, or only for your base type to call its type-bound procedures |
| Useful operations | sort, show all elements, convert to an array | pop from both ends, insert and remove by index, join two lists |
| Iteration | any number of positions at the same time | one position for each list |
| Deallocation | automatic | call `clear` |

For example, `m_linkedlist` is suitable for a queue, a stack, or a list of shapes which have their own `area` function.

## Build
This repository is built using [fpm](https://fpm.fortran-lang.org/en/index.html).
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
```

To use `flinkedlist` within your fpm project, add the following to your `fpm.toml` file:
```bash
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
Please check these codes.
- Usage of `m_unlimited_polymorphic_linkedlist.f90`
  - `test/test_m_unlimited_polymorphic_linkedlist.f90`
- Usage of `m_linkedlist.f90`
  - `test/test_m_linkedlist.f90`
  - `test/m_linkedlist_node_definition.f90`

## NOTES
- Both modules
  - `b = a` copies all elements. If `b` is allocatable, allocate it with the shape of `a` before the assignment.
  - Do not assign overlapping parts of an array of lists, such as `a = a(2:1:-1)`. Copy them to another array first.
  - If a list is an allocatable component of a derived type, an assignment of the derived type does not copy the elements with gfortran 15.2. Both variables share them, and they are deallocated twice. Allocate the component and assign it directly (`b%list = a%list`). An assignment to a `class(list_t),allocatable` variable has the same problem.
- `m_linkedlist.f90`
  - Nodes are not deallocated automatically. Call `clear` before a list goes out of scope.
  - Nodes taken by `pop_head` or `pop_tail` must be deallocated by the caller.
  - `b = a` copies all nodes. Use `call b%extend(a)` to move them without copying.
  - Do not return a list from a function, since nodes of the function result can not be deallocated. Use an argument of a subroutine instead.
  - If a node has a list as its component, `append` and `b = a` do not copy the elements of the inner list, and both nodes share them. Append the node while its inner list is empty, get the pointer to it by `get_nodeclass`, and then add elements to the inner list. Do not copy a list which has such nodes.
  - gfortran 15.2 can not compile an assignment of nodes in `where` and `forall`. Use `merge`, `do` or `do concurrent` instead.
- `m_unlimited_polymorphic_linkedlist.f90`
  - Elements are deallocated automatically.
  - `listarray` returns copies of the elements. Use `listarray_ptr` to change or delete the elements in the list.
  - If elements are lists, do not assign the result of `listarray` to another variable (`array2 = array1`). Call `listarray` again instead.
  - Call `init` of `node_operator_type` again after its list is deallocated, even if the list is allocated again.
  - `list_type` can be an element of another list, but `list_t` of `m_linkedlist` and a user defined type which has a list as its component can not.
