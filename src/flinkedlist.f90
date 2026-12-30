module flinkedlist
  !! doubly linked lists. This is the module to `use`
  !!
  !! | | `any_list_t` | `node_list_t` |
  !! |---|---|---|
  !! | Elements | data of any type | data of your types which extend `node_t` |
  !! | Types | `any_list_t`, `any_iterator_t` | `node_list_t`, `node_t` |
  !! | Module with the details | `flinkedlist__any` | `flinkedlist__node` |
  !!
  !! If you need only one of them, choose the names, such as `use flinkedlist, only: any_list_t, any_iterator_t`.
  !! The names in the two modules are always different.
  use flinkedlist__any
  use flinkedlist__node
  implicit none
  public
end module
