module tree_definition
  !! a tree whose nodes are lists
  use m_unlimited_polymorphic_linkedlist
  implicit none
  private
  public add
  public show_tree

  type,public,extends(list_type) :: tree_t
    !! node of a tree
    !!
    !! The children are the elements of the list, so that `push_back`, `erase`, `size` etc. are for the children.
    !! Extend `list_type` as in this type. A type which has a list as its component can not be an element of a list.
    character(len=:),allocatable :: name
  end type

  contains
    subroutine add(parent,child)
      !! add `child` to `parent`, and show what is added
      type(tree_t),intent(inout) :: parent
      type(tree_t),intent(in) :: child
      print '(3x,a,i0,a)','push_back "'//child%name//'" (children: ',child%size(),') to "'//parent%name//'"'
      call parent%push_back(child) ! all children of `child` are also copied
    end subroutine

    recursive subroutine show_tree(tree,indent)
      !! show the names of all nodes
      type(tree_t),intent(in),target :: tree
      character(len=*),intent(in),optional :: indent !! characters before the names of the children
      type(node_operator_type) :: pos
      class(*),pointer :: child
      character(len=:),allocatable :: head
      integer :: i
      if(present(indent))then
        head=indent
      else
        head="   "
        print '(a)',head//tree%name ! the root
      endif
      call pos%init(tree)
      do i=1,tree%size()
        call pos%get_ptr(child)
        select type(child)
        type is(tree_t)
          if(i<tree%size())then
            print '(a)',head//"|-- "//child%name
            call show_tree(child,head//"|   ")
          else
            print '(a)',head//"`-- "//child%name
            call show_tree(child,head//"    ")
          endif
        end select
        call pos%next()
      end do
    end subroutine
end module

program example_tree
  use tree_definition
  implicit none
  type(tree_t),target :: project
  type(tree_t) :: src,docs,copied
  class(*),pointer :: ptr

  print '(a)',"!===   input: make branches, and add them to the root"
  project%name="project"
  src%name="src"
  docs%name="docs"
  call add(src,tree_t(name="main.f90"))
  call add(src,tree_t(name="list.f90"))
  call add(docs,tree_t(name="manual.md"))
  call add(project,src)
  call add(project,docs)
  call add(project,tree_t(name="README.md"))
  print '(a)',"!===   output"
  call show_tree(project)

  print '(a)',"!===   input: add a node to a branch which is already in the tree"
  call project%get_ptr(1,ptr) ! pointer to the first child, which is a copy of `src`
  select type(ptr)
  type is(tree_t)
    call add(ptr,tree_t(name="sort.f90"))
  end select
  print '(a)',"!===   output"
  call show_tree(project)

  print '(a)',"!===   input: copy the whole tree, and delete the first branch of the copy"
  copied=project ! call `copied%clear()` before this, if `copied` already has children
  copied%name="copy of project"
  print '(3x,a)','erase the child 1 of "'//copied%name//'"'
  call copied%erase(1)
  print '(a)',"!===   output"
  call show_tree(copied)
  call show_tree(project)
end program
