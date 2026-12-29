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
  integer,parameter :: not_positioned = 0  ! 空のリストで初期化された
  integer,parameter :: past_the_end = 1    ! 末尾の要素を削除した
  integer,parameter :: element_removed = 2 ! 指示先の要素が別の操作で削除された
  !-- quadruple precision. real64 is used as a dummy if real128 is not supported
  integer,parameter :: quad = merge(real128,real64,real128>0)
  !-- UCS-4 character. the default kind is used as a dummy if it is not supported
  integer,parameter :: ucs4 = merge(selected_char_kind("ISO_10646"),kind("a"),selected_char_kind("ISO_10646")>0)
  !-- the newest number given by `new_serial`
  integer(int64),save :: last_serial = 0

  ! 注意:非公開の成分や手続きの名前も、継承した型の名前と衝突する。
  ! 利用者の型に成分や手続きを足すときは、`list_version_`のように、まず使われない名前にする。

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
    !* リスト要素オブジェクト(外部からの操作機能付き)
    ! 
    ! この型を利用する前にリスト要素を示すように初期化されている必要がある。
    ! initメソッドで初期化可能。
    ! 
    ! 指示先の要素が別の操作で削除された場合は、headかtailかinitを呼ぶまで何も指さない。
    ! ただし、リスト自体がなくなったことは検知できない。
    ! リストをdeallocateした後は、割り付け直した場合も、使う前にinitを呼ぶ。
    ! 
    ! `listarray`で作った、リストを要素に持つ配列は、別の変数に代入しない。
    ! 要素のリストが複製されずに共有され、二重に解放されるため。もう一度`listarray`を呼ぶ。
    ! (gfortran 15.2では、代入を定義すると`x=x`が解放済みのメモリを参照するため、対処できない)
    type(node)  ,pointer,private :: pos => null()  !!リスト要素へのポインタ
    class(list_type),pointer,private :: parent=>null() !!親オブジェクトへのポインタ
    class(*),allocatable,private :: op_copied_ !!listarrayで作られた要素の複製(リストには属さない)
    integer(int64),private :: op_pos_id_=0       !!指示先の要素の番号
    integer(int64),private :: op_list_version_=0 !!指示先を確認した時点での、親リストの`list_version_`
    integer,private :: op_null_reason_=not_positioned !!posが何も指さない理由
    contains
      procedure,non_overridable,public :: init    => node_operator_type_init !! initialization
      procedure,non_overridable,public :: head    => node_operator_type_head !! 指示先をリスト先頭に戻す
      procedure,non_overridable,public :: tail    => node_operator_type_tail !! 指示先をリスト最後尾に
      procedure,non_overridable,public :: next    => node_operator_type_next !! 指示先を一つ次に移す
      procedure,non_overridable,public :: prev    => node_operator_type_previous !!指示先を一つ前に移す
      procedure,non_overridable,public :: show => node_show !! show node value
      procedure,non_overridable,public :: get_ptr  => node_operator_type_getobj_ptr   !!指示先の要素へのポインタを得る
      procedure,non_overridable,public :: get_alloc  => node_operator_type_getobj_alloc   !!指示先の要素への実体を得る
  end type

  type,public :: list_type
    !! doubly linked list object
    !!
    !! @note
    !! `list_type`は要素にできる(複製される)が、`list_type`を成分に持つ型は要素にできない。
    !! 成分のリストは複製されずに共有され、二重に解放されるため。
    type(node),pointer,private :: head=>null() !! list head
    integer,private :: num=0         !! number of elements in the list
    integer(int64),private :: list_version_=0 !! changed when elements are removed. 0 if no element was ever added
    contains
      final :: list_final !! destructor of list_type
      ! `recursive`と`elemental`の併用はFortran 2018からの機能なので、次元ごとに用意する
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
        !!リスト要素の複製の配列を作る(function)
      procedure,non_overridable,public :: listarray_ptr => list_elem_pointer_array_ptr
        !!リスト要素を指す配列を作る(function)
      procedure,non_overridable,nopass,public :: show => node_show
        !!指定された要素1つを表示(subroutine)
      procedure,non_overridable,private :: copy      => list_copy
        !!ユーザー定義代入操作の実体
      generic :: assignment(=) => copy
        !!ユーザー定義代入操作(リストのコピー)
  end type

  interface
    function list_sort_func(one,two,passdata)result(is_swap)
      !! リストをソートするための関数インターフェイス
      class(*),intent(in) :: one !!ソートで比較する要素1
      class(*),intent(in) :: two !!ソートで比較する要素2
      class(*),intent(in),optional :: passdata !!比較の為に使う追加データ
      logical :: is_swap !!oneとtwoを入れ替えるときTRUE
    end function
   !subroutine list_apply_proc(obj,passdata)
   !  !! apply関数で与える関数の型
   !  class(*),intent(inout),pointer :: obj !! 操作対象のオブジェクト(リスト要素)
   !  class(*),intent(in),optional :: passdata !!追加データが必要な時に使う
   !end subroutine
    subroutine obj_show_proc(obj,passdata,fid)
      !! obj_showルーチンでユーザー定義型を表示する関数
      class(*),intent(in) :: obj !! 操作対象のオブジェクト(リスト要素)
      class(*),intent(in),optional :: passdata !!追加データが必要な時に使う
      integer ,intent(in),optional :: fid !! ファイルid
    end subroutine
  end interface

  !------------------------------------------------------------
  contains
    function new_serial()result(n)
      !* プログラム全体で重複しない番号を返す
      !
      !  リストごとに0から数えると、intent(out)などで初期状態に戻ったリストで同じ番号が
      !  再び使われ、node_operator_typeが解放済みの要素を指していることを検知できない。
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
      !! node_operator_typeが指し示すリスト要素を初期化する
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
      !! node_operator_typeが指し示すリスト要素を最後尾にする
      class(node_operator_type),intent(inout) :: self
      type(node),pointer :: inode
      if(allocated(self%op_copied_))return ! 親リストは既にないかもしれない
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
      !! node_operator_typeが指し示す要素を一つ次に進める
      class(node_operator_type),intent(inout),target :: self
      if(allocated(self%op_copied_))return ! 親リストは既にないかもしれない
      call node_operator_type_update(self)
      if(.not.associated(self%pos))then
        call node_operator_type_restart(self)
      else if(associated(self%pos%nxt))then
        call node_operator_type_move(self,self%pos%nxt)
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_previous(self)
      !! node_operator_typeが指し示す要素を一つ前に進める
      class(node_operator_type),intent(inout),target :: self
      if(allocated(self%op_copied_))return ! 親リストは既にないかもしれない
      call node_operator_type_update(self)
      if(.not.associated(self%pos))then
        call node_operator_type_restart(self)
      else if(associated(self%pos%bef))then
        call node_operator_type_move(self,self%pos%bef)
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_restart(self)
      !* 何も指していないnode_operator_typeを、next/prevの呼び出しでリスト要素に戻す
      ! 
      !  - 空のリストで初期化された後:リスト先頭に移す。
      !  - 末尾の要素を削除した後:新しい末尾に移す。
      !  - 指示先が別の操作で削除された後:位置が分からないため、エラーを表示して何もしない。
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
      !! node_operator_typeの指示先を、親リストの要素`to`に移す
      class(node_operator_type),intent(inout) :: self
      type(node),pointer,intent(in) :: to
      type(node),pointer :: inode
      inode=>to ! `to` may be a component of `self%pos`
      self%pos=>inode
      self%op_pos_id_=inode%id
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_update(self)
      !* 親リストの要素が削除されていれば、指示先がまだ存在するかを確認する
      ! 
      !  存在しなければ、指示先をなしにする。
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
      !! node_operator_typeが指し示す要素を直に指すポインタを返す
      !!@note
      !! このルーチンは、リスト内部の要素そのものを指し示すポインタを返すため、
      !! ポインタ指示先を書き換えた場合はがダイレクトにリスト要素へ反映される。
      !! 指示先がなければ、`ptr`は何も指さない。
      class(node_operator_type),intent(in),target :: self !! 操作対象のnode_operator_type型
      class(*),pointer,intent(inout) :: ptr !! 無限多相性のオブジェクトを示すポインタ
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
      !!node_operator_typeが指し示す要素のコピーを返す
      !!@note
      !! このルーチンで返る`res`は、新たにメモリallocateされた結果である。
      !! したがって、この値を変更してもリスト要素には反映されない。
      !! 指示先がなければ、`res`は未割り当てになる。
      class(node_operator_type),intent(in),target :: self !!リスト内部の特定部位を指すオブジェクト
      class(*),allocatable,intent(inout) :: res !! 無限多相性のオブジェクト(ポインタ指示先のコピー)
      class(*),pointer :: ptr
      if(allocated(res))deallocate(res)
      call self%get_ptr(ptr)
      if(.not.associated(ptr))return
      call copy_to_allocatable(res,ptr)
    end subroutine
    !--------------------------------
    impure elemental subroutine node_operator_type_check_parent(elpt)
      !! node_operator_typeが親リストを持つかどうかチェックする。なければ異常終了する。
      class(node_operator_type),intent(in) :: elpt !! 操作対象のnode_operator_type型
      if(.not.associated(elpt%parent))then
        error stop "ERROR: node_operator_type is not initialized. call `init` first"
      endif
    end subroutine
    !--------------------------------
    impure elemental subroutine node_equal(left,right)
      !* イコールの演算子でリストの要素をコピーする
      ! 
      !  ただし、コピー元リストの前後ポインタは関連付けない
      class(node),intent(out) :: left  !! イコールの左側
      class(node),intent(in)  :: right !! イコールの右側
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
      !! nodeptr型が示すオブジェクトを表示
      class(node_operator_type),intent(inout),target :: mydata !! mydata node_operator_type型
      procedure(obj_show_proc),optional :: showproc !! obj_show_procインターフェースで示される引数を持つ関数
      class(*),intent(in),optional :: passdata !! 表示で使うオプションデータ
      integer ,intent(in),optional :: fid !! 装置id
      class(*),pointer :: ptr
      call mydata%get_ptr(ptr)
      if(.not.associated(ptr))return
      call obj_show(ptr,printobj=showproc,passdata=passdata,fid=fid)
    end subroutine
    !--------------------------------
    impure elemental subroutine list_delall(self)
      !* list_type型の全要素を削除する
      !
      !  要素の終了処理の中では、別のリストに対しても呼ばない(再帰呼び出しになるため)。
      !  リストは、解放されるときに自動で空になる。
      class(list_type),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_remove_all(self)
      !! 全要素を解放する。要素がリストの場合は、要素の終了処理から再び呼ばれる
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
      !! list_type型のデストラクタ
      type(list_type),intent(inout) :: self
      call list_remove_all(self)
    end subroutine
    !--------------------------------
    recursive subroutine list_final1(self)
      !! list_type型の1次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:)
      integer :: i
      do i=1,size(self)
        call list_remove_all(self(i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final2(self)
      !! list_type型の2次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:,:)
      integer :: i
      do i=1,size(self,2)
        call list_final1(self(:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final3(self)
      !! list_type型の3次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:,:,:)
      integer :: i
      do i=1,size(self,3)
        call list_final2(self(:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final4(self)
      !! list_type型の4次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:,:,:,:)
      integer :: i
      do i=1,size(self,4)
        call list_final3(self(:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final5(self)
      !! list_type型の5次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:,:,:,:,:)
      integer :: i
      do i=1,size(self,5)
        call list_final4(self(:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final6(self)
      !! list_type型の6次元配列のデストラクタ
      type(list_type),intent(inout) :: self(:,:,:,:,:,:)
      integer :: i
      do i=1,size(self,6)
        call list_final5(self(:,:,:,:,:,i))
      enddo
    end subroutine
    !--------------------------------
    recursive subroutine list_final7(self)
      !! list_type型の7次元配列のデストラクタ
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
      !! `original`の複製を作る。リストの場合は中身も複製する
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
      !! `original`の複製を作る。リストの場合は中身も複製する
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
      !* 長さ0の文字列であれば、その文字の種別を返す。それ以外は-1を返す
      !
      !  gfortran 15.2では、`class(*)`に入った長さ0の文字列を`allocate`の`source`や`mold`に
      !  指定すると異常終了するため、種別と長さを書いて割り付ける必要がある。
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
      !* `allocate(copied,source=original)`で複製した要素がリストなら、中身も複製する
      !
      !  sourceによる複製はポインタを写すだけなので、そのままでは2つのリストが同じ要素を共有する。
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
      !! 空のリスト`left`に、`right`の全要素の複製を同じ順番で入れる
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
      !! 番号が`id`の要素を探す。なければ何も指さないポインタを返す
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
   !  !! リストの全要素に関数`applyproc`を適用する
   !  !! @note 
   !  !! Rのapply関数と同様の動作を意図して作成した。
   !  class(list_type),intent(inout) :: self !! list_type型
   !  procedure(list_apply_proc) :: applyproc !!`list_apply_proc`インターフェースを持つユーザー定義ルーチン
   !  class(*),intent(in),optional :: passdata !! applyprocルーチンで追加データを利用する場合に使用
   !  logical,intent(in),optional :: parallel !! OpenMPで並列実行したいときに.TRUE.を指定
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
      !! リスト要素を全て表示する
      class(list_type),intent(in),target :: self !! list_type型
      procedure(obj_show_proc),optional :: showproc !! ユーザー定義型を表示するルーチン
      class(*),intent(in),optional :: passdata !! 表示に使う追加データ
      integer,intent(in),optional :: fid !! 装置id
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
      !* リストから要素を削除する
      !
      ! 引数に与えたポインタが示す先の要素をリストから削除する。
      ! 削除後は次の要素を指す。末尾を削除した場合は何も指さず、next/prevで新しい末尾に移る。
      class(list_type),intent(inout),target :: self !! list_type型
      class(node_operator_type),intent(inout) :: delnode !! リスト要素のポインタ
      type(node),pointer :: bef,nxt
      !ポインタ指示先の確認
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
      !! リスト要素数を返す関数
      class(list_type),intent(in) :: self !! list_type型
      integer :: n
      n=self%num
    end function
    !--------------------------------
    impure elemental subroutine list_copy(left,right)
      !! リストのコピー(メモリを新しくアロケート)
      class(list_type),intent(inout) :: left !! イコールの左
      type(list_type),intent(in) :: right !! イコールの右
        !! `class`にすると、list_typeを継承した型どうしの代入で、足した成分が写らない
      type(list_type) :: copied
      !leftとrightが同じリストの場合があるため、leftの要素を消す前にコピーする
      call list_copy_elements(copied,right)
      call list_remove_all(left)
      left%head=>copied%head
      left%num=copied%num
      left%list_version_=copied%list_version_
      copied%head=>null() !要素はleftに移ったので、copiedの終了処理で解放させない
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
      !one,twoの２つの順番を入れ替えるときにis_swapがTRUEとなる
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
      !! リスト要素を配列として扱うためのnode_operator_type型配列の生成ルーチン
      class(list_type),intent(in),target :: self
      type(node_operator_type),dimension(:),allocatable :: res !! node_operator_type配列(オリジナルのリスト要素のポインタ)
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
      !! リスト要素を配列として扱うためのnode_operator_type型配列の生成ルーチン
      class(list_type),intent(in),target :: self
      type(node_operator_type),dimension(:),allocatable :: res 
        !! node_operator_type配列(オリジナルのリスト要素のコピー)
      type(node),pointer :: i_ptr
      integer :: i
      allocate(res(self%num))
      i_ptr => self%head
      do i=1,self%num
        call res(i)%init(self)
        res(i)%pos => null() ! 複製はリストに属さない
        call copy_to_allocatable(res(i)%op_copied_,i_ptr%obj)
        i_ptr => i_ptr%nxt
      end do
    end function
    !--------------------------------
    recursive subroutine obj_show(obj,printobj,passdata,fid)
      !! 無限多相性オブジェクトを表示するルーチン
      class(*),intent(in)::obj !! 要素
      procedure(obj_show_proc),optional::printobj
        !! obj_show_procインターフェースを持つユーザー定義型を表示する場合の手続き
      class(*),intent(in),optional :: passdata !! printobjで使う追加データ
      integer ,intent(in),optional :: fid !! 装置id
      integer :: fileid
      logical :: is_shown
      !ファイルidの設定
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
      !* 実数か複素数であれば表示する
      !
      ! 4倍精度のない環境や、`-freal-4-real-8`などの既定の精度を変えるオプションでは、
      ! 複数の種別が同じ型になる。1つの`select type`に並べると分岐が重複してコンパイル
      ! できないため、種別ごとに分けている。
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
