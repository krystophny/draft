module fsignal
    use iso_fortran_env, only: int64
    implicit none
    private

    public :: signal_base, slot_base
    public :: signal0, signal1, signal2
    public :: slot0, slot1, slot2
    public :: connect, disconnect

    integer, parameter :: MAX_CONNECTIONS = 100

    type, abstract :: signal_base
        integer :: num_connections = 0
        logical :: connections_active(MAX_CONNECTIONS) = .false.
        integer :: connection_indices(MAX_CONNECTIONS) = 0
    contains
        procedure :: add_connection
        procedure :: remove_connection  
        procedure :: clear_connections
        procedure :: get_active_connections
    end type signal_base

    type, abstract :: slot_base
        integer :: slot_id = 0
    end type slot_base

    type, extends(signal_base) :: signal0
    contains
        procedure :: emit => emit_signal0
    end type signal0

    type, extends(signal_base) :: signal1
        class(*), allocatable :: last_arg1
    contains
        procedure :: emit => emit_signal1
    end type signal1

    type, extends(signal_base) :: signal2  
        class(*), allocatable :: last_arg1, last_arg2
    contains
        procedure :: emit => emit_signal2
    end type signal2

    type, extends(slot_base) :: slot0
        procedure(slot0_proc), pointer, nopass :: callback => null()
    contains
        procedure :: call => call_slot0
    end type slot0

    type, extends(slot_base) :: slot1
        procedure(slot1_proc), pointer, nopass :: callback => null()
    contains  
        procedure :: call => call_slot1
    end type slot1

    type, extends(slot_base) :: slot2
        procedure(slot2_proc), pointer, nopass :: callback => null()
    contains
        procedure :: call => call_slot2  
    end type slot2

    type :: connection_registry
        class(signal_base), pointer :: signal => null()
        class(slot_base), pointer :: slot => null()
        logical :: active = .false.
    end type connection_registry

    abstract interface
        subroutine slot0_proc()
        end subroutine slot0_proc
        
        subroutine slot1_proc(arg1)
            class(*), intent(in) :: arg1
        end subroutine slot1_proc
        
        subroutine slot2_proc(arg1, arg2)
            class(*), intent(in) :: arg1, arg2
        end subroutine slot2_proc
    end interface

    integer, save :: next_connection_id = 1
    type(connection_registry), save :: connections(MAX_CONNECTIONS * 10)
    integer, save :: num_global_connections = 0

contains

    subroutine add_connection(this, conn_index)
        class(signal_base), intent(inout) :: this
        integer, intent(in) :: conn_index
        integer :: i

        do i = 1, MAX_CONNECTIONS
            if (.not. this%connections_active(i)) then
                this%connection_indices(i) = conn_index
                this%connections_active(i) = .true.
                this%num_connections = this%num_connections + 1
                exit
            end if
        end do
    end subroutine add_connection

    subroutine remove_connection(this, conn_index)
        class(signal_base), intent(inout) :: this
        integer, intent(in) :: conn_index
        integer :: i

        do i = 1, MAX_CONNECTIONS
            if (this%connections_active(i) .and. this%connection_indices(i) == conn_index) then
                this%connections_active(i) = .false.
                this%connection_indices(i) = 0
                this%num_connections = this%num_connections - 1
                exit
            end if
        end do
    end subroutine remove_connection

    subroutine clear_connections(this)
        class(signal_base), intent(inout) :: this
        
        this%connections_active = .false.
        this%connection_indices = 0
        this%num_connections = 0
    end subroutine clear_connections

    function get_active_connections(this) result(active_indices)
        class(signal_base), intent(in) :: this
        integer :: active_indices(this%num_connections)
        integer :: i, count

        count = 0
        do i = 1, MAX_CONNECTIONS
            if (this%connections_active(i)) then
                count = count + 1
                active_indices(count) = this%connection_indices(i)
            end if
        end do
    end function get_active_connections

    function connect(signal, slot) result(conn_id)
        class(signal_base), intent(inout), target :: signal
        class(slot_base), intent(inout), target :: slot
        integer :: conn_id
        
        if (num_global_connections >= size(connections)) then
            conn_id = -1
            return
        end if

        num_global_connections = num_global_connections + 1
        conn_id = num_global_connections
        
        connections(conn_id)%signal => signal
        connections(conn_id)%slot => slot
        connections(conn_id)%active = .true.
        
        call signal%add_connection(conn_id)
        slot%slot_id = conn_id
    end function connect

    subroutine disconnect(signal, slot)
        class(signal_base), intent(inout) :: signal
        class(slot_base), intent(inout) :: slot
        
        if (slot%slot_id > 0 .and. slot%slot_id <= num_global_connections) then
            connections(slot%slot_id)%active = .false.
            call signal%remove_connection(slot%slot_id)
            slot%slot_id = 0
        end if
    end subroutine disconnect

    subroutine emit_signal0(this)
        class(signal0), intent(inout) :: this
        integer, allocatable :: active_indices(:)
        integer :: i

        active_indices = this%get_active_connections()
        
        do i = 1, size(active_indices)
            associate(conn_idx => active_indices(i))
                if (conn_idx > 0 .and. conn_idx <= num_global_connections) then
                    if (connections(conn_idx)%active) then
                        select type (slot => connections(conn_idx)%slot)
                        type is (slot0)
                            call slot%call()
                        end select
                    end if
                end if
            end associate
        end do
    end subroutine emit_signal0

    subroutine emit_signal1(this, arg1)
        class(signal1), intent(inout) :: this
        class(*), intent(in) :: arg1
        integer, allocatable :: active_indices(:)
        integer :: i

        this%last_arg1 = arg1
        active_indices = this%get_active_connections()
        
        do i = 1, size(active_indices)
            associate(conn_idx => active_indices(i))
                if (conn_idx > 0 .and. conn_idx <= num_global_connections) then
                    if (connections(conn_idx)%active) then
                        select type (slot => connections(conn_idx)%slot)
                        type is (slot1)
                            call slot%call(arg1)
                        end select
                    end if
                end if
            end associate
        end do
    end subroutine emit_signal1

    subroutine emit_signal2(this, arg1, arg2)
        class(signal2), intent(inout) :: this
        class(*), intent(in) :: arg1, arg2
        integer, allocatable :: active_indices(:)
        integer :: i

        this%last_arg1 = arg1
        this%last_arg2 = arg2
        active_indices = this%get_active_connections()
        
        do i = 1, size(active_indices)
            associate(conn_idx => active_indices(i))
                if (conn_idx > 0 .and. conn_idx <= num_global_connections) then
                    if (connections(conn_idx)%active) then
                        select type (slot => connections(conn_idx)%slot)
                        type is (slot2)
                            call slot%call(arg1, arg2)
                        end select
                    end if
                end if
            end associate
        end do
    end subroutine emit_signal2

    subroutine call_slot0(this)
        class(slot0), intent(inout) :: this
        if (associated(this%callback)) then
            call this%callback()
        end if
    end subroutine call_slot0

    subroutine call_slot1(this, arg1)
        class(slot1), intent(inout) :: this
        class(*), intent(in) :: arg1
        if (associated(this%callback)) then
            call this%callback(arg1)
        end if
    end subroutine call_slot1

    subroutine call_slot2(this, arg1, arg2)
        class(slot2), intent(inout) :: this
        class(*), intent(in) :: arg1, arg2
        if (associated(this%callback)) then
            call this%callback(arg1, arg2)
        end if
    end subroutine call_slot2

end module fsignal