program test_signals
    use fsignal
    implicit none
    
    integer :: test_count = 0
    integer :: passed_count = 0
    integer :: test_counter = 0
    
    call test_signal0()
    call test_signal1()
    call test_signal2()
    call test_connection_management()
    call test_multiple_connections()
    
    write(*,*) 'Test Results:'
    write(*,*) 'Passed:', passed_count, '/', test_count
    
    if (passed_count == test_count) then
        write(*,*) 'All tests passed!'
        stop 0
    else
        write(*,*) 'Some tests failed!'
        stop 1
    end if
    
contains

    subroutine assert_true(condition, test_name)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: test_name
        
        test_count = test_count + 1
        if (condition) then
            passed_count = passed_count + 1
            write(*,*) 'PASS:', test_name
        else
            write(*,*) 'FAIL:', test_name
        end if
    end subroutine assert_true

    subroutine test_signal0()
        type(signal0) :: signal
        type(slot0) :: slot
        integer :: conn_id
        
        write(*,*) 'Testing signal0 (no arguments)...'
        
        call init_test_counter()
        slot%callback => increment_counter
        
        conn_id = connect(signal, slot)
        call assert_true(conn_id > 0, 'signal0 connection successful')
        call assert_true(signal%num_connections == 1, 'signal0 has one connection')
        
        call signal%emit()
        call assert_true(get_test_counter() == 1, 'signal0 emission calls slot once')
        
        call signal%emit()
        call signal%emit()
        call assert_true(get_test_counter() == 3, 'signal0 multiple emissions work')
        
        call disconnect(signal, slot)
        call assert_true(signal%num_connections == 0, 'signal0 disconnection works')
        
        call signal%emit()
        call assert_true(get_test_counter() == 3, 'signal0 no emission after disconnect')
    end subroutine test_signal0

    subroutine test_signal1()
        type(signal1) :: signal
        type(slot1) :: slot
        integer :: conn_id
        
        write(*,*) 'Testing signal1 (one argument)...'
        
        call init_test_counter()
        slot%callback => increment_by_value
        
        conn_id = connect(signal, slot)
        call assert_true(conn_id > 0, 'signal1 connection successful')
        
        call signal%emit(5)
        call assert_true(get_test_counter() == 5, 'signal1 emission with integer')
        
        call signal%emit(10)
        call assert_true(get_test_counter() == 15, 'signal1 multiple emissions with args')
        
        call disconnect(signal, slot)
        call signal%emit(100)
        call assert_true(get_test_counter() == 15, 'signal1 no emission after disconnect')
    end subroutine test_signal1

    subroutine test_signal2()
        type(signal2) :: signal
        type(slot2) :: slot
        integer :: conn_id
        
        write(*,*) 'Testing signal2 (two arguments)...'
        
        call init_test_counter()
        slot%callback => add_two_values
        
        conn_id = connect(signal, slot)
        call assert_true(conn_id > 0, 'signal2 connection successful')
        
        call signal%emit(3, 4)
        call assert_true(get_test_counter() == 7, 'signal2 emission with two integers')
        
        call signal%emit(5, 10)
        call assert_true(get_test_counter() == 22, 'signal2 multiple emissions')
        
        call disconnect(signal, slot)
        call signal%emit(100, 200)
        call assert_true(get_test_counter() == 22, 'signal2 no emission after disconnect')
    end subroutine test_signal2

    subroutine test_connection_management()
        type(signal0) :: signal
        type(slot0) :: slot1, slot2
        integer :: conn_id1, conn_id2
        
        write(*,*) 'Testing connection management...'
        
        call init_test_counter()
        slot1%callback => increment_counter
        slot2%callback => increment_counter
        
        conn_id1 = connect(signal, slot1)
        conn_id2 = connect(signal, slot2)
        
        call assert_true(signal%num_connections == 2, 'multiple connections registered')
        call assert_true(conn_id1 /= conn_id2, 'connection IDs are unique')
        
        call signal%emit()
        call assert_true(get_test_counter() == 2, 'both slots called on emission')
        
        call disconnect(signal, slot1)
        call assert_true(signal%num_connections == 1, 'one connection after disconnect')
        
        call signal%emit()
        call assert_true(get_test_counter() == 3, 'only remaining slot called')
        
        call disconnect(signal, slot2)
        call assert_true(signal%num_connections == 0, 'no connections after full disconnect')
    end subroutine test_connection_management

    subroutine test_multiple_connections()
        type(signal1) :: signal
        type(slot1) :: slot1, slot2, slot3
        integer :: conn_id1, conn_id2, conn_id3
        
        write(*,*) 'Testing multiple connections...'
        
        call init_test_counter()
        slot1%callback => increment_by_value
        slot2%callback => increment_by_value  
        slot3%callback => increment_by_value
        
        conn_id1 = connect(signal, slot1)
        conn_id2 = connect(signal, slot2)
        conn_id3 = connect(signal, slot3)
        
        call assert_true(signal%num_connections == 3, 'three connections registered')
        
        call signal%emit(2)
        call assert_true(get_test_counter() == 6, 'all three slots called with value 2')
        
        call disconnect(signal, slot2)
        call signal%emit(5)
        call assert_true(get_test_counter() == 16, 'two remaining slots called with value 5')
        
        call signal%clear_connections()
        call assert_true(signal%num_connections == 0, 'all connections cleared')
        
        call signal%emit(10)
        call assert_true(get_test_counter() == 16, 'no slots called after clear')
    end subroutine test_multiple_connections

    subroutine init_test_counter()
        test_counter = 0
    end subroutine init_test_counter
    
    function get_test_counter() result(value)
        integer :: value
        value = test_counter
    end function get_test_counter
    
    subroutine increment_counter()
        test_counter = test_counter + 1
    end subroutine increment_counter
    
    subroutine increment_by_value(arg1)
        class(*), intent(in) :: arg1
        select type (arg1)
        type is (integer)
            test_counter = test_counter + arg1
        end select
    end subroutine increment_by_value
    
    subroutine add_two_values(arg1, arg2)
        class(*), intent(in) :: arg1, arg2
        select type (arg1)
        type is (integer)
            select type (arg2)
            type is (integer)
                test_counter = test_counter + arg1 + arg2
            end select
        end select
    end subroutine add_two_values

end program test_signals