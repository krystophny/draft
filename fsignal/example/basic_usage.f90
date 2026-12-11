program basic_usage
    use fsignal
    implicit none
    
    type(signal0) :: simple_signal
    type(signal1) :: value_signal
    type(slot0) :: simple_slot
    type(slot1) :: value_slot
    integer :: conn_id1, conn_id2
    
    write(*,*) 'fsignal Basic Usage Example'
    write(*,*) '=========================='
    write(*,*) ''
    
    write(*,*) '1. Creating signals and slots...'
    simple_slot%callback => on_simple_event
    value_slot%callback => on_value_changed
    
    write(*,*) '2. Connecting signals to slots...'
    conn_id1 = connect(simple_signal, simple_slot)
    conn_id2 = connect(value_signal, value_slot)
    
    write(*,*) '3. Emitting signals...'
    write(*,*) '   Emitting simple signal:'
    call simple_signal%emit()
    
    write(*,*) '   Emitting value signal with 42:'
    call value_signal%emit(42)
    
    write(*,*) '   Emitting value signal with 100:'
    call value_signal%emit(100)
    
    write(*,*) '4. Disconnecting signals...'
    call disconnect(simple_signal, simple_slot)
    call disconnect(value_signal, value_slot)
    
    write(*,*) '5. Emitting after disconnect (should have no effect):'
    call simple_signal%emit()
    call value_signal%emit(999)
    
    write(*,*) ''
    write(*,*) 'Example completed successfully!'
    
contains

    subroutine on_simple_event()
        write(*,*) '     -> Simple event triggered!'
    end subroutine on_simple_event
    
    subroutine on_value_changed(new_value)
        class(*), intent(in) :: new_value
        select type (new_value)
        type is (integer)
            write(*,*) '     -> Value changed to:', new_value
        end select
    end subroutine on_value_changed

end program basic_usage