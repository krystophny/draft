program button_click
    use fsignal
    implicit none
    
    type(signal0) :: ok_clicked, cancel_clicked
    type(signal1) :: button_pressed
    type(slot0) :: status_slot, counter_slot
    type(slot1) :: press_slot
    integer :: conn1, conn2, conn3, conn4
    integer :: click_count = 0
    character(len=50) :: status_text = ''
    
    write(*,*) 'fsignal Button Click Example'
    write(*,*) '============================'
    write(*,*) ''
    
    status_slot%callback => update_status
    press_slot%callback => update_status_with_button
    counter_slot%callback => count_clicks
    
    write(*,*) 'Connecting button signals to slots...'
    conn1 = connect(ok_clicked, status_slot)
    conn2 = connect(button_pressed, press_slot)
    conn3 = connect(cancel_clicked, status_slot)
    conn4 = connect(ok_clicked, counter_slot)
    
    write(*,*) 'Simulating button interactions...'
    write(*,*) ''
    
    write(*,*) 'Clicking OK button:'
    call ok_clicked%emit()
    write(*,*) 'Status:', trim(status_text)
    write(*,*) 'Click count:', click_count
    write(*,*) ''
    
    write(*,*) 'Pressing OK button:'
    call button_pressed%emit('OK')
    write(*,*) 'Status:', trim(status_text)
    write(*,*) ''
    
    write(*,*) 'Clicking Cancel button:'
    call cancel_clicked%emit()
    write(*,*) 'Status:', trim(status_text)
    write(*,*) ''
    
    write(*,*) 'Clicking OK button again:'
    call ok_clicked%emit()
    write(*,*) 'Status:', trim(status_text)
    write(*,*) 'Click count:', click_count
    write(*,*) ''
    
    write(*,*) 'Disconnecting signals...'
    call disconnect(ok_clicked, status_slot)
    call disconnect(ok_clicked, counter_slot)
    
    write(*,*) 'Clicking OK after disconnect (should have no effect):'
    call ok_clicked%emit()
    write(*,*) 'Status:', trim(status_text), ' (unchanged)'
    write(*,*) 'Click count:', click_count, ' (unchanged)'
    write(*,*) ''
    
    write(*,*) 'Example completed successfully!'
    
contains
    
    subroutine update_status()
        status_text = 'Button was clicked!'
    end subroutine update_status
    
    subroutine update_status_with_button(button_name)
        class(*), intent(in) :: button_name
        select type (button_name)
        type is (character(*))
            status_text = 'Button pressed: ' // button_name
        end select
    end subroutine update_status_with_button
    
    subroutine count_clicks()
        click_count = click_count + 1
    end subroutine count_clicks

end program button_click