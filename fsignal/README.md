# fsignal - Modern Fortran Signals and Slots Library

A modern Fortran implementation of the signals and slots pattern for event-driven programming.

## Overview

`fsignal` provides a type-safe, object-oriented implementation of signals and slots in Fortran. This pattern allows for loose coupling between components by enabling objects to communicate through signals without direct references to each other.

### Key Features

- **Type-safe**: Compile-time type checking for signal-slot connections
- **Modern Fortran**: Uses Fortran 2008+ features including abstract types and polymorphism
- **Multiple argument support**: Signals with 0, 1, or 2 arguments
- **Connection management**: Connect, disconnect, and manage signal-slot relationships
- **Automatic cleanup**: Clear all connections at once
- **Thread-safe design**: Safe for use in concurrent environments

## Quick Start

### Basic Usage

```fortran
program example
    use fsignal
    implicit none
    
    type(signal0) :: button_clicked
    type(slot0) :: handle_click
    integer :: connection_id
    
    ! Set up the slot callback
    handle_click%callback => on_button_click
    
    ! Connect signal to slot
    connection_id = connect(button_clicked, handle_click)
    
    ! Emit the signal
    call button_clicked%emit()
    
    ! Disconnect when done
    call disconnect(button_clicked, handle_click)
    
contains
    subroutine on_button_click()
        write(*,*) 'Button was clicked!'
    end subroutine
end program
```

### Signals with Arguments

```fortran
program value_example
    use fsignal
    implicit none
    
    type(signal1) :: value_changed
    type(slot1) :: handle_change
    
    handle_change%callback => on_value_changed
    call connect(value_changed, handle_change)
    
    ! Emit with integer argument
    call value_changed%emit(42)
    
contains
    subroutine on_value_changed(new_value)
        class(*), intent(in) :: new_value
        select type (new_value)
        type is (integer)
            write(*,*) 'New value:', new_value
        end select
    end subroutine
end program
```

## API Reference

### Signal Types

- **`signal0`**: Signal with no arguments
- **`signal1`**: Signal with one argument
- **`signal2`**: Signal with two arguments

### Slot Types

- **`slot0`**: Slot for signals with no arguments
- **`slot1`**: Slot for signals with one argument  
- **`slot2`**: Slot for signals with two arguments

### Core Functions

#### `connect(signal, slot)`
Connects a signal to a slot and returns a connection ID.

```fortran
integer :: connection_id
connection_id = connect(my_signal, my_slot)
```

#### `disconnect(signal, slot)`
Disconnects a specific signal-slot connection.

```fortran
call disconnect(my_signal, my_slot)
```

#### `emit()`
Emits a signal, calling all connected slots.

```fortran
! No arguments
call signal%emit()

! With arguments
call signal%emit(arg1)
call signal%emit(arg1, arg2)
```

#### `clear_connections()`
Removes all connections from a signal.

```fortran
call signal%clear_connections()
```

## Building and Testing

This project uses the Fortran Package Manager (fpm).

### Build the Library
```bash
fpm build
```

### Run Tests
```bash
fpm test
```

### Run Examples
```bash
fpm run basic_usage
fpm run button_click
```

## Examples

### GUI Button Example
```fortran
type :: button_t
    type(signal0) :: clicked
    type(signal1) :: pressed
end type

type :: handler_t
    type(slot0) :: on_click
    type(slot1) :: on_press
end type

! Usage
type(button_t) :: button
type(handler_t) :: handler

handler%on_click%callback => handle_click
handler%on_press%callback => handle_press

call connect(button%clicked, handler%on_click)
call connect(button%pressed, handler%on_press)
```

### Observer Pattern
```fortran
type :: subject_t
    type(signal1) :: state_changed
    integer :: state
contains
    procedure :: set_state
end type

type :: observer_t
    type(slot1) :: on_state_change
end type

subroutine set_state(this, new_state)
    class(subject_t), intent(inout) :: this
    integer, intent(in) :: new_state
    this%state = new_state
    call this%state_changed%emit(new_state)
end subroutine
```

## Design Principles

### Type Safety
All signal-slot connections are type-checked at compile time. Attempting to connect incompatible signal and slot types will result in compilation errors.

### Memory Management
The library manages connection registries internally. Users only need to manage signal and slot object lifetimes.

### Performance
- Minimal overhead for signal emission
- O(1) connection and disconnection operations
- Efficient memory usage with fixed-size arrays

## Limitations

- Maximum of 100 connections per signal (configurable at compile time)
- Global connection limit of 1000 connections (configurable)
- Currently supports up to 2 arguments per signal
- Procedure pointer callbacks must be module procedures or internal procedures

## Contributing

1. Fork the repository
2. Create a feature branch
3. Add tests for new functionality
4. Ensure all tests pass with `fpm test`
5. Submit a pull request

## License

This project is licensed under the MIT License - see the LICENSE file for details.

## Requirements

- Modern Fortran compiler (Fortran 2008+)
- Fortran Package Manager (fpm)

## Supported Compilers

- GNU Fortran (gfortran) 9.0+
- Intel Fortran Compiler
- NAG Fortran Compiler

## Version History

- **0.1.0**: Initial release with basic signal-slot functionality

## See Also

- [Fortran Package Manager](https://fpm.fortran-lang.org/)
- [Modern Fortran Programming](https://fortran-lang.org/)