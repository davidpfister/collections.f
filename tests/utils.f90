module test_utils
    use, intrinsic :: iso_fortran_env, only: i4 => int32, i8 => int64, r4 => real32, r8 => real64
    use collections_object, only: object, equatable
            
    type, extends(object) :: test_object
        integer(i4) :: value
    contains
        procedure :: to_string => test_object_to_string
        procedure :: get_hash => test_object_hash
        procedure :: equals => test_object_equals
    end type
    
    type :: test_dummy
    end type
    
contains

    pure function test_object_to_string(this) result(str)
        class(test_object), intent(in) :: this
        character(:), allocatable :: str

        allocate(character(20)::str)
        write(str,'(I0)') this%value
        str = trim(adjustl(str))
    end function

    pure integer(i8) function test_object_hash(this)
        class(test_object), intent(in) :: this

        test_object_hash = int(this%value, i8)
    end function

    logical function test_object_equals(lhs, rhs)
        class(test_object), intent(in) :: lhs
        class(equatable), intent(in) :: rhs

        test_object_equals = .false.

        select type(rhs)
        type is(test_object)
            test_object_equals = lhs%value == rhs%value
        end select
    end function

   logical function is_even(value)
        class(*), intent(in) :: value

        is_even = .false.

        select type (value)
        type is (integer(i4))
            is_even = mod(value, 2_i4) == 0_i4
        class default
            error stop 'is_even: unexpected type'
        end select

    end function

    logical function is_integer_real(value)
        class(*), intent(in) :: value

        is_integer_real = .false.

        select type (value)
        type is (real(r8))
            is_integer_real = value == real(int(value), r8)
        end select

    end function

    logical function starts_with_a(value)
        class(*), intent(in) :: value

        starts_with_a = .false.

        select type (value)
        type is (character(*))
            if (len_trim(value) > 0) then
                starts_with_a = value(1:1) == 'a'
            end if
        end select
    end function

    logical function greater_than_ten(value)
        class(*), intent(in) :: value

        greater_than_ten = .false.

        select type (value)
        type is (integer(i4))
            greater_than_ten = value > 10_i4
        end select
    end function

    logical function greater_than_four(value)
        class(*), intent(in) :: value

        greater_than_four = .false.

        select type (value)
        type is (integer(i4))
            greater_than_four = value > 4_i4
        end select

    end function
    
    function double_integer(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (integer(i4))
            allocate(result, source=2_i4 * value)
        end select
    end function

    function square_integer(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (integer(i4))
            allocate(result, source=value * value)
        end select
    end function

    function double_real(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (real(r8))
            allocate(result, source=2.0_r8 * value)
        end select
    end function

    function integer_to_real(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (integer(i4))
            allocate(result, source=real(value, r8))
        end select
    end function

    function real_to_integer(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (real(r8))
            allocate(result, source=int(value, i4))
        end select
    end function

    function string_length(value) result(result)
        class(*), intent(in) :: value
        class(*), allocatable :: result

        select type (value)
        type is (character(*))
            allocate(result, source=int(len_trim(value), i4))
        end select
    end function

    function first_character(value) result(res)
        class(*), intent(in) :: value
        class(*), allocatable :: res
        !private
        character(1) :: str

        select type (value)
        type is (character(*))
            str = value(1:1)
        end select
        
        allocate(res, source = str)
    end function
    
    logical function is_positive(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_positive = value > 0
        type is (real(r4))
            is_positive = value > 0
        type is (real(r8))
            is_positive = value > 0
        class default
            is_positive = .false.
        end select
    end function


    logical function is_negative(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_negative = value < 0
        type is (real(r4))
            is_negative = value < 0
        type is (real(r8))
            is_negative = value < 0
        class default
            is_negative = .false.
        end select
    end function


    logical function is_equal_one(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_equal_one = value == 1
        class default
            is_equal_one = .false.
        end select
    end function


    logical function is_less_than_four(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_less_than_four = value < 4
        class default
            is_less_than_four = .false.
        end select
    end function


    logical function is_less_than_three(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_less_than_three = value < 3
        class default
            is_less_than_three = .false.
        end select
    end function


    logical function is_a(value)
        class(*), intent(in) :: value

        select type (value)
        type is (character(*))
            is_a = value(1:1) == 'a'
        class default
            is_a = .false.
        end select
    end function


    logical function is_less_than_five(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_less_than_five = value < 5
        class default
            is_less_than_five = .false.
        end select
    end function


    logical function is_less_than_300(value)
        class(*), intent(in) :: value

        select type (value)
        type is (integer(i4))
            is_less_than_300 = value < 300
        class default
            is_less_than_300 = .false.
        end select
    end function
    
     function add_values(first, second) result(value)
        class(*), intent(in) :: first
        class(*), intent(in) :: second
        class(*), allocatable :: value
        !private
        integer(i4) :: a, b

        select type (first)
        type is (integer(i4))
            a = first
        class default
            error stop 'add_values: unexpected first type'
        end select

        select type (second)
        type is (integer(i4))
            b = second
        class default
            error stop 'add_values: unexpected second type'
        end select

        allocate(value, source=a+b)

    end function
    
    function multiply_values(first, second) result(value)
        class(*), intent(in) :: first
        class(*), intent(in) :: second
        class(*), allocatable :: value

        integer(i4) :: a, b

        select type (first)
        type is (integer(i4))
            a = first
        class default
            error stop 'multiply_values: unexpected first type'
        end select

        select type (second)
        type is (integer(i4))
            b = second
        class default
            error stop 'multiply_values: unexpected second type'
        end select

        allocate(value, source=a*b)
    end function
    
    function subtract_values(first, second) result(value)
        class(*), intent(in) :: first
        class(*), intent(in) :: second
        class(*), allocatable :: value

        integer(i4) :: a, b

        select type (first)
        type is (integer(i4))
            a = first
        class default
            error stop 'subtract_values: unexpected first type'
        end select

        select type (second)
        type is (integer(i4))
            b = second
        class default
            error stop 'subtract_values: unexpected second type'
        end select

        allocate(value, source=a-b)
    end function
end module
    