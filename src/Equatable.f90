module collections_equatable
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128

    implicit none; private

    public :: operator(.equals.)

    type, abstract, public :: equatable
    contains
        procedure(equatable_equal_x), deferred, public      :: equals
        procedure, pass(lhs), private                       :: equatable_neq_equatable
        generic :: operator(.equals.)   => equals
        generic :: operator(==)         => equals
        generic :: operator(/=)         => equatable_neq_equatable
    end type

    abstract interface
        logical function equatable_equal_x(lhs, rhs)
            import
            implicit none
            class(equatable), intent(in) :: lhs
            class(equatable), intent(in) :: rhs
        end function
    end interface

    interface operator(.equals.)
        module procedure :: valequal
    end interface

contains

    logical function equatable_neq_equatable(lhs, rhs) result(nequal)
        class(equatable), intent(in) :: lhs
        class(equatable), intent(in) :: rhs

        nequal = .not. lhs%equals(rhs)
    end function
    
    logical recursive function valequal(this, that) result(equal)
        class(*), intent(in) :: this
        class(*), intent(in) :: that
        !private
        integer(i1), allocatable :: mold(:)

        equal = .false.
        if (.not.same_type_as(this, that)) return

        select type(this)
        class is(equatable)
            select type(that)
            class is(equatable)
                equal = this%equals(that)
            end select
        type is(character(*))
            select type(that)
            type is(character(*))
                equal = this == that
            end select
        type is(logical)
            select type(that)
            type is(logical)
                equal = this .eqv. that
            end select
        type is(integer(i1))
            select type(that)
            type is(integer(i1))
                equal = this == that
            end select
        type is(integer(i2))
            select type(that)
            type is(integer(i2))
                equal = this == that
            end select
        type is(integer(i4))
            select type(that)
            type is(integer(i4))
                equal = this == that
            end select
        type is(integer(i8))
            select type(that)
            type is(integer(i8))
                equal = this == that
            end select
        type is(real(r4))
            select type(that)
            type is(real(r4))
                equal = this == that
            end select
        type is(real(r8))
            select type(that)
            type is(real(r8))
                equal = this == that
            end select
#ifdef _R16
        type is(real(r16))
            select type(that)
            type is(real(r16))
                equal = this == that
            end select
#endif
        type is(complex(r4))
            select type(that)
            type is(complex(r4))
                equal = this == that
            end select
        type is(complex(r8))
            select type(that)
            type is(complex(r8))
                equal = this == that
            end select
#ifdef _R16
        type is(complex(r16))
            select type(that)
            type is(complex(r16))
                equal = this == that
            end select
#endif
        class default
            allocate(mold(storage_size(this)/8))
            equal = all(transfer(this,mold) == transfer(that,mold))
        end select
    end function
end module