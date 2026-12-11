! This file is part of gtk-fortran, a GTK / Fortran interface library.
! Copyright (C) 2022 The gtk-fortran team
!
! This is free software; you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation; either version 3, or (at your option)
! any later version.
!
! This software is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! Under Section 7 of GPL version 3, you are granted additional
! permissions described in the GCC Runtime Library Exception, version
! 3.1, as published by the Free Software Foundation.
!
! You should have received a copy of the GNU General Public License along with
! this program; see the files LICENSE and LICENSE_EXCEPTION respectively.
! If not, see <http://www.gnu.org/licenses/>.
!
!==============================================================================
! Contributed by Vincent MAGNIN, 2022-05-06
! last modified: 2026-12-11
! This program is testing functions of the gtk_sup module.
!==============================================================================

module tests_gtk_sup_module
  use gtk_sup
  use, intrinsic :: iso_c_binding
  use gtk, only: TRUE, FALSE
  use g, only: g_value_init, g_value_unset, g_value_set_int, g_value_get_int, &
             & g_value_set_double, g_value_get_double, g_value_get_pointer, &
             & g_value_set_pointer, g_value_copy, g_value_set_int64, &
             & g_value_get_int64, g_value_set_string, g_value_get_string, &
             & g_strdup

  implicit none

contains

  integer function test_gtype_constants() result(errors)
    errors = 0
    if (G_TYPE_INVALID /= 0_type_kind) then
      print '(A)', "ERROR G_TYPE_INVALID"
      errors = errors + 1
    end if
    if (G_TYPE_NONE /= 4_type_kind) then
      print '(A)', "ERROR G_TYPE_NONE"
      errors = errors + 1
    end if
    if (G_TYPE_CHAR /= 12_type_kind) then
      print '(A)', "ERROR G_TYPE_CHAR"
      errors = errors + 1
    end if
    if (G_TYPE_BOOLEAN /= 20_type_kind) then
      print '(A)', "ERROR G_TYPE_BOOLEAN"
      errors = errors + 1
    end if
    if (G_TYPE_INT /= 24_type_kind) then
      print '(A)', "ERROR G_TYPE_INT"
      errors = errors + 1
    end if
    if (G_TYPE_INT64 /= 40_type_kind) then
      print '(A)', "ERROR G_TYPE_INT64"
      errors = errors + 1
    end if
    if (G_TYPE_DOUBLE /= 60_type_kind) then
      print '(A)', "ERROR G_TYPE_DOUBLE"
      errors = errors + 1
    end if
    if (G_TYPE_STRING /= 64_type_kind) then
      print '(A)', "ERROR G_TYPE_STRING"
      errors = errors + 1
    end if
    if (G_TYPE_POINTER /= 68_type_kind) then
      print '(A)', "ERROR G_TYPE_POINTER"
      errors = errors + 1
    end if
    if (G_TYPE_OBJECT /= 80_type_kind) then
      print '(A)', "ERROR G_TYPE_OBJECT"
      errors = errors + 1
    end if
    if (G_TYPE_VARIANT /= 84_type_kind) then
      print '(A)', "ERROR G_TYPE_VARIANT"
      errors = errors + 1
    end if
  end function test_gtype_constants


  integer function test_gerror() result(errors)
    use g, only: g_key_file_new, g_key_file_get_string, g_key_file_free, g_error_free
    type(gerror), pointer :: gerr   ! c_f_pointer() requires a Fortran POINTER
    type(c_ptr), target :: err
    type(c_ptr) :: kf, p_str
    character(:), allocatable :: message

    errors = 0
    kf = g_key_file_new()
    err = c_null_ptr
    p_str = g_key_file_get_string(kf, "group"//c_null_char, "key"//c_null_char, c_loc(err))

    if (.not. c_associated(err)) then
      print '(A)', "ERROR: no GError was returned by g_key_file_get_string"
      errors = errors + 1
    else
      call c_f_pointer(err, gerr)
      if (.not. c_associated(gerr%message)) then
        print '(A)', "ERROR: empty GError message pointer"
        errors = errors + 1
      else
        call c_f_string_copy_alloc(gerr%message, message)
        print '(A)', "GError message: '"//message//"'"
        if (len(message) == 0) then
          errors = errors + 1
        end if
      end if
      call g_error_free(err)
      gerr => null()   ! the memory was freed by g_error_free(), do not touch it again
    end if
    call g_key_file_free(kf)
  end function test_gerror


  integer function test_types_and_clear() result(errors)
    type(gtktreeiter), target :: iter
    type(gvalue) :: val

    errors = 0
    ! The gvalue spacemaker must be at least as large as a real GValue
    ! (24 bytes on 64 bits, 20 bytes used on 32 bits):
    if (c_sizeof(val) < 20_c_size_t) then
      print '(A)', "ERROR sizeof(gvalue) < 20 bytes"
      errors = errors + 1
    end if

    ! Default values of gtktreeiter:
    if (iter%intv /= 0) then
      print '(A)', "ERROR gtktreeiter%intv default"
      errors = errors + 1
    end if
    if (c_associated(iter%p0) .or. c_associated(iter%p1) .or. c_associated(iter%p2)) then
      print '(A)', "ERROR gtktreeiter pointers default"
      errors = errors + 1
    end if

    ! clear_gtktreeiter must reset everything:
    iter%intv = 3
    iter%p0 = c_loc(iter)
    call clear_gtktreeiter(iter)
    if ((iter%intv /= 0) .or. c_associated(iter%p0)) then
      print '(A)', "ERROR clear_gtktreeiter"
      errors = errors + 1
    end if

    ! clear_gvalue must zero the storage:
    val%i64 = [-1_c_int64_t, -2_c_int64_t, -3_c_int64_t]
    call clear_gvalue(val)
    if (any(val%i64 /= 0_c_int64_t)) then
      print '(A)', "ERROR clear_gvalue"
      errors = errors + 1
    end if
  end function test_types_and_clear


  integer function test_c_f_string_chars_ptr() result(errors)
    character(kind=c_char), target :: c_string(32)
    character(len=16) :: f_string
    type(c_ptr) :: p

    errors = 0
    ! "Test 123" + NUL terminator.
    ! A scalar string assigned to an array section of character(len=1) gives to each
    ! element the scalar truncated to its first character. So
    ! c_string(1:8) = "Test 123" would set c_string to "TTTTTTTT"
    ! Use an explicit array constructor instead:
    c_string = c_null_char
    c_string(1:8) = [ character(kind=c_char) :: "T", "e", "s", "t", " ", "1", "2", "3" ]

    call c_f_string_chars(c_string, f_string)
    if (trim(f_string) /= "Test 123") then
      print '(A)', "ERROR c_f_string_chars:", trim(f_string)
      errors = errors + 1
    end if

    ! With a NULL pointer, the Fortran string must be blanked:
    f_string = "not blank"
    call c_f_string_ptr(c_null_ptr, f_string)
    if (f_string /= ' ') then
      print '(A)', "ERROR c_f_string_ptr (NULL):", f_string
      errors = errors + 1
    end if

    ! With a real pointer:
    p = c_loc(c_string)
    call c_f_string_ptr(p, f_string)
    if (trim(f_string) /= "Test 123") then
      print '(A)', "ERROR c_f_string_ptr:", trim(f_string)
      errors = errors + 1
    end if
  end function test_c_f_string_chars_ptr


  integer function test_convert_c_string() result(errors)
    character(kind=c_char), target :: c_scalar(32)
    character(kind=c_char), target :: c_multi(64)
    character(len=16) :: f_scalar
    character(len=16), allocatable :: f_lines(:)
    integer(c_int) :: status_c
    integer :: status_f
    type(c_ptr) :: p

    errors = 0
    c_scalar = c_null_char
    ! Do not write c_scalar(1:3) = "abc": each element would receive 'a'
    ! (scalar broadcast, see the warning in test_c_f_string_chars_ptr):
    c_scalar(1:3) = [ character(kind=c_char) :: "a", "b", "c" ]

    ! Scalar version, with a char array:
    call convert_c_string(c_scalar, f_scalar, status_c)
    if ((status_c /= 0_c_int) .or. (trim(f_scalar) /= "abc")) then
      print '(A)', "ERROR convert_c_string (scalar):", trim(f_scalar), status_c
      errors = errors + 1
    end if

    ! Truncation must set status = -1:
    call convert_c_string(c_scalar, f_scalar(1:2), status_c)
    if (status_c /= -1_c_int) then
      print '(A)', "ERROR convert_c_string (truncated), status:", status_c
      errors = errors + 1
    end if

    ! Multi-line version (LF-separated):
    ! (scalar strings can not be assigned to array sections, see in test_c_f_string_chars_ptr)
    c_multi = c_null_char
    c_multi(1:28) = [ character(kind=c_char) :: &
         & "l", "i", "n", "e", " ", "o", "n", "e", c_new_line, &
         & "l", "i", "n", "e", " ", "t", "w", "o", c_new_line, &
         & "l", "i", "n", "e", " ", "t", "h", "r", "e", "e" ]

    call convert_c_string(c_multi, f_lines, status_f)
    if (size(f_lines) /= 3) then
      print '(A,I0)', "ERROR convert_c_string (array) size:", size(f_lines)
      errors = errors + 1
    else if ((trim(f_lines(1)) /= "line one") .or. &
           & (trim(f_lines(2)) /= "line two") .or. &
           & (trim(f_lines(3)) /= "line three")) then
      print '(A)', "ERROR convert_c_string (array) content"
      errors = errors + 1
    end if

    ! Same through a c_ptr:
    p = c_loc(c_multi)
    deallocate(f_lines)
    call convert_c_string(p, f_lines, status_f)
    if ((status_f /= 0) .or. (size(f_lines) /= 3) .or. (trim(f_lines(3)) /= "line three")) then
      print '(A)', "ERROR convert_c_string (array_cptr)"
      errors = errors + 1
    end if
  end function test_convert_c_string


  integer function test_convert_f_string() result(errors)
    character(kind=c_char), allocatable :: c_scalar(:), c_multi(:), c_cols(:,:)
    integer(c_int) :: length
    integer(c_int), allocatable :: lengths(:)
    character(len=16) :: f_scalar
    character(len=16), dimension(3) :: f_array
    character(len=16), allocatable :: f_lines(:)

    errors = 0
    ! Scalar Fortran string -> null-terminated C string:
    call convert_f_string("Hello", c_scalar, length)
    if (length /= 6_c_int) then
      print '(A,I0)', "ERROR convert_f_string (scalar) length:", length
      errors = errors + 1
    end if
    if (c_scalar(6) /= c_null_char) then
      print '(A)', "ERROR convert_f_string (scalar): missing NUL"
      errors = errors + 1
    end if

    ! Round trip with convert_c_string (while c_scalar still contains "Hello"):
    call convert_c_string(c_scalar, f_scalar)
    if (trim(f_scalar) /= "Hello") then
      print '(A)', "ERROR convert_f_string round trip:", trim(f_scalar)
      errors = errors + 1
    end if

    ! Empty string must give a single NUL character:
    call convert_f_string("", c_scalar, length)
    if ((length /= 1_c_int) .or. (c_scalar(1) /= c_null_char)) then
      print '(A)', "ERROR convert_f_string (empty)"
      errors = errors + 1
    end if

    ! Fortran string array -> LF-separated C string:
    ! (the type spec makes the array constructor valid in Fortran 95 mode
    ! too, where all the elements must have the same character length)
    f_array = [ character(len=16) :: "one", "two", "three" ]
    call convert_f_string(f_array, c_multi, length)
    if (length /= 14_c_int) then
      ! 3 + LF + 3 + LF + 5 + NUL:
      print '(A,I0)', "ERROR convert_f_string (array) length:", length
      errors = errors + 1
    end if
    if ((c_multi(4) /= c_new_line) .or. (c_multi(8) /= c_new_line) .or. &
       & (c_multi(14) /= c_null_char)) then
      print '(A)', "ERROR convert_f_string (array): wrong separators"
      errors = errors + 1
    end if

    ! Round trip (f_lines is not allocated yet: convert_c_string
    ! will allocate it itself):
    call convert_c_string(c_multi, f_lines)
    if ((size(f_lines) /= 3) .or. (trim(f_lines(2)) /= "two")) then
      print '(A)', "ERROR convert_f_string (array) round trip"
      errors = errors + 1
    end if

    ! Fortran string array -> 2-D array of null-terminated C strings:
    call convert_f_string(f_array, c_cols, lengths)
    if ((size(lengths) /= 3) .or. any(lengths /= [3_c_int, 3_c_int, 5_c_int])) then
      print '(A)', "ERROR convert_f_string (2-D) lengths"
      errors = errors + 1
    end if
    if ((c_cols(4,1) /= c_null_char) .or. (c_cols(4,2) /= c_null_char) .or. &
       & (c_cols(6,3) /= c_null_char)) then
      print '(A)', "ERROR convert_f_string (2-D): missing NUL"
      errors = errors + 1
    end if
  end function test_convert_f_string


  integer function test_string_conversion_routines() result(errors)
    type(c_ptr) :: str_ptr
    integer :: status
    character(len=128) :: fortran_string
    character(len=2)   :: short_fortran_string
    character(:), allocatable :: allocatable_fortran_string

    errors = 0

    str_ptr = g_strdup("A label string"//c_null_char)

    ! ------------------------------------------------
    print '(A)', ">> c_f_string_copy()"

    call c_f_string_copy(str_ptr, fortran_string, status)

    if (trim(fortran_string) /= "A label string") then
      print '(A)', "c_f_string_copy() does not return the expected Fortran string 'A label string'"
      errors = errors + 1
    end if

    if (len(trim(fortran_string)) /= strlen(str_ptr)) then
      print '(A)', "c_f_string_copy(): len() Fortran function and strlen() C function does not return the same value"
      errors = errors + 1
    end if

    call c_f_string_copy(str_ptr, short_fortran_string, status)

    if (status /= -1) then
      print '(A)', "c_f_string_copy() should have return status=-1 (Fortran string too short)"
      errors = errors + 1
    end if

    if (trim(short_fortran_string) /= "A ") then
      print '(A)', "c_f_string_copy() does not return the expected Fortran string 'A '"
      errors = errors + 1
    end if

    ! ------------------------------------------------
    print '(A)', ">> c_f_string_copy_alloc()"

    call c_f_string_copy_alloc(str_ptr, allocatable_fortran_string)

    if (trim(allocatable_fortran_string) /= "A label string") then
      print '(A)', "c_f_string_copy_alloc() does not return the expected Fortran string 'A label string'"
      errors = errors + 1
    end if

    if (len(trim(allocatable_fortran_string)) /= strlen(str_ptr)) then
      print '(A)', "c_f_string_copy_alloc(): len() Fortran function and strlen() C function does not return the same value"
      errors = errors + 1
    end if

  end function test_string_conversion_routines


  integer function test_date_routines() result(errors)
    character(:), allocatable :: today

    print '(A)', ">> fmt_date()"
    today = fmt_date()
    print '(A)', today

    errors = 0
  end function test_date_routines


  integer function test_date_and_os() result(errors)
    character(29) :: d
    logical :: is_unix

    errors = 0
    d = fmt_date()
    print '(A)', d
    if ((d(5:5) /= "-") .or. (d(8:8) /= "-") .or. (d(11:11) /= "T") .or. &
       & (d(14:14) /= ":") .or. (d(17:17) /= ":") .or. (d(27:27) /= ":")) then
      print '(A)', "ERROR fmt_date separators:", d
      errors = errors + 1
    end if
    if (verify(d(1:10), "0123456789-") /= 0) then
      print '(A)', "ERROR fmt_date date part:", d(1:10)
      errors = errors + 1
    end if

    ! is_UNIX_OS must be constant during the execution:
    is_unix = is_UNIX_OS()
    if (is_unix .neqv. is_UNIX_OS()) then
      print '(A)', "ERROR is_UNIX_OS is not stable"
      errors = errors + 1
    end if
    print '(A,L1)', "is_UNIX_OS: ", is_unix
  end function test_date_and_os


  ! https://docs.gtk.org/gobject/method.Value.init.html
  integer function test_gvalue_routines() result(errors)
    type(gvalue), target :: val, val2   ! GValue (opaque) structures
    type(c_ptr) :: p_val, p_val2        ! C pointers toward GValue structures

    errors = 0

    print '(A)', ">> g_value_init(), g_value_set_int(), g_value_get_int()"
    ! Initialize the GValue:
    p_val = c_loc(val)
    p_val = g_value_init(p_val, G_TYPE_INT)
    call g_value_set_int(p_val, 1234_c_int)

    if (g_value_get_int(p_val) /= 1234_c_int) then
      print '(A)', "Problem!"
      errors = errors + 1
    end if

    print '(A)', ">> g_value_copy()"
    p_val2 = c_loc(val2)
    p_val2 = g_value_init(p_val2, G_TYPE_INT)
    call g_value_copy(p_val, p_val2)

    if (g_value_get_int(p_val2) /= g_value_get_int(p_val)) then
      print '(A)', "Problem!"
      errors = errors + 1
    end if

    print '(A)', ">> g_value_unset(), g_value_set_double(), g_value_get_double()"
    ! Changing the type of the GValue:
    call g_value_unset(p_val)
    p_val = g_value_init(p_val, G_TYPE_DOUBLE)

    call g_value_set_double(p_val, 3.14_c_double)
    if (g_value_get_double(p_val) /= 3.14_c_double) then
      print '(A)', "Problem!"
      errors = errors + 1
    end if

    print '(A)', ">> g_value_set_pointer(), g_value_get_pointer()"
    ! Changing the type of the GValue:
    call g_value_unset(p_val)
    p_val = g_value_init(p_val, G_TYPE_POINTER)

    call g_value_set_pointer(p_val, c_loc(val))
    p_val2 = g_value_get_pointer(p_val)
    ! FIXME: the following lines compiles with Intel ifx but causes an internal
    ! error with GFortran 14.2.0:
!    if (.not.c_associated(p_val2, c_loc(val))) then
!      print '(A)', "Problem!"
!      errors = errors + 1
!    end if

  end function test_gvalue_routines


  integer function test_gvalue_more() result(errors)
    use g, only: g_value_set_int64, g_value_get_int64, &
               & g_value_set_string, g_value_get_string
    type(gvalue), target :: val
    type(c_ptr) :: p_val, p_str
    character(:), allocatable :: str

    errors = 0
    ! gint64 GValue:
    p_val = c_loc(val)
    p_val = g_value_init(p_val, G_TYPE_INT64)
    call g_value_set_int64(p_val, -1234567890123_c_int64_t)
    if (g_value_get_int64(p_val) /= -1234567890123_c_int64_t) then
      print '(A)', "ERROR g_value_get_int64"
      errors = errors + 1
    end if
    call g_value_unset(p_val)

    ! string GValue, converted with c_f_string_copy_alloc:
    p_val = g_value_init(p_val, G_TYPE_STRING)
    call g_value_set_string(p_val, "gtk-fortran"//c_null_char)
    p_str = g_value_get_string(p_val)
    if (.not. c_associated(p_str)) then
      print '(A)', "ERROR g_value_get_string returned NULL"
      errors = errors + 1
    else
      call c_f_string_copy_alloc(p_str, str)
      if (str /= "gtk-fortran") then
        print '(A)', "ERROR g_value_get_string:", str
        errors = errors + 1
      end if
    end if
    call g_value_unset(p_val)
  end function test_gvalue_more


  integer function test_logical_conversions() result(errors)
    logical :: l
    logical(1) :: l1

    errors = 0
    ! c_f_logical: any gboolean different of FALSE must be true:
    if (c_f_logical(TRUE) .neqv. .true.) then
      print '(A)', "ERROR c_f_logical (TRUE)"
      errors = errors + 1
    end if
    if (c_f_logical(FALSE) .neqv. .false.) then
      print '(A)', "ERROR c_f_logical (FALSE)"
      errors = errors + 1
    end if
    if ((c_f_logical(1_c_int) .neqv. .true.) .or. (c_f_logical(-1_c_int) .neqv. .true.)) then
      print '(A)', "ERROR c_f_logical (non zero)"
      errors = errors + 1
    end if

    ! Round trips with the generic f_c_logical:
    if ((f_c_logical(.true.) /= TRUE) .or. (f_c_logical(.false.) /= FALSE)) then
      print '(A)', "ERROR f_c_logical4"
      errors = errors + 1
    end if
    l = c_f_logical(f_c_logical(.true.))
    if (.not. l) then
      print '(A)', "ERROR f_c_logical round trip"
      errors = errors + 1
    end if
    l1 = .true.
    if (f_c_logical(l1) /= TRUE) then
      print '(A)', "ERROR f_c_logical1"
      errors = errors + 1
    end if
  end function test_logical_conversions


  integer function test_copy_file() result(errors)
    integer :: unit, io
    character(len=256) :: line
    character(*), parameter :: source = "tests_gtk_sup_input.tmp"
    character(*), parameter :: destination = "tests_gtk_sup_copy.tmp"

    errors = 0
    open(newunit=unit, file=source, status="replace", action="write")
    write(unit, '(A)') "first line"
    write(unit, '(A)') "second line"
    close(unit)

    call copy_file(source, destination)

    open(newunit=unit, file=destination, status="old", action="read")
    read(unit, '(A)', iostat=io) line
    if ((io /= 0) .or. (trim(line) /= "first line")) then
      print '(A)', "ERROR copy_file: first line"
      errors = errors + 1
    end if
    read(unit, '(A)', iostat=io) line
    if ((io /= 0) .or. (trim(line) /= "second line")) then
      print '(A)', "ERROR copy_file: second line"
      errors = errors + 1
    end if
    read(unit, '(A)', iostat=io) line
    if (io == 0) then
      print '(A)', "ERROR copy_file: too many lines"
      errors = errors + 1
    end if
    close(unit, status="delete")

    ! Remove the source file:
    open(newunit=unit, file=source, status="old", action="read")
    close(unit, status="delete")
  end function test_copy_file


  subroutine run_test(name, test, errors)
    character(len=*), intent(in) :: name
    interface
      integer function test()
      end function
    end interface
    integer, intent(inout) :: errors
    integer :: e

    e = test()

    if (e == 0) then
      print '(2A)', "OK   ", name//"()"
    else
      print '(I0,2A)', e, " error(s) in ", name//"()"
      errors = errors + e
    end if
  end subroutine
end module tests_gtk_sup_module


program tests_gtk_sup
  use tests_gtk_sup_module

  implicit none
  integer :: errors = 0

  print '(A)', "Testing gtk_sup functions:"

  call run_test("test_gtype_constants",            test_gtype_constants,            errors)
  call run_test("test_gerror",                     test_gerror,                     errors)
  call run_test("test_types_and_clear",            test_types_and_clear,            errors)
  call run_test("test_c_f_string_chars_ptr",       test_c_f_string_chars_ptr,       errors)
  call run_test("test_convert_c_string",           test_convert_c_string,           errors)
  call run_test("test_convert_f_string",           test_convert_f_string,           errors)
  call run_test("test_string_conversion_routines", test_string_conversion_routines, errors)
  call run_test("test_date_routines",              test_date_routines,              errors)
  call run_test("test_date_and_os",                test_date_and_os,                errors)
  call run_test("test_gvalue_routines",            test_gvalue_routines,            errors)
  call run_test("test_gvalue_more",                test_gvalue_more,                errors)
  call run_test("test_logical_conversions",        test_logical_conversions,        errors)
  call run_test("test_copy_file",                  test_copy_file,                  errors)

  print *
  if (errors == 0) then
    print '(A)', "No error"
  else
    print '(I0, A)', errors, " errors"
    error stop 1
  end if
end program tests_gtk_sup
