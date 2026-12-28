!> The module openacc for a program whose only device is the host. What a program sets it can ask for again.
module fortrt_openacc
  use, intrinsic :: iso_fortran_env, only: int32, int64
  implicit none
  public
  private :: int32, int64, kind_of_device, number_of_device

  integer, parameter :: openacc_version = 201711
  integer, parameter :: acc_device_kind = int32, acc_handle_kind = int32
  integer(acc_device_kind), parameter :: acc_device_none = 0, acc_device_default = 1, acc_device_host = 2, &
    acc_device_not_host = 4, acc_device_nvidia = 5, acc_device_radeon = 8, acc_device_current = -1
  integer(acc_handle_kind), parameter :: acc_async_noval = -1, acc_async_sync = -2
  integer, parameter :: acc_device_property_kind = int32
  integer(acc_device_property_kind), parameter :: acc_property_memory = 1, acc_property_free_memory = 2, &
    acc_property_name = 65537, acc_property_vendor = 65538, acc_property_driver = 65539

  interface acc_async_test
    module procedure acc_async_test_4, acc_async_test_8
  end interface acc_async_test
  interface acc_wait
    module procedure acc_wait_4, acc_wait_8
  end interface acc_wait
  interface acc_wait_async
    module procedure acc_wait_async_4, acc_wait_async_8
  end interface acc_wait_async

  integer(acc_device_kind) :: kind_of_device = acc_device_host
  integer :: number_of_device = 0

contains

  integer function acc_get_num_devices(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    acc_get_num_devices = merge(1, 0, dev_type == acc_device_host .or. dev_type == acc_device_default)
  end function acc_get_num_devices

  subroutine acc_set_device_type(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    kind_of_device = dev_type
  end subroutine acc_set_device_type

  integer(acc_device_kind) function acc_get_device_type()
    acc_get_device_type = kind_of_device
  end function acc_get_device_type

  subroutine acc_set_device_num(dev_num, dev_type)
    integer, intent(in) :: dev_num
    integer(acc_device_kind), intent(in) :: dev_type
    kind_of_device = dev_type
    number_of_device = dev_num
  end subroutine acc_set_device_num

  integer function acc_get_device_num(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    acc_get_device_num = merge(number_of_device, 0, dev_type == kind_of_device)
  end function acc_get_device_num

  subroutine acc_init(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    kind_of_device = dev_type
  end subroutine acc_init

  subroutine acc_shutdown(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    if (kind_of_device == dev_type) kind_of_device = acc_device_host
  end subroutine acc_shutdown

  logical function acc_on_device(dev_type)
    integer(acc_device_kind), intent(in) :: dev_type
    acc_on_device = dev_type == acc_device_host .or. dev_type == acc_device_none
  end function acc_on_device

  ! every operation is complete when the statement behind it begins

  logical function acc_async_test_4(wait_arg)
    integer(int32), intent(in) :: wait_arg
    acc_async_test_4 = wait_arg == wait_arg
  end function acc_async_test_4

  logical function acc_async_test_8(wait_arg)
    integer(int64), intent(in) :: wait_arg
    acc_async_test_8 = wait_arg == wait_arg
  end function acc_async_test_8

  logical function acc_async_test_all()
    acc_async_test_all = .true.
  end function acc_async_test_all

  subroutine acc_wait_4(wait_arg)
    integer(int32), intent(in) :: wait_arg
    if (acc_async_test_4(wait_arg)) return
  end subroutine acc_wait_4

  subroutine acc_wait_8(wait_arg)
    integer(int64), intent(in) :: wait_arg
    if (acc_async_test_8(wait_arg)) return
  end subroutine acc_wait_8

  subroutine acc_wait_async_4(wait_arg, async)
    integer(int32), intent(in) :: wait_arg, async
    if (acc_async_test_4(wait_arg) .and. acc_async_test_4(async)) return
  end subroutine acc_wait_async_4

  subroutine acc_wait_async_8(wait_arg, async)
    integer(int64), intent(in) :: wait_arg, async
    if (acc_async_test_8(wait_arg) .and. acc_async_test_8(async)) return
  end subroutine acc_wait_async_8

  subroutine acc_wait_all()
  end subroutine acc_wait_all

  subroutine acc_wait_all_async(async)
    integer(int32), intent(in) :: async
    call acc_wait_4(async)
  end subroutine acc_wait_all_async

end module fortrt_openacc
