!> \file mo_xor4096.f90
!> \copydoc mo_xor4096

!> \brief Deprecated compatibility access to time-based RNG seeding.
!> \details New code should import get_timeseed directly from mo_rng.
!> \authors CHS Developers
!> \date Aug 2026
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_statistics
module mo_xor4096

  use mo_rng, only : get_timeseed

  implicit none

  private

  public :: get_timeseed

end module mo_xor4096
