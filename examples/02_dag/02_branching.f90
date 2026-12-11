!> \file    02_dag/02_branching.f90
!> \copydoc dag_branching
!> \sa \ref 02_dag/02_branching.f90 "Full example with source code"

!> \example 02_dag/02_branching.f90
!> \details \copydoc dag_branching

!> \brief   Example for using the branching DAG representation.
!> \details Demonstrates how to initialize a branching DAG with a downstream
!! linkage array and sort its levels from either leaves or roots.
!> \authors Sebastian Mueller
!> \date    Sep 2025
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
program dag_branching
  use mo_dag, only: branching, order_t
  use mo_kind, only: i8
  implicit none
  type(branching) :: river
  type(order_t) :: order
  integer(i8) :: istat
  integer(i8), parameter :: down(5) = [2_i8, 3_i8, 0_i8, 2_i8, 4_i8]

  call river%init(down)

  call river%levelsort(order, istat, root=.false.)
  call order%sort()
  print '(a,*(1x,i2))', 'Branching DAG leaf based level-sort order: ', order%id

  call river%levelsort(order, istat, root=.true.)
  call order%sort()
  print '(a,*(1x,i2))', 'Branching DAG root based level-sort order: ', order%id
  call river%destroy()
end program dag_branching
