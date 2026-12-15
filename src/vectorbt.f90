!> fvectorbt: a translation of vectorbt (https://github.com/polakowo/vectorbt,
!> Copyright (c) 2017-2026 Oleg Polakow, Apache 2.0 with Commons Clause) to Fortran.
!> `use vectorbt` gives access to everything.
module vectorbt
use vbt_base
use vbt_generic
use vbt_indicators
use vbt_signals
use vbt_returns
use vbt_orders
use vbt_simulation
use vbt_portfolio
implicit none
public
end module vectorbt
