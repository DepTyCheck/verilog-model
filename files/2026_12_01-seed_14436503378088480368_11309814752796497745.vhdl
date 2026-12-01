-- Seed: 14436503378088480368,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity btr is
  port (e : inout std_logic; dwck : linkage integer);
end btr;

architecture v of btr is
  
begin
  -- Multi-driven assignments
  e <= e;
  e <= e;
end v;



-- Seed after: 10202572462424161272,11309814752796497745
