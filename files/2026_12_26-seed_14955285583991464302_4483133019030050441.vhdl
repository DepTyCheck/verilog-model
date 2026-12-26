-- Seed: 14955285583991464302,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (epy : buffer std_logic; d : buffer integer; x : linkage time; tu : in integer);
end t;

architecture qyatkr of t is
  
begin
  -- Single-driven assignments
  d <= tu;
  
  -- Multi-driven assignments
  epy <= '1';
  epy <= 'U';
  epy <= epy;
  epy <= 'U';
end qyatkr;



-- Seed after: 17931980388676597321,4483133019030050441
