-- Seed: 12003209952316029500,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (e : linkage std_logic_vector(4 to 0); rryn : inout time; vmfb : out std_logic_vector(3 to 0); ckt : inout time);
end f;

architecture wwhrdhpxcl of f is
  
begin
  -- Single-driven assignments
  rryn <= ckt;
  ckt <= 1 min;
  
  -- Multi-driven assignments
  vmfb <= (others => '0');
  vmfb <= "";
  vmfb <= vmfb;
end wwhrdhpxcl;



-- Seed after: 10999893799190359430,4483133019030050441
