-- Seed: 3732983779151503681,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity dapd is
  port (fxnprvlayk : inout time; z : out time; lkgnwzu : inout time; bnels : buffer std_logic_vector(4 to 3));
end dapd;

architecture lvb of dapd is
  
begin
  -- Multi-driven assignments
  bnels <= (others => '0');
  bnels <= bnels;
end lvb;



-- Seed after: 1810195954869260969,2259663154338362583
