-- Seed: 10015303281960285320,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity dals is
  port (vb : inout time; z : inout std_logic_vector(1 to 2); uwtc : out std_logic);
end dals;

architecture bnkpxublqe of dals is
  
begin
  -- Single-driven assignments
  vb <= 8#014# us;
  
  -- Multi-driven assignments
  uwtc <= 'X';
  uwtc <= uwtc;
end bnkpxublqe;



-- Seed after: 13148958346641696744,9418493097342925883
