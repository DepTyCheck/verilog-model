-- Seed: 17183787676493771294,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity vxc is
  port (pnab : linkage time; anpt : out time; wae : inout std_logic);
end vxc;

architecture uhsch of vxc is
  
begin
  -- Single-driven assignments
  anpt <= 2#0# ms;
  
  -- Multi-driven assignments
  wae <= wae;
  wae <= 'H';
  wae <= wae;
end uhsch;



-- Seed after: 14904954105157514078,15087613411792430773
