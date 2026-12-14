-- Seed: 17185085714501254510,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity ulnpbj is
  port (pt : inout std_logic);
end ulnpbj;

architecture mc of ulnpbj is
  
begin
  -- Multi-driven assignments
  pt <= pt;
  pt <= 'Z';
  pt <= 'U';
  pt <= pt;
end mc;



-- Seed after: 14041635768794586795,6550258720498920545
