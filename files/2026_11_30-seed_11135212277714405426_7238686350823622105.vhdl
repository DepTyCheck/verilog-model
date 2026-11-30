-- Seed: 11135212277714405426,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity lyt is
  port (oc : out std_logic_vector(3 downto 4); dh : linkage bit; dpig : in boolean; wtvec : inout std_logic_vector(1 to 1));
end lyt;

architecture opsalhlk of lyt is
  
begin
  -- Multi-driven assignments
  wtvec <= (others => '1');
  wtvec <= wtvec;
  oc <= oc;
  wtvec <= "W";
end opsalhlk;



-- Seed after: 10290412339135217393,7238686350823622105
