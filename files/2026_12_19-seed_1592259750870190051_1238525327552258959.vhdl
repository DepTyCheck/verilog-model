-- Seed: 1592259750870190051,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity schvstcev is
  port (s : buffer std_logic; evgibe : inout std_logic);
end schvstcev;

architecture eta of schvstcev is
  
begin
  -- Multi-driven assignments
  evgibe <= '1';
  s <= s;
  evgibe <= 'L';
end eta;



-- Seed after: 1343428863617057610,1238525327552258959
