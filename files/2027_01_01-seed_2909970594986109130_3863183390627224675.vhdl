-- Seed: 2909970594986109130,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity bhxbzk is
  port (pur : inout std_logic_vector(2 to 3));
end bhxbzk;

architecture farcye of bhxbzk is
  
begin
  -- Multi-driven assignments
  pur <= ('Z', 'X');
  pur <= pur;
end farcye;



-- Seed after: 16812276161631154285,3863183390627224675
