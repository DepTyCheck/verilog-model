-- Seed: 17994250883143004311,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity pwtsiw is
  port (fc : out std_logic; daducwi : out character);
end pwtsiw;

architecture q of pwtsiw is
  
begin
  -- Single-driven assignments
  daducwi <= daducwi;
  
  -- Multi-driven assignments
  fc <= '1';
  fc <= 'X';
  fc <= fc;
  fc <= fc;
end q;



-- Seed after: 16929045522150399661,13336116871805595947
