-- Seed: 4389492540768937912,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity usltht is
  port (tf : in severity_level; rge : buffer std_logic_vector(3 downto 0); s : linkage time_vector(2 to 4); e : out std_logic_vector(4 to 4));
end usltht;

architecture i of usltht is
  
begin
  -- Multi-driven assignments
  rge <= "00LU";
  e <= (others => '0');
end i;



-- Seed after: 14029907847388266986,16975599239068076935
