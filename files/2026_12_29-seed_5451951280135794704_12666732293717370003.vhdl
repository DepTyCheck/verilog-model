-- Seed: 5451951280135794704,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity nb is
  port (s : buffer std_logic_vector(4 downto 0));
end nb;

architecture u of nb is
  
begin
  -- Multi-driven assignments
  s <= ('-', '-', '-', '0', '-');
  s <= s;
end u;



-- Seed after: 13919134612335021335,12666732293717370003
