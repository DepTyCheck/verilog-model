-- Seed: 14626058995916917697,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity tofmenjl is
  port (qprsic : buffer std_logic_vector(4 downto 2));
end tofmenjl;

architecture nxhc of tofmenjl is
  
begin
  -- Multi-driven assignments
  qprsic <= "WHW";
  qprsic <= ('W', 'H', 'H');
  qprsic <= ('W', 'L', '1');
  qprsic <= ('Z', 'H', 'X');
end nxhc;



-- Seed after: 5670948478682037643,15332573895350793837
