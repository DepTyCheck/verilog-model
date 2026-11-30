-- Seed: 1366753164993099085,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity nyae is
  port (c : in time; qybix : inout std_logic_vector(2 downto 2));
end nyae;

architecture kad of nyae is
  
begin
  -- Multi-driven assignments
  qybix <= qybix;
  qybix <= "H";
end kad;



-- Seed after: 9846139615375519758,7238686350823622105
