-- Seed: 17727328283802340311,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity eq is
  port (jfyh : buffer std_logic; f : in real_vector(0 downto 3); q : buffer std_logic);
end eq;

architecture ki of eq is
  
begin
  -- Multi-driven assignments
  q <= 'H';
  jfyh <= '-';
end ki;



-- Seed after: 6821483456397090991,6550258720498920545
