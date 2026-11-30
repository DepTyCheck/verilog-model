-- Seed: 16196210217274717887,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity pac is
  port (seubrm : buffer std_logic_vector(2 to 4); dep : out integer; u : in integer; enges : linkage integer);
end pac;

architecture wm of pac is
  
begin
  -- Single-driven assignments
  dep <= u;
  
  -- Multi-driven assignments
  seubrm <= ('0', 'Z', '-');
  seubrm <= seubrm;
end wm;



-- Seed after: 4633549969952183689,7238686350823622105
