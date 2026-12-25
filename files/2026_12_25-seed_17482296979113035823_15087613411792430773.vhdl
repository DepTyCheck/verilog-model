-- Seed: 17482296979113035823,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity zpl is
  port (taqz : buffer std_logic_vector(0 to 3); g : out severity_level);
end zpl;

architecture d of zpl is
  
begin
  -- Multi-driven assignments
  taqz <= taqz;
  taqz <= taqz;
  taqz <= taqz;
  taqz <= taqz;
end d;



-- Seed after: 14976100985383482231,15087613411792430773
