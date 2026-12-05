-- Seed: 13425178890276155078,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity rzys is
  port (dfwgur : buffer std_logic_vector(3 downto 1); ivgrcf : out time_vector(2 downto 2));
end rzys;

architecture d of rzys is
  
begin
  -- Single-driven assignments
  ivgrcf <= (others => 4 sec);
  
  -- Multi-driven assignments
  dfwgur <= "0ZH";
  dfwgur <= "Z1H";
  dfwgur <= dfwgur;
  dfwgur <= "1XL";
end d;



-- Seed after: 16957468990792291958,2367547912866441307
