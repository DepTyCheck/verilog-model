-- Seed: 5855557352635159911,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity cbsb is
  port (zz : inout std_logic_vector(1 to 4); bicmoc : inout std_logic_vector(3 to 0));
end cbsb;

architecture k of cbsb is
  
begin
  -- Multi-driven assignments
  bicmoc <= "";
  bicmoc <= (others => '0');
  bicmoc <= bicmoc;
  bicmoc <= bicmoc;
end k;

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (ww : buffer std_logic);
end i;

library ieee;
use ieee.std_logic_1164.all;

architecture men of i is
  signal jokfpgq : std_logic_vector(1 to 4);
  signal tfim : std_logic_vector(3 to 0);
  signal u : std_logic_vector(1 to 4);
begin
  mjumby : entity work.cbsb
    port map (zz => u, bicmoc => tfim);
  vh : entity work.cbsb
    port map (zz => jokfpgq, bicmoc => tfim);
  
  -- Multi-driven assignments
  ww <= 'X';
  ww <= 'X';
end men;



-- Seed after: 2208208124103046559,15087613411792430773
