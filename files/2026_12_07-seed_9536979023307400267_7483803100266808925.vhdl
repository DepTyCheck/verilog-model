-- Seed: 9536979023307400267,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity ecl is
  port (e : buffer std_logic_vector(0 downto 1));
end ecl;

architecture nf of ecl is
  
begin
  -- Multi-driven assignments
  e <= "";
  e <= "";
  e <= e;
  e <= (others => '0');
end nf;

library ieee;
use ieee.std_logic_1164.all;

entity hkuus is
  port (mqre : inout std_logic);
end hkuus;

library ieee;
use ieee.std_logic_1164.all;

architecture p of hkuus is
  signal ptaph : std_logic_vector(0 downto 1);
begin
  rgnjc : entity work.ecl
    port map (e => ptaph);
  
  -- Multi-driven assignments
  mqre <= '-';
  ptaph <= ptaph;
  mqre <= mqre;
  mqre <= mqre;
end p;



-- Seed after: 13787145028362447055,7483803100266808925
