-- Seed: 7446732310699490428,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity ffmuqxilz is
  port (mcmvzdi : in std_logic_vector(4 downto 4));
end ffmuqxilz;

architecture efx of ffmuqxilz is
  
begin
  
end efx;

entity ngoaucv is
  port (sd : linkage integer; xaffadzp : inout integer);
end ngoaucv;

library ieee;
use ieee.std_logic_1164.all;

architecture lnqzzki of ngoaucv is
  signal hwjpiij : std_logic_vector(4 downto 4);
  signal umwiho : std_logic_vector(4 downto 4);
  signal mpvgjjuig : std_logic_vector(4 downto 4);
begin
  ylf : entity work.ffmuqxilz
    port map (mcmvzdi => mpvgjjuig);
  ik : entity work.ffmuqxilz
    port map (mcmvzdi => umwiho);
  eluz : entity work.ffmuqxilz
    port map (mcmvzdi => hwjpiij);
  
  -- Single-driven assignments
  xaffadzp <= 1;
  
  -- Multi-driven assignments
  umwiho <= mpvgjjuig;
  umwiho <= "Z";
  umwiho <= mpvgjjuig;
end lnqzzki;



-- Seed after: 2534492257173168229,4483133019030050441
