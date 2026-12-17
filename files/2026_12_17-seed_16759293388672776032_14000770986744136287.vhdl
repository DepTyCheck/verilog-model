-- Seed: 16759293388672776032,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity xto is
  port (gpx : buffer std_logic; q : in time_vector(0 to 0));
end xto;

architecture mvszkobri of xto is
  
begin
  -- Multi-driven assignments
  gpx <= gpx;
  gpx <= gpx;
  gpx <= '0';
  gpx <= gpx;
end mvszkobri;

entity oabcogba is
  port (vkroesatyu : out integer; prcvk : out integer);
end oabcogba;

library ieee;
use ieee.std_logic_1164.all;

architecture fchmc of oabcogba is
  signal d : time_vector(0 to 0);
  signal lfyfwcsoul : std_logic;
  signal oo : time_vector(0 to 0);
  signal kzzdhm : time_vector(0 to 0);
  signal ssyhy : time_vector(0 to 0);
  signal hvzhljayx : std_logic;
begin
  yfyafarcl : entity work.xto
    port map (gpx => hvzhljayx, q => ssyhy);
  vebhauvtb : entity work.xto
    port map (gpx => hvzhljayx, q => kzzdhm);
  m : entity work.xto
    port map (gpx => hvzhljayx, q => oo);
  tea : entity work.xto
    port map (gpx => lfyfwcsoul, q => d);
  
  -- Single-driven assignments
  ssyhy <= (others => 2#0# fs);
  
  -- Multi-driven assignments
  hvzhljayx <= hvzhljayx;
  hvzhljayx <= 'L';
  hvzhljayx <= 'H';
  lfyfwcsoul <= 'X';
end fchmc;



-- Seed after: 10225418776236095456,14000770986744136287
