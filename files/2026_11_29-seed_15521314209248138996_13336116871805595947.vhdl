-- Seed: 15521314209248138996,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity vondncs is
  port (gor : in std_logic_vector(4 downto 3); zjykev : out integer; jbp : inout std_logic_vector(3 to 1));
end vondncs;

architecture yrze of vondncs is
  
begin
  -- Single-driven assignments
  zjykev <= 0_3_3_3;
  
  -- Multi-driven assignments
  jbp <= jbp;
  jbp <= (others => '0');
  jbp <= (others => '0');
  jbp <= jbp;
end yrze;

entity aufurkt is
  port (pjdqek : in character);
end aufurkt;

architecture zknnefbfp of aufurkt is
  
begin
  
end zknnefbfp;

library ieee;
use ieee.std_logic_1164.all;

entity olrcl is
  port (rjcppitk : linkage std_logic_vector(2 to 1); xh : buffer std_logic; tyzb : inout bit_vector(2 downto 2));
end olrcl;

library ieee;
use ieee.std_logic_1164.all;

architecture t of olrcl is
  signal g : integer;
  signal uqjyn : std_logic_vector(4 downto 3);
  signal gxdg : std_logic_vector(3 to 1);
  signal pisnmt : integer;
  signal nhlpsu : std_logic_vector(4 downto 3);
  signal zpnxa : character;
begin
  zi : entity work.aufurkt
    port map (pjdqek => zpnxa);
  ptsjx : entity work.aufurkt
    port map (pjdqek => zpnxa);
  vjywf : entity work.vondncs
    port map (gor => nhlpsu, zjykev => pisnmt, jbp => gxdg);
  wlgs : entity work.vondncs
    port map (gor => uqjyn, zjykev => g, jbp => gxdg);
end t;



-- Seed after: 8366052762865299097,13336116871805595947
