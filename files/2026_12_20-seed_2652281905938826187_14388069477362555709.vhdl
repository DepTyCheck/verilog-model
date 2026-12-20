-- Seed: 2652281905938826187,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity qbtncosy is
  port (reu : inout std_logic_vector(0 to 2); uzmnxjb : buffer std_logic);
end qbtncosy;

architecture oelaivtixg of qbtncosy is
  
begin
  -- Multi-driven assignments
  uzmnxjb <= '-';
end oelaivtixg;

entity grbdpepel is
  port (cxvyojebw : linkage integer; zvltac : in time);
end grbdpepel;

library ieee;
use ieee.std_logic_1164.all;

architecture rhupzoyjv of grbdpepel is
  signal kx : std_logic_vector(0 to 2);
  signal mebzfylt : std_logic_vector(0 to 2);
  signal rpanys : std_logic;
  signal xwxolz : std_logic_vector(0 to 2);
begin
  wf : entity work.qbtncosy
    port map (reu => xwxolz, uzmnxjb => rpanys);
  u : entity work.qbtncosy
    port map (reu => mebzfylt, uzmnxjb => rpanys);
  ngj : entity work.qbtncosy
    port map (reu => kx, uzmnxjb => rpanys);
  
  -- Multi-driven assignments
  xwxolz <= mebzfylt;
  mebzfylt <= "WHH";
  mebzfylt <= xwxolz;
  kx <= ('1', '-', 'Z');
end rhupzoyjv;

library ieee;
use ieee.std_logic_1164.all;

entity svqgko is
  port (nzvjyvb : buffer real; pqwlwi : inout real; nzvxlzat : linkage std_logic);
end svqgko;

library ieee;
use ieee.std_logic_1164.all;

architecture hetonvjyut of svqgko is
  signal akylm : std_logic_vector(0 to 2);
  signal wkzedn : std_logic;
  signal bash : std_logic_vector(0 to 2);
begin
  gaw : entity work.qbtncosy
    port map (reu => bash, uzmnxjb => wkzedn);
  ydchqzu : entity work.qbtncosy
    port map (reu => akylm, uzmnxjb => wkzedn);
  vthsh : entity work.qbtncosy
    port map (reu => bash, uzmnxjb => wkzedn);
  
  -- Single-driven assignments
  nzvjyvb <= 1.00243;
  pqwlwi <= 1_4_2.123;
end hetonvjyut;

library ieee;
use ieee.std_logic_1164.all;

entity ejeg is
  port (pepeskpzyr : inout real; nrlve : inout std_logic_vector(0 downto 3); nv : in integer);
end ejeg;

library ieee;
use ieee.std_logic_1164.all;

architecture ggcbeunl of ejeg is
  signal zxorchi : std_logic;
  signal nqr : std_logic_vector(0 to 2);
begin
  hc : entity work.qbtncosy
    port map (reu => nqr, uzmnxjb => zxorchi);
  
  -- Single-driven assignments
  pepeskpzyr <= pepeskpzyr;
  
  -- Multi-driven assignments
  nrlve <= (others => '0');
  nqr <= ('U', 'H', '0');
  nrlve <= (others => '0');
  zxorchi <= zxorchi;
end ggcbeunl;



-- Seed after: 1582496469129837806,14388069477362555709
