-- Seed: 10789099824617925495,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity drpqoqd is
  port (pvjl : inout std_logic_vector(3 to 3); l : linkage std_logic_vector(3 to 2); iajxv : buffer std_logic_vector(3 downto 1));
end drpqoqd;

architecture k of drpqoqd is
  
begin
  
end k;

entity wjvlykidxl is
  port (ulnde : inout time);
end wjvlykidxl;

library ieee;
use ieee.std_logic_1164.all;

architecture wchnegi of wjvlykidxl is
  signal tsub : std_logic_vector(3 downto 1);
  signal owwqzalrd : std_logic_vector(3 downto 1);
  signal jgenr : std_logic_vector(3 downto 1);
  signal t : std_logic_vector(3 to 2);
  signal fnjpuawv : std_logic_vector(3 to 3);
begin
  etwrg : entity work.drpqoqd
    port map (pvjl => fnjpuawv, l => t, iajxv => jgenr);
  hums : entity work.drpqoqd
    port map (pvjl => fnjpuawv, l => t, iajxv => owwqzalrd);
  fclueqa : entity work.drpqoqd
    port map (pvjl => fnjpuawv, l => t, iajxv => tsub);
  
  -- Multi-driven assignments
  fnjpuawv <= (others => '1');
end wchnegi;

library ieee;
use ieee.std_logic_1164.all;

entity ybpgktr is
  port (uhsvo : in std_logic_vector(0 to 4));
end ybpgktr;

library ieee;
use ieee.std_logic_1164.all;

architecture z of ybpgktr is
  signal blczj : std_logic_vector(3 downto 1);
  signal r : std_logic_vector(3 to 3);
  signal lyqzwsigib : std_logic_vector(3 downto 1);
  signal df : std_logic_vector(3 to 2);
  signal liy : std_logic_vector(3 to 3);
  signal dkafs : time;
  signal fdxdmnaaor : std_logic_vector(3 downto 1);
  signal kbseyogu : std_logic_vector(3 to 2);
  signal y : std_logic_vector(3 to 3);
begin
  ujpwyrav : entity work.drpqoqd
    port map (pvjl => y, l => kbseyogu, iajxv => fdxdmnaaor);
  swwzebnt : entity work.wjvlykidxl
    port map (ulnde => dkafs);
  kvqibzyiyk : entity work.drpqoqd
    port map (pvjl => liy, l => df, iajxv => lyqzwsigib);
  hlmnjwlgy : entity work.drpqoqd
    port map (pvjl => r, l => kbseyogu, iajxv => blczj);
end z;



-- Seed after: 12288654101948673837,17697310114287463407
