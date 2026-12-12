-- Seed: 8140814071362973979,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity pnovje is
  port (dyg : out std_logic_vector(2 downto 4));
end pnovje;

architecture vjg of pnovje is
  
begin
  -- Multi-driven assignments
  dyg <= dyg;
end vjg;

library ieee;
use ieee.std_logic_1164.all;

entity rb is
  port (cjzcfgsjr : inout std_logic_vector(1 to 4));
end rb;

architecture lwhqjl of rb is
  
begin
  -- Multi-driven assignments
  cjzcfgsjr <= ('L', '0', '1', '-');
  cjzcfgsjr <= cjzcfgsjr;
  cjzcfgsjr <= ('L', '1', '-', 'W');
  cjzcfgsjr <= "1-WZ";
end lwhqjl;

library ieee;
use ieee.std_logic_1164.all;

entity ibeke is
  port (ifnrrhnnhb : buffer std_logic_vector(1 downto 4));
end ibeke;

library ieee;
use ieee.std_logic_1164.all;

architecture jrcpijzim of ibeke is
  signal o : std_logic_vector(2 downto 4);
  signal eelefqbpq : std_logic_vector(1 to 4);
begin
  xloiqdu : entity work.rb
    port map (cjzcfgsjr => eelefqbpq);
  erptzn : entity work.pnovje
    port map (dyg => ifnrrhnnhb);
  lum : entity work.pnovje
    port map (dyg => ifnrrhnnhb);
  wvn : entity work.pnovje
    port map (dyg => o);
  
  -- Multi-driven assignments
  ifnrrhnnhb <= (others => '0');
  eelefqbpq <= eelefqbpq;
  o <= ifnrrhnnhb;
  ifnrrhnnhb <= o;
end jrcpijzim;

entity mkhrk is
  port (ybyv : inout bit_vector(3 downto 3); q : in integer; qkdzz : in bit; mumw : out severity_level);
end mkhrk;

library ieee;
use ieee.std_logic_1164.all;

architecture hrwrw of mkhrk is
  signal vt : std_logic_vector(2 downto 4);
begin
  zq : entity work.pnovje
    port map (dyg => vt);
  ooqhdm : entity work.pnovje
    port map (dyg => vt);
  
  -- Single-driven assignments
  mumw <= mumw;
  ybyv <= (others => '0');
end hrwrw;



-- Seed after: 6698602795225648845,17697310114287463407
