-- Seed: 500319055889190870,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity hclwb is
  port (yrz : inout integer_vector(1 downto 2); ti : linkage std_logic; jepdjriqtu : out std_logic_vector(4 to 0));
end hclwb;

architecture baajbn of hclwb is
  
begin
  -- Single-driven assignments
  yrz <= (others => 0);
end baajbn;

library ieee;
use ieee.std_logic_1164.all;

entity umrj is
  port (plaigqt : linkage boolean_vector(0 downto 2); rjbmcng : buffer time; z : out real_vector(4 downto 4); djwummjj : buffer std_logic);
end umrj;

library ieee;
use ieee.std_logic_1164.all;

architecture bvwlq of umrj is
  signal pq : std_logic_vector(4 to 0);
  signal prwnzr : std_logic;
  signal jjykyzrii : integer_vector(1 downto 2);
begin
  s : entity work.hclwb
    port map (yrz => jjykyzrii, ti => prwnzr, jepdjriqtu => pq);
  
  -- Single-driven assignments
  rjbmcng <= rjbmcng;
  z <= (others => 2#001.1_1_1_0#);
  
  -- Multi-driven assignments
  djwummjj <= djwummjj;
  djwummjj <= 'U';
end bvwlq;

entity dk is
  port (pwyw : out time);
end dk;

library ieee;
use ieee.std_logic_1164.all;

architecture zyzsaexdjj of dk is
  signal f : std_logic_vector(4 to 0);
  signal cdsez : std_logic;
  signal e : integer_vector(1 downto 2);
begin
  nw : entity work.hclwb
    port map (yrz => e, ti => cdsez, jepdjriqtu => f);
  
  -- Single-driven assignments
  pwyw <= pwyw;
  
  -- Multi-driven assignments
  f <= "";
  f <= "";
end zyzsaexdjj;

library ieee;
use ieee.std_logic_1164.all;

entity tys is
  port (bj : buffer std_logic; oqsndx : out real);
end tys;

architecture irzaojxuqo of tys is
  signal j : real_vector(4 downto 4);
  signal jwsrxwpko : time;
  signal dvz : boolean_vector(0 downto 2);
begin
  yonak : entity work.umrj
    port map (plaigqt => dvz, rjbmcng => jwsrxwpko, z => j, djwummjj => bj);
  
  -- Single-driven assignments
  oqsndx <= oqsndx;
end irzaojxuqo;



-- Seed after: 17254315878644803448,14388069477362555709
