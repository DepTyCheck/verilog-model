-- Seed: 14861884975124996493,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity kkpxxn is
  port (kfv : inout std_logic; pgqtx : inout time_vector(0 downto 3); yf : linkage std_logic);
end kkpxxn;

architecture dyyx of kkpxxn is
  
begin
  -- Single-driven assignments
  pgqtx <= (others => 0 ns);
  
  -- Multi-driven assignments
  kfv <= 'W';
end dyyx;

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (f : linkage std_logic_vector(0 to 4));
end i;

architecture lfuvtft of i is
  
begin
  
end lfuvtft;

entity jbywcovfbh is
  port (qxggim : in integer; mtym : out integer);
end jbywcovfbh;

library ieee;
use ieee.std_logic_1164.all;

architecture iftahct of jbywcovfbh is
  signal rgilywqrf : time_vector(0 downto 3);
  signal peexylhc : time_vector(0 downto 3);
  signal vwwpooxfyw : std_logic;
  signal rke : std_logic;
  signal f : time_vector(0 downto 3);
  signal irtdgi : std_logic;
  signal kgyxrpnbt : time_vector(0 downto 3);
  signal noa : std_logic;
begin
  evcvygnjzn : entity work.kkpxxn
    port map (kfv => noa, pgqtx => kgyxrpnbt, yf => noa);
  nxknbim : entity work.kkpxxn
    port map (kfv => irtdgi, pgqtx => f, yf => rke);
  nlku : entity work.kkpxxn
    port map (kfv => vwwpooxfyw, pgqtx => peexylhc, yf => noa);
  ygz : entity work.kkpxxn
    port map (kfv => noa, pgqtx => rgilywqrf, yf => rke);
  
  -- Single-driven assignments
  mtym <= 1_2_2_4_4;
  
  -- Multi-driven assignments
  noa <= 'U';
  vwwpooxfyw <= noa;
  vwwpooxfyw <= 'X';
end iftahct;

library ieee;
use ieee.std_logic_1164.all;

entity wsxl is
  port (kwvjlp : in real; vsfwlahbo : inout std_logic_vector(3 to 1));
end wsxl;

library ieee;
use ieee.std_logic_1164.all;

architecture qbwifhykjm of wsxl is
  signal ixnv : std_logic;
  signal egh : time_vector(0 downto 3);
  signal auvxig : std_logic;
  signal h : integer;
  signal mtbmnscqo : integer;
  signal nzohsxwt : std_logic_vector(0 to 4);
begin
  ginwfu : entity work.i
    port map (f => nzohsxwt);
  kdzjgzsx : entity work.jbywcovfbh
    port map (qxggim => mtbmnscqo, mtym => h);
  slmukgwnca : entity work.kkpxxn
    port map (kfv => auvxig, pgqtx => egh, yf => ixnv);
  
  -- Single-driven assignments
  mtbmnscqo <= h;
  
  -- Multi-driven assignments
  vsfwlahbo <= vsfwlahbo;
  auvxig <= ixnv;
end qbwifhykjm;



-- Seed after: 814169104306918023,11309814752796497745
