-- Seed: 15445991103617355738,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity cpirgywh is
  port (bwyqdteutx : linkage std_logic_vector(1 to 3); jfwdvjmf : linkage std_logic_vector(4 downto 4));
end cpirgywh;

architecture vhvfuyq of cpirgywh is
  
begin
  
end vhvfuyq;

entity maiyycsj is
  port (tvngbsgcvk : buffer bit_vector(4 to 0); fcyakurgn : buffer integer; zmwxvj : buffer boolean; bkfocccs : in real);
end maiyycsj;

library ieee;
use ieee.std_logic_1164.all;

architecture cn of maiyycsj is
  signal ynmzvl : std_logic_vector(4 downto 4);
  signal igy : std_logic_vector(1 to 3);
begin
  xwyhzq : entity work.cpirgywh
    port map (bwyqdteutx => igy, jfwdvjmf => ynmzvl);
  
  -- Single-driven assignments
  zmwxvj <= zmwxvj;
  tvngbsgcvk <= tvngbsgcvk;
  fcyakurgn <= 4_3;
  
  -- Multi-driven assignments
  igy <= igy;
end cn;

entity gonakmfxk is
  port (ppg : inout boolean);
end gonakmfxk;

library ieee;
use ieee.std_logic_1164.all;

architecture x of gonakmfxk is
  signal di : std_logic_vector(1 to 3);
  signal yesefa : std_logic_vector(4 downto 4);
  signal ic : std_logic_vector(1 to 3);
  signal ofg : std_logic_vector(4 downto 4);
  signal cdhmg : std_logic_vector(1 to 3);
begin
  jrg : entity work.cpirgywh
    port map (bwyqdteutx => cdhmg, jfwdvjmf => ofg);
  e : entity work.cpirgywh
    port map (bwyqdteutx => ic, jfwdvjmf => yesefa);
  lqdlnvmd : entity work.cpirgywh
    port map (bwyqdteutx => di, jfwdvjmf => ofg);
  
  -- Single-driven assignments
  ppg <= ppg;
  
  -- Multi-driven assignments
  cdhmg <= ic;
  cdhmg <= ('-', 'L', '0');
  cdhmg <= cdhmg;
  ic <= cdhmg;
end x;

entity ngkkzxqjw is
  port (fzbv : linkage severity_level);
end ngkkzxqjw;

architecture ykluo of ngkkzxqjw is
  signal jc : real;
  signal swnwjwdkp : boolean;
  signal wealv : integer;
  signal dvcatt : bit_vector(4 to 0);
begin
  peq : entity work.maiyycsj
    port map (tvngbsgcvk => dvcatt, fcyakurgn => wealv, zmwxvj => swnwjwdkp, bkfocccs => jc);
  
  -- Single-driven assignments
  jc <= jc;
end ykluo;



-- Seed after: 12595774727757229370,5055548114047852695
