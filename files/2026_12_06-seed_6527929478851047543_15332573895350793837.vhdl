-- Seed: 6527929478851047543,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity ldrnkf is
  port (jlvdr : buffer std_logic);
end ldrnkf;

architecture iarg of ldrnkf is
  
begin
  -- Multi-driven assignments
  jlvdr <= jlvdr;
  jlvdr <= 'Z';
  jlvdr <= jlvdr;
end iarg;

library ieee;
use ieee.std_logic_1164.all;

entity aueqabjfv is
  port (pxkpwvyni : in std_logic);
end aueqabjfv;

library ieee;
use ieee.std_logic_1164.all;

architecture m of aueqabjfv is
  signal rnyeqfo : std_logic;
begin
  vvtzvrj : entity work.ldrnkf
    port map (jlvdr => rnyeqfo);
  xqlsocsch : entity work.ldrnkf
    port map (jlvdr => rnyeqfo);
end m;

entity zg is
  port (rjjdnmckp : in bit_vector(0 to 1); ehgwf : in integer; twy : linkage boolean_vector(3 downto 1); qmiaxjsgf : out time);
end zg;

library ieee;
use ieee.std_logic_1164.all;

architecture fkmlhscd of zg is
  signal nveulh : std_logic;
  signal k : std_logic;
begin
  zmtwr : entity work.ldrnkf
    port map (jlvdr => k);
  alj : entity work.ldrnkf
    port map (jlvdr => k);
  kchrjwrrvl : entity work.aueqabjfv
    port map (pxkpwvyni => k);
  a : entity work.ldrnkf
    port map (jlvdr => nveulh);
  
  -- Single-driven assignments
  qmiaxjsgf <= qmiaxjsgf;
  
  -- Multi-driven assignments
  nveulh <= k;
  k <= k;
  k <= 'Z';
end fkmlhscd;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (thldifeyk : out string(3 to 4); iuuosxj : linkage std_logic; pj : inout real; cagmvsuru : inout std_logic_vector(3 downto 1));
end t;

library ieee;
use ieee.std_logic_1164.all;

architecture zn of t is
  signal ebkifylg : time;
  signal yqqzdkdl : boolean_vector(3 downto 1);
  signal inuebg : integer;
  signal scvfslyt : bit_vector(0 to 1);
  signal sqmwxhx : std_logic;
begin
  roeqjkllsu : entity work.aueqabjfv
    port map (pxkpwvyni => sqmwxhx);
  no : entity work.ldrnkf
    port map (jlvdr => sqmwxhx);
  nxlf : entity work.zg
    port map (rjjdnmckp => scvfslyt, ehgwf => inuebg, twy => yqqzdkdl, qmiaxjsgf => ebkifylg);
  
  -- Single-driven assignments
  pj <= pj;
  thldifeyk <= thldifeyk;
  
  -- Multi-driven assignments
  cagmvsuru <= cagmvsuru;
  cagmvsuru <= cagmvsuru;
  cagmvsuru <= ('1', 'Z', 'W');
  cagmvsuru <= cagmvsuru;
end zn;



-- Seed after: 10739622001306907581,15332573895350793837
