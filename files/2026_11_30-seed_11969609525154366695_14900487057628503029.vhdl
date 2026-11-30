-- Seed: 11969609525154366695,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity w is
  port (ss : inout std_logic; dyffpfsvs : inout integer; todib : buffer std_logic_vector(4 downto 2); k : buffer time);
end w;

architecture pctt of w is
  
begin
  -- Single-driven assignments
  k <= k;
  dyffpfsvs <= dyffpfsvs;
  
  -- Multi-driven assignments
  todib <= ('Z', '-', 'U');
end pctt;

library ieee;
use ieee.std_logic_1164.all;

entity tjdb is
  port (lrchx : out std_logic_vector(4 downto 2); jdkxque : out std_logic_vector(3 to 0); kw : out integer);
end tjdb;

library ieee;
use ieee.std_logic_1164.all;

architecture vbht of tjdb is
  signal iadjx : time;
  signal sfikx : std_logic_vector(4 downto 2);
  signal ekknyltl : std_logic;
  signal iydduaxltv : time;
  signal vxlkvjo : std_logic_vector(4 downto 2);
  signal d : integer;
  signal rrtladuzw : std_logic;
  signal nateuzw : time;
  signal szdkwfgji : std_logic_vector(4 downto 2);
  signal mxc : integer;
  signal ugirwt : std_logic;
begin
  sr : entity work.w
    port map (ss => ugirwt, dyffpfsvs => mxc, todib => szdkwfgji, k => nateuzw);
  zoqdtqi : entity work.w
    port map (ss => rrtladuzw, dyffpfsvs => d, todib => vxlkvjo, k => iydduaxltv);
  kpdumjcso : entity work.w
    port map (ss => ekknyltl, dyffpfsvs => kw, todib => sfikx, k => iadjx);
  
  -- Multi-driven assignments
  jdkxque <= (others => '0');
  szdkwfgji <= ('1', 'L', 'X');
  szdkwfgji <= ('U', '-', 'W');
end vbht;



-- Seed after: 6836560057244164134,14900487057628503029
