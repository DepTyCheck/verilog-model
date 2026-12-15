-- Seed: 9824945608785410571,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity vfhbyle is
  port (ot : linkage std_logic_vector(0 to 1));
end vfhbyle;

architecture diav of vfhbyle is
  
begin
  
end diav;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (bcj : linkage severity_level; tawp : buffer std_logic_vector(4 downto 1); xkgtkczp : inout integer);
end t;

library ieee;
use ieee.std_logic_1164.all;

architecture cdrb of t is
  signal voxjoe : std_logic_vector(0 to 1);
begin
  srjhai : entity work.vfhbyle
    port map (ot => voxjoe);
  bpnzh : entity work.vfhbyle
    port map (ot => voxjoe);
  
  -- Single-driven assignments
  xkgtkczp <= 16#D#;
  
  -- Multi-driven assignments
  tawp <= ('-', 'U', '1', 'L');
  tawp <= tawp;
end cdrb;

library ieee;
use ieee.std_logic_1164.all;

entity gilnriyizd is
  port (llltg : linkage character; csozcix : in time_vector(2 downto 0); bk : inout std_logic_vector(2 downto 0));
end gilnriyizd;

library ieee;
use ieee.std_logic_1164.all;

architecture opsnlt of gilnriyizd is
  signal mvnmgku : integer;
  signal vjruhqxk : std_logic_vector(4 downto 1);
  signal tmpwandp : severity_level;
  signal ve : std_logic_vector(0 to 1);
begin
  kh : entity work.vfhbyle
    port map (ot => ve);
  vqharyzwu : entity work.vfhbyle
    port map (ot => ve);
  mgykiffcz : entity work.t
    port map (bcj => tmpwandp, tawp => vjruhqxk, xkgtkczp => mvnmgku);
  
  -- Multi-driven assignments
  ve <= "0X";
  bk <= bk;
  bk <= bk;
end opsnlt;



-- Seed after: 18024378828129286758,5055548114047852695
