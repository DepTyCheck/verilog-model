-- Seed: 17260232523771874399,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity lvsbkdp is
  port (vgt : in std_logic_vector(2 to 4); rnadin : in integer);
end lvsbkdp;

architecture jycy of lvsbkdp is
  
begin
  
end jycy;

library ieee;
use ieee.std_logic_1164.all;

entity lyasblyx is
  port (nytwuwir : inout std_logic);
end lyasblyx;

library ieee;
use ieee.std_logic_1164.all;

architecture ubp of lyasblyx is
  signal nhnx : integer;
  signal hro : integer;
  signal za : std_logic_vector(2 to 4);
begin
  qj : entity work.lvsbkdp
    port map (vgt => za, rnadin => hro);
  bz : entity work.lvsbkdp
    port map (vgt => za, rnadin => nhnx);
  
  -- Single-driven assignments
  hro <= 23;
  nhnx <= 0;
  
  -- Multi-driven assignments
  nytwuwir <= 'Z';
  za <= za;
  za <= za;
end ubp;

entity k is
  port (htscd : linkage time; ogeuvskqs : in time);
end k;

library ieee;
use ieee.std_logic_1164.all;

architecture vgnfyvz of k is
  signal w : integer;
  signal ap : std_logic_vector(2 to 4);
  signal ijpammox : std_logic;
begin
  aqbo : entity work.lyasblyx
    port map (nytwuwir => ijpammox);
  mgppu : entity work.lvsbkdp
    port map (vgt => ap, rnadin => w);
  
  -- Single-driven assignments
  w <= 8#716#;
  
  -- Multi-driven assignments
  ijpammox <= ijpammox;
  ijpammox <= 'X';
  ijpammox <= 'H';
end vgnfyvz;

library ieee;
use ieee.std_logic_1164.all;

entity kuqae is
  port (rlrizhntg : out real; mfwaw : out real; pl : out severity_level; jws : buffer std_logic);
end kuqae;

architecture qgazmnbxs of kuqae is
  
begin
  -- Single-driven assignments
  pl <= WARNING;
  rlrizhntg <= mfwaw;
  mfwaw <= 2#1_0_0_0_0.1_0_0#;
  
  -- Multi-driven assignments
  jws <= jws;
  jws <= 'X';
  jws <= '-';
end qgazmnbxs;



-- Seed after: 15464105084723896034,14900487057628503029
