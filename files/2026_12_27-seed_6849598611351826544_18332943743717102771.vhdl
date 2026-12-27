-- Seed: 6849598611351826544,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (cl : out std_logic_vector(3 downto 3); ct : out time; jueo : in integer);
end t;

architecture i of t is
  
begin
  -- Single-driven assignments
  ct <= 0_0_4 fs;
end i;

library ieee;
use ieee.std_logic_1164.all;

entity lg is
  port (qtcaessrl : linkage std_logic; ucaa : buffer integer; kyhtb : inout real; zknr : out real);
end lg;

library ieee;
use ieee.std_logic_1164.all;

architecture kizvb of lg is
  signal afywc : time;
  signal xigrtf : std_logic_vector(3 downto 3);
begin
  pq : entity work.t
    port map (cl => xigrtf, ct => afywc, jueo => ucaa);
  
  -- Single-driven assignments
  zknr <= zknr;
  ucaa <= ucaa;
  kyhtb <= 2_0_0_0_4.2;
  
  -- Multi-driven assignments
  xigrtf <= (others => '1');
  xigrtf <= (others => 'L');
end kizvb;

entity hhdvpbk is
  port (c : out time);
end hhdvpbk;

library ieee;
use ieee.std_logic_1164.all;

architecture u of hhdvpbk is
  signal pul : real;
  signal gfzlq : real;
  signal wl : integer;
  signal aydc : std_logic;
begin
  hhlrqxrk : entity work.lg
    port map (qtcaessrl => aydc, ucaa => wl, kyhtb => gfzlq, zknr => pul);
  
  -- Single-driven assignments
  c <= c;
end u;



-- Seed after: 18209858453671687563,18332943743717102771
