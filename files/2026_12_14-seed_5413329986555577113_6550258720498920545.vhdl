-- Seed: 5413329986555577113,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity yzd is
  port (o : inout integer; xahx : buffer std_logic_vector(3 downto 2));
end yzd;

architecture m of yzd is
  
begin
  -- Multi-driven assignments
  xahx <= ('1', 'L');
  xahx <= ('W', 'Z');
  xahx <= xahx;
  xahx <= ('Z', 'L');
end m;

entity t is
  port (yoyz : in real; kk : out boolean; zfwgknbdwq : buffer integer; ecctcvfg : buffer time);
end t;

library ieee;
use ieee.std_logic_1164.all;

architecture bdtqplrqgd of t is
  signal kimwpjn : integer;
  signal bag : integer;
  signal ymqemili : std_logic_vector(3 downto 2);
  signal czfcytrngc : integer;
begin
  nfmgx : entity work.yzd
    port map (o => czfcytrngc, xahx => ymqemili);
  sulfuy : entity work.yzd
    port map (o => bag, xahx => ymqemili);
  hwn : entity work.yzd
    port map (o => zfwgknbdwq, xahx => ymqemili);
  troo : entity work.yzd
    port map (o => kimwpjn, xahx => ymqemili);
  
  -- Single-driven assignments
  kk <= kk;
  ecctcvfg <= 34202.3_3 fs;
  
  -- Multi-driven assignments
  ymqemili <= ymqemili;
  ymqemili <= ymqemili;
  ymqemili <= ymqemili;
end bdtqplrqgd;



-- Seed after: 16313756393806476594,6550258720498920545
