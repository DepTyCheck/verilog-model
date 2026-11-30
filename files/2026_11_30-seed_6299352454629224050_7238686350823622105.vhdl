-- Seed: 6299352454629224050,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity fmqrlx is
  port (eggmcor : buffer time_vector(2 to 4); hs : buffer std_logic);
end fmqrlx;

architecture osfl of fmqrlx is
  
begin
  -- Multi-driven assignments
  hs <= hs;
  hs <= hs;
  hs <= hs;
  hs <= 'L';
end osfl;

entity qupkidlup is
  port (dyud : buffer time_vector(0 downto 2); ohsgsy : inout integer_vector(2 downto 2));
end qupkidlup;

library ieee;
use ieee.std_logic_1164.all;

architecture zb of qupkidlup is
  signal cc : time_vector(2 to 4);
  signal x : std_logic;
  signal vlcey : time_vector(2 to 4);
  signal unbxu : std_logic;
  signal ddeuzqn : time_vector(2 to 4);
  signal jrt : std_logic;
  signal fzqy : time_vector(2 to 4);
begin
  usbpjm : entity work.fmqrlx
    port map (eggmcor => fzqy, hs => jrt);
  p : entity work.fmqrlx
    port map (eggmcor => ddeuzqn, hs => unbxu);
  tuyl : entity work.fmqrlx
    port map (eggmcor => vlcey, hs => x);
  cbi : entity work.fmqrlx
    port map (eggmcor => cc, hs => jrt);
  
  -- Single-driven assignments
  ohsgsy <= ohsgsy;
  dyud <= dyud;
end zb;



-- Seed after: 17952222595421552694,7238686350823622105
