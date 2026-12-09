-- Seed: 1393345820129457761,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity mvxhawlanc is
  port (imjtp : in time_vector(4 downto 1); j : buffer std_logic);
end mvxhawlanc;

architecture w of mvxhawlanc is
  
begin
  -- Multi-driven assignments
  j <= j;
  j <= 'Z';
  j <= 'W';
  j <= j;
end w;

entity v is
  port (fwggflzg : buffer real; reuddexzz : in bit_vector(4 downto 2));
end v;

architecture edxni of v is
  
begin
  -- Single-driven assignments
  fwggflzg <= 2_1_1_4.33;
end edxni;

library ieee;
use ieee.std_logic_1164.all;

entity by is
  port (dqbjepbegk : in real; wvjd : linkage std_logic);
end by;

library ieee;
use ieee.std_logic_1164.all;

architecture idk of by is
  signal uvna : time_vector(4 downto 1);
  signal yabaqbdv : std_logic;
  signal xo : time_vector(4 downto 1);
begin
  mqqrff : entity work.mvxhawlanc
    port map (imjtp => xo, j => yabaqbdv);
  n : entity work.mvxhawlanc
    port map (imjtp => uvna, j => yabaqbdv);
  
  -- Multi-driven assignments
  yabaqbdv <= yabaqbdv;
  yabaqbdv <= yabaqbdv;
end idk;



-- Seed after: 16279167471436138302,9418493097342925883
