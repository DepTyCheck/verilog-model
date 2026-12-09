-- Seed: 12723267233500941735,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity ypyrsdj is
  port (ych : in std_logic; meuftn : linkage std_logic; byxjykgdyw : inout integer_vector(0 to 3); waqajzdt : buffer bit);
end ypyrsdj;

architecture nfpzynns of ypyrsdj is
  
begin
  -- Single-driven assignments
  waqajzdt <= '1';
  byxjykgdyw <= (16#9_9_5#, 16#8FD#, 4_3_3_2, 2#0_0#);
end nfpzynns;

library ieee;
use ieee.std_logic_1164.all;

entity aqyafwtk is
  port (olyh : inout std_logic_vector(0 downto 2); qf : linkage time; aj : buffer boolean);
end aqyafwtk;

library ieee;
use ieee.std_logic_1164.all;

architecture zn of aqyafwtk is
  signal dgv : bit;
  signal ujy : integer_vector(0 to 3);
  signal hnfu : std_logic;
  signal kffxu : bit;
  signal yu : integer_vector(0 to 3);
  signal akmeo : std_logic;
begin
  jittpj : entity work.ypyrsdj
    port map (ych => akmeo, meuftn => akmeo, byxjykgdyw => yu, waqajzdt => kffxu);
  wmcvf : entity work.ypyrsdj
    port map (ych => hnfu, meuftn => akmeo, byxjykgdyw => ujy, waqajzdt => dgv);
  
  -- Single-driven assignments
  aj <= TRUE;
  
  -- Multi-driven assignments
  hnfu <= 'U';
  olyh <= (others => '0');
end zn;



-- Seed after: 2444331130271767713,9418493097342925883
