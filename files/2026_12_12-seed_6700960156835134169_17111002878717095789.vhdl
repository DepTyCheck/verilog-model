-- Seed: 6700960156835134169,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity mttdxwymky is
  port (yd : buffer std_logic; ood : inout std_logic_vector(3 downto 4); mm : in boolean; diquews : out std_logic);
end mttdxwymky;

architecture crfatiqsz of mttdxwymky is
  
begin
  -- Multi-driven assignments
  yd <= 'W';
  diquews <= 'U';
  diquews <= diquews;
  diquews <= diquews;
end crfatiqsz;

library ieee;
use ieee.std_logic_1164.all;

entity cfcwgbr is
  port (zvv : inout integer_vector(3 downto 3); xl : linkage real; qwjwgl : inout std_logic);
end cfcwgbr;

library ieee;
use ieee.std_logic_1164.all;

architecture j of cfcwgbr is
  signal ijxmskwsmq : std_logic_vector(3 downto 4);
  signal utkrdy : std_logic;
  signal qxd : boolean;
  signal hnviv : std_logic_vector(3 downto 4);
  signal dwsacnypa : boolean;
  signal nbtnb : std_logic_vector(3 downto 4);
begin
  p : entity work.mttdxwymky
    port map (yd => qwjwgl, ood => nbtnb, mm => dwsacnypa, diquews => qwjwgl);
  gswdum : entity work.mttdxwymky
    port map (yd => qwjwgl, ood => hnviv, mm => qxd, diquews => qwjwgl);
  bsotwhojn : entity work.mttdxwymky
    port map (yd => utkrdy, ood => ijxmskwsmq, mm => dwsacnypa, diquews => utkrdy);
  
  -- Single-driven assignments
  zvv <= (others => 2_4_4);
  qxd <= TRUE;
  dwsacnypa <= TRUE;
  
  -- Multi-driven assignments
  qwjwgl <= qwjwgl;
  qwjwgl <= qwjwgl;
end j;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (dtlaygxb : inout std_logic; fujytmsef : inout integer);
end t;

library ieee;
use ieee.std_logic_1164.all;

architecture mw of t is
  signal uqrkoj : boolean;
  signal uqbbhjym : boolean;
  signal wiwnavct : std_logic_vector(3 downto 4);
  signal wshqjqbx : std_logic;
  signal mzptdgzluy : real;
  signal fdgsgbus : integer_vector(3 downto 3);
begin
  kvifwhl : entity work.cfcwgbr
    port map (zvv => fdgsgbus, xl => mzptdgzluy, qwjwgl => dtlaygxb);
  kulxhev : entity work.mttdxwymky
    port map (yd => wshqjqbx, ood => wiwnavct, mm => uqbbhjym, diquews => dtlaygxb);
  ly : entity work.mttdxwymky
    port map (yd => dtlaygxb, ood => wiwnavct, mm => uqrkoj, diquews => dtlaygxb);
  
  -- Single-driven assignments
  fujytmsef <= 8#2_0_1_7_2#;
  uqrkoj <= TRUE;
  uqbbhjym <= uqbbhjym;
end mw;



-- Seed after: 6458835018450320755,17111002878717095789
