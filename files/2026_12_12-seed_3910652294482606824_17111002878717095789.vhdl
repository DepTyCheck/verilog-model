-- Seed: 3910652294482606824,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity whnvsztev is
  port (wotdc : in std_logic_vector(2 downto 4); iknycniap : out real; ikbrz : out std_logic_vector(3 downto 0));
end whnvsztev;

architecture tnfvddbi of whnvsztev is
  
begin
  -- Single-driven assignments
  iknycniap <= 8#7635.3_7#;
  
  -- Multi-driven assignments
  ikbrz <= ikbrz;
end tnfvddbi;

entity kxzwcb is
  port (kcw : in real_vector(0 downto 0); xpxdfbhff : in integer);
end kxzwcb;

architecture aixlhsfwn of kxzwcb is
  
begin
  
end aixlhsfwn;

entity ci is
  port (dxetp : buffer real; qqrez : out integer; hqkh : buffer integer);
end ci;

library ieee;
use ieee.std_logic_1164.all;

architecture vmzhm of ci is
  signal kfqyphiwo : std_logic_vector(2 downto 4);
  signal khrfhnzh : integer;
  signal rbvqt : real_vector(0 downto 0);
  signal civ : std_logic_vector(3 downto 0);
  signal basfai : real;
  signal gm : std_logic_vector(2 downto 4);
begin
  jw : entity work.whnvsztev
    port map (wotdc => gm, iknycniap => basfai, ikbrz => civ);
  lmcekn : entity work.kxzwcb
    port map (kcw => rbvqt, xpxdfbhff => khrfhnzh);
  jgpi : entity work.whnvsztev
    port map (wotdc => kfqyphiwo, iknycniap => dxetp, ikbrz => civ);
  
  -- Single-driven assignments
  rbvqt <= (others => 12.0_1);
  
  -- Multi-driven assignments
  gm <= (others => '0');
  kfqyphiwo <= (others => '0');
  kfqyphiwo <= gm;
end vmzhm;



-- Seed after: 8066263052826062073,17111002878717095789
