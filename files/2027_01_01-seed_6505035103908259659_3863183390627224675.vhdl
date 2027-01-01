-- Seed: 6505035103908259659,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity qwu is
  port (mxfbtil : linkage std_logic; durwmytirf : in real_vector(2 to 0));
end qwu;

architecture vnkkejrn of qwu is
  
begin
  
end vnkkejrn;

library ieee;
use ieee.std_logic_1164.all;

entity zgjjme is
  port (ims : inout std_logic_vector(2 downto 4); btob : in real);
end zgjjme;

library ieee;
use ieee.std_logic_1164.all;

architecture nztlsryo of zgjjme is
  signal dwwu : real_vector(2 to 0);
  signal fr : real_vector(2 to 0);
  signal lqcebxjd : std_logic;
begin
  u : entity work.qwu
    port map (mxfbtil => lqcebxjd, durwmytirf => fr);
  mej : entity work.qwu
    port map (mxfbtil => lqcebxjd, durwmytirf => dwwu);
  l : entity work.qwu
    port map (mxfbtil => lqcebxjd, durwmytirf => fr);
  
  -- Single-driven assignments
  dwwu <= (others => 0.0);
  fr <= fr;
  
  -- Multi-driven assignments
  lqcebxjd <= lqcebxjd;
end nztlsryo;



-- Seed after: 14591863679351370923,3863183390627224675
