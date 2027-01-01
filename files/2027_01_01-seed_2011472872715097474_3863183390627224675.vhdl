-- Seed: 2011472872715097474,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity azsylbsme is
  port (v : linkage integer; abgunwun : out character; lqnrpr : linkage character; fwfe : in std_logic_vector(0 downto 2));
end azsylbsme;

architecture upehhgiab of azsylbsme is
  
begin
  -- Single-driven assignments
  abgunwun <= 'o';
end upehhgiab;

library ieee;
use ieee.std_logic_1164.all;

entity kqyxawlu is
  port (a : linkage std_logic);
end kqyxawlu;

library ieee;
use ieee.std_logic_1164.all;

architecture wozkbf of kqyxawlu is
  signal yvsfatbmx : std_logic_vector(0 downto 2);
  signal wtafmyupe : character;
  signal avjxp : character;
  signal bb : integer;
begin
  d : entity work.azsylbsme
    port map (v => bb, abgunwun => avjxp, lqnrpr => wtafmyupe, fwfe => yvsfatbmx);
  
  -- Multi-driven assignments
  yvsfatbmx <= (others => '0');
  yvsfatbmx <= yvsfatbmx;
  yvsfatbmx <= yvsfatbmx;
  yvsfatbmx <= (others => '0');
end wozkbf;



-- Seed after: 4958629242197654085,3863183390627224675
