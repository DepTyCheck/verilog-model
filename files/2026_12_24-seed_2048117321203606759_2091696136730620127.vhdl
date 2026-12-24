-- Seed: 2048117321203606759,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity etpwpwbah is
  port (bbfle : buffer std_logic_vector(2 to 4); aydfvldan : in boolean_vector(2 downto 4); kwlvwtqpdu : inout std_logic);
end etpwpwbah;

architecture dvskegycb of etpwpwbah is
  
begin
  -- Multi-driven assignments
  kwlvwtqpdu <= kwlvwtqpdu;
end dvskegycb;

entity mqev is
  port (zmqhqpapt : out real_vector(2 downto 2); ngnmodn : in integer_vector(3 to 1));
end mqev;

library ieee;
use ieee.std_logic_1164.all;

architecture xozq of mqev is
  signal xlbpmeiu : std_logic;
  signal mrc : std_logic;
  signal b : std_logic_vector(2 to 4);
  signal oqx : std_logic;
  signal vhct : boolean_vector(2 downto 4);
  signal quqbst : std_logic_vector(2 to 4);
begin
  m : entity work.etpwpwbah
    port map (bbfle => quqbst, aydfvldan => vhct, kwlvwtqpdu => oqx);
  dwkstobkaj : entity work.etpwpwbah
    port map (bbfle => b, aydfvldan => vhct, kwlvwtqpdu => mrc);
  mcg : entity work.etpwpwbah
    port map (bbfle => quqbst, aydfvldan => vhct, kwlvwtqpdu => xlbpmeiu);
  
  -- Multi-driven assignments
  xlbpmeiu <= mrc;
  oqx <= '1';
  mrc <= oqx;
end xozq;

entity oydfsskw is
  port (xewv : buffer real);
end oydfsskw;

library ieee;
use ieee.std_logic_1164.all;

architecture zwq of oydfsskw is
  signal dsuwvxhiz : std_logic;
  signal nmskcc : boolean_vector(2 downto 4);
  signal evsvgps : std_logic_vector(2 to 4);
  signal y : integer_vector(3 to 1);
  signal mhg : real_vector(2 downto 2);
begin
  zxkln : entity work.mqev
    port map (zmqhqpapt => mhg, ngnmodn => y);
  xwn : entity work.etpwpwbah
    port map (bbfle => evsvgps, aydfvldan => nmskcc, kwlvwtqpdu => dsuwvxhiz);
  
  -- Single-driven assignments
  xewv <= 1_4_1_0_2.311;
  y <= y;
  nmskcc <= (others => TRUE);
  
  -- Multi-driven assignments
  evsvgps <= ('0', 'Z', '0');
end zwq;

entity ggsqbducrv is
  port (blakpamc : buffer severity_level; otllsskin : out integer);
end ggsqbducrv;

library ieee;
use ieee.std_logic_1164.all;

architecture jnpmbalats of ggsqbducrv is
  signal mwxtmo : integer_vector(3 to 1);
  signal o : real_vector(2 downto 2);
  signal neulnjn : std_logic;
  signal lokna : boolean_vector(2 downto 4);
  signal zq : std_logic_vector(2 to 4);
begin
  bemgyxent : entity work.etpwpwbah
    port map (bbfle => zq, aydfvldan => lokna, kwlvwtqpdu => neulnjn);
  bauecoqczn : entity work.mqev
    port map (zmqhqpapt => o, ngnmodn => mwxtmo);
  
  -- Single-driven assignments
  mwxtmo <= (others => 0);
  blakpamc <= blakpamc;
end jnpmbalats;



-- Seed after: 15267317644325708897,2091696136730620127
