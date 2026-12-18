-- Seed: 15699489934489101699,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity dvbfl is
  port (qsnbyyia : out std_logic_vector(1 downto 3); ci : inout std_logic_vector(3 downto 0); yowqaaznn : inout real_vector(0 to 2); gou : buffer bit);
end dvbfl;

architecture s of dvbfl is
  
begin
  -- Single-driven assignments
  gou <= '0';
  yowqaaznn <= (3_1_0_2.4, 414.2_3_3_4_2, 1441.344);
  
  -- Multi-driven assignments
  qsnbyyia <= (others => '0');
  qsnbyyia <= "";
  ci <= ci;
end s;

entity avdp is
  port (o : linkage integer; iwxkwu : inout character);
end avdp;

architecture krjohr of avdp is
  
begin
  -- Single-driven assignments
  iwxkwu <= 's';
end krjohr;

library ieee;
use ieee.std_logic_1164.all;

entity jdrh is
  port (xekjjzb : in std_logic; urb : buffer std_logic; ov : in std_logic; r : buffer std_logic_vector(1 to 1));
end jdrh;

library ieee;
use ieee.std_logic_1164.all;

architecture oqezfo of jdrh is
  signal abxrnxn : bit;
  signal wz : real_vector(0 to 2);
  signal rfqaxzc : std_logic_vector(1 downto 3);
  signal y : bit;
  signal ms : real_vector(0 to 2);
  signal hy : std_logic_vector(1 downto 3);
  signal srgladj : bit;
  signal sohbq : real_vector(0 to 2);
  signal a : std_logic_vector(3 downto 0);
  signal gfzpl : std_logic_vector(1 downto 3);
  signal yvi : character;
  signal ltzyg : integer;
begin
  ptuvfkg : entity work.avdp
    port map (o => ltzyg, iwxkwu => yvi);
  fqoifkohb : entity work.dvbfl
    port map (qsnbyyia => gfzpl, ci => a, yowqaaznn => sohbq, gou => srgladj);
  jywkloeal : entity work.dvbfl
    port map (qsnbyyia => hy, ci => a, yowqaaznn => ms, gou => y);
  xlhmqviriy : entity work.dvbfl
    port map (qsnbyyia => rfqaxzc, ci => a, yowqaaznn => wz, gou => abxrnxn);
  
  -- Multi-driven assignments
  gfzpl <= gfzpl;
end oqezfo;



-- Seed after: 10897521418951319655,11247572906553390835
