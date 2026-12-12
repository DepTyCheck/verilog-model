-- Seed: 3848383877135276137,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity ccljwy is
  port (jcr : linkage integer; beypoxeutq : inout std_logic_vector(4 to 3); tdb : buffer std_logic_vector(2 to 1));
end ccljwy;

architecture pqavb of ccljwy is
  
begin
  -- Multi-driven assignments
  tdb <= beypoxeutq;
  tdb <= tdb;
  beypoxeutq <= beypoxeutq;
end pqavb;

entity tgfyelfd is
  port (th : inout boolean; daeh : inout integer; jmvi : in integer_vector(0 downto 1); brkmrskzz : linkage string(3 downto 1));
end tgfyelfd;

architecture jnbqmnf of tgfyelfd is
  
begin
  -- Single-driven assignments
  daeh <= 1_1_2_0;
  th <= FALSE;
end jnbqmnf;

entity mcmsa is
  port (egdtjcgeq : buffer integer);
end mcmsa;

library ieee;
use ieee.std_logic_1164.all;

architecture abukyj of mcmsa is
  signal isfpgdiq : std_logic_vector(4 to 3);
  signal zoaiwahy : std_logic_vector(2 to 1);
  signal xbdjrresa : integer;
begin
  g : entity work.ccljwy
    port map (jcr => xbdjrresa, beypoxeutq => zoaiwahy, tdb => zoaiwahy);
  wv : entity work.ccljwy
    port map (jcr => egdtjcgeq, beypoxeutq => isfpgdiq, tdb => zoaiwahy);
  
  -- Multi-driven assignments
  zoaiwahy <= (others => '0');
  zoaiwahy <= zoaiwahy;
end abukyj;



-- Seed after: 17895668226687099904,17111002878717095789
