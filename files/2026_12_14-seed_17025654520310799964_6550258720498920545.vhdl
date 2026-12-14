-- Seed: 17025654520310799964,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity cbzyrijdcc is
  port (epxxfpmo : linkage std_logic_vector(0 downto 0); piapqd : out time; pn : in std_logic_vector(2 to 4); epvkiykyy : in std_logic);
end cbzyrijdcc;

architecture bel of cbzyrijdcc is
  
begin
  
end bel;

library ieee;
use ieee.std_logic_1164.all;

entity nfw is
  port (wg : linkage std_logic_vector(2 downto 2); cysf : buffer character; m : in time);
end nfw;

library ieee;
use ieee.std_logic_1164.all;

architecture ez of nfw is
  signal o : std_logic_vector(2 to 4);
  signal fv : time;
  signal k : std_logic;
  signal c : time;
  signal bu : std_logic_vector(0 downto 0);
  signal shm : std_logic;
  signal whjjc : std_logic_vector(2 to 4);
  signal qyv : time;
begin
  zigjjma : entity work.cbzyrijdcc
    port map (epxxfpmo => wg, piapqd => qyv, pn => whjjc, epvkiykyy => shm);
  gxscymowo : entity work.cbzyrijdcc
    port map (epxxfpmo => bu, piapqd => c, pn => whjjc, epvkiykyy => k);
  spcjcwxa : entity work.cbzyrijdcc
    port map (epxxfpmo => bu, piapqd => fv, pn => o, epvkiykyy => shm);
  
  -- Multi-driven assignments
  whjjc <= "0Z0";
  whjjc <= "-L0";
end ez;



-- Seed after: 11968441763551078277,6550258720498920545
