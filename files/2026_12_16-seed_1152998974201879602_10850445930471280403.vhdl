-- Seed: 1152998974201879602,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity plqgzo is
  port (ikuyld : in std_logic_vector(2 downto 4));
end plqgzo;

architecture kiem of plqgzo is
  
begin
  
end kiem;

entity rfbxdt is
  port (yktxfaoegz : buffer time_vector(4 to 0));
end rfbxdt;

library ieee;
use ieee.std_logic_1164.all;

architecture arwd of rfbxdt is
  signal lcqhn : std_logic_vector(2 downto 4);
begin
  rtvt : entity work.plqgzo
    port map (ikuyld => lcqhn);
  
  -- Multi-driven assignments
  lcqhn <= lcqhn;
end arwd;

library ieee;
use ieee.std_logic_1164.all;

entity envnzfu is
  port (rfcjizr : in std_logic_vector(1 to 4); bdlgm : linkage real; cunjqxsnbq : buffer real);
end envnzfu;

library ieee;
use ieee.std_logic_1164.all;

architecture txgqj of envnzfu is
  signal wiumfgs : std_logic_vector(2 downto 4);
  signal o : std_logic_vector(2 downto 4);
begin
  jaffv : entity work.plqgzo
    port map (ikuyld => o);
  ugksmkdzxk : entity work.plqgzo
    port map (ikuyld => wiumfgs);
  
  -- Single-driven assignments
  cunjqxsnbq <= cunjqxsnbq;
  
  -- Multi-driven assignments
  o <= (others => '0');
  o <= o;
  o <= o;
end txgqj;



-- Seed after: 10393241114057931015,10850445930471280403
