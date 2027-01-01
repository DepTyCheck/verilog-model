-- Seed: 1104422697109933586,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity rm is
  port (wlpdpw : linkage std_logic_vector(1 to 1); pwyaupws : buffer time);
end rm;

architecture synofe of rm is
  
begin
  -- Single-driven assignments
  pwyaupws <= pwyaupws;
end synofe;

entity uwbott is
  port (eiflrmtilc : in integer);
end uwbott;

library ieee;
use ieee.std_logic_1164.all;

architecture ufvpufogg of uwbott is
  signal xnj : time;
  signal sssdw : std_logic_vector(1 to 1);
  signal bcybietye : time;
  signal az : std_logic_vector(1 to 1);
begin
  rcz : entity work.rm
    port map (wlpdpw => az, pwyaupws => bcybietye);
  jixrpawyjh : entity work.rm
    port map (wlpdpw => sssdw, pwyaupws => xnj);
  
  -- Multi-driven assignments
  sssdw <= az;
  sssdw <= sssdw;
  az <= (others => 'Z');
  az <= (others => 'W');
end ufvpufogg;

entity ie is
  port (jbejjspqrj : out integer; ybpqpuioo : in real; uuwor : in integer);
end ie;

library ieee;
use ieee.std_logic_1164.all;

architecture fvosye of ie is
  signal wxnhzq : time;
  signal qcsbntkv : std_logic_vector(1 to 1);
begin
  dspfhalpy : entity work.uwbott
    port map (eiflrmtilc => jbejjspqrj);
  no : entity work.rm
    port map (wlpdpw => qcsbntkv, pwyaupws => wxnhzq);
  
  -- Single-driven assignments
  jbejjspqrj <= uuwor;
  
  -- Multi-driven assignments
  qcsbntkv <= "L";
end fvosye;

library ieee;
use ieee.std_logic_1164.all;

entity gf is
  port (xffvo : inout real_vector(1 downto 4); f : inout std_logic; qgwhxy : in std_logic_vector(1 downto 1); owkeuglvl : inout std_logic);
end gf;

library ieee;
use ieee.std_logic_1164.all;

architecture xylef of gf is
  signal a : time;
  signal tkqxxaj : time;
  signal fylfz : std_logic_vector(1 to 1);
  signal zceainlmyw : time;
begin
  ig : entity work.rm
    port map (wlpdpw => qgwhxy, pwyaupws => zceainlmyw);
  tgmuck : entity work.rm
    port map (wlpdpw => fylfz, pwyaupws => tkqxxaj);
  nplv : entity work.rm
    port map (wlpdpw => fylfz, pwyaupws => a);
  
  -- Single-driven assignments
  xffvo <= xffvo;
  
  -- Multi-driven assignments
  owkeuglvl <= 'Z';
  owkeuglvl <= owkeuglvl;
  f <= f;
  fylfz <= (others => 'L');
end xylef;



-- Seed after: 12914862065041780169,3863183390627224675
