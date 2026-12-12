-- Seed: 17142638111992574032,17697310114287463407

entity cu is
  port (mocmfays : in time; bscrtq : linkage integer);
end cu;

architecture eh of cu is
  
begin
  
end eh;

library ieee;
use ieee.std_logic_1164.all;

entity j is
  port (xsg : in bit_vector(1 to 3); aon : buffer std_logic; uqfhqcbyks : in boolean);
end j;

architecture infjfcsnvs of j is
  signal zydgti : integer;
  signal ubfmbvlm : time;
begin
  moaueudd : entity work.cu
    port map (mocmfays => ubfmbvlm, bscrtq => zydgti);
  
  -- Multi-driven assignments
  aon <= aon;
  aon <= aon;
  aon <= aon;
  aon <= aon;
end infjfcsnvs;

library ieee;
use ieee.std_logic_1164.all;

entity eohtyoh is
  port (rxpfxbyase : out std_logic);
end eohtyoh;

architecture mrluu of eohtyoh is
  signal tqjfdygyqa : integer;
  signal m : integer;
  signal oaddk : integer;
  signal fll : time;
  signal mko : boolean;
  signal znzzu : bit_vector(1 to 3);
begin
  ehsztgn : entity work.j
    port map (xsg => znzzu, aon => rxpfxbyase, uqfhqcbyks => mko);
  niucdckhhw : entity work.cu
    port map (mocmfays => fll, bscrtq => oaddk);
  jvtcppt : entity work.cu
    port map (mocmfays => fll, bscrtq => m);
  y : entity work.cu
    port map (mocmfays => fll, bscrtq => tqjfdygyqa);
  
  -- Single-driven assignments
  znzzu <= ('0', '0', '0');
  mko <= mko;
  fll <= fll;
  
  -- Multi-driven assignments
  rxpfxbyase <= 'H';
  rxpfxbyase <= 'X';
  rxpfxbyase <= rxpfxbyase;
  rxpfxbyase <= 'W';
end mrluu;



-- Seed after: 6103994460827400441,17697310114287463407
