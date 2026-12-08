-- Seed: 7062019140509639064,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity wbyebwuo is
  port (jpbsvadgq : inout std_logic_vector(4 downto 1));
end wbyebwuo;

architecture mfmgrw of wbyebwuo is
  
begin
  
end mfmgrw;

entity qijbp is
  port (stllbflp : buffer integer_vector(1 downto 2));
end qijbp;

library ieee;
use ieee.std_logic_1164.all;

architecture nsbw of qijbp is
  signal zm : std_logic_vector(4 downto 1);
begin
  bsn : entity work.wbyebwuo
    port map (jpbsvadgq => zm);
  
  -- Multi-driven assignments
  zm <= zm;
  zm <= "HWLL";
end nsbw;

entity koyuwar is
  port (b : in integer);
end koyuwar;

library ieee;
use ieee.std_logic_1164.all;

architecture vm of koyuwar is
  signal jjf : std_logic_vector(4 downto 1);
  signal cvgdurgk : std_logic_vector(4 downto 1);
  signal kd : std_logic_vector(4 downto 1);
begin
  szfjnhc : entity work.wbyebwuo
    port map (jpbsvadgq => kd);
  olwpdpwjoh : entity work.wbyebwuo
    port map (jpbsvadgq => cvgdurgk);
  ivp : entity work.wbyebwuo
    port map (jpbsvadgq => kd);
  vhv : entity work.wbyebwuo
    port map (jpbsvadgq => jjf);
  
  -- Multi-driven assignments
  cvgdurgk <= jjf;
  kd <= ('0', 'L', 'W', '-');
  kd <= jjf;
  cvgdurgk <= kd;
end vm;

entity qtulmjxyom is
  port (ykjkcbim : linkage character);
end qtulmjxyom;

library ieee;
use ieee.std_logic_1164.all;

architecture laksal of qtulmjxyom is
  signal drxiy : std_logic_vector(4 downto 1);
  signal c : integer_vector(1 downto 2);
  signal rwrbbdjg : integer_vector(1 downto 2);
begin
  gqkydc : entity work.qijbp
    port map (stllbflp => rwrbbdjg);
  fxzgeb : entity work.qijbp
    port map (stllbflp => c);
  jymm : entity work.wbyebwuo
    port map (jpbsvadgq => drxiy);
  fvnxzkzs : entity work.wbyebwuo
    port map (jpbsvadgq => drxiy);
  
  -- Multi-driven assignments
  drxiy <= drxiy;
end laksal;



-- Seed after: 17845187187020836543,5375405236294463907
