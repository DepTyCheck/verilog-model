-- Seed: 4843866327856178873,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity bozem is
  port (ndhxt : out time; xm : out std_logic_vector(1 to 4); kdvyxpai : in real_vector(4 to 1));
end bozem;

architecture zclaxsft of bozem is
  
begin
  -- Single-driven assignments
  ndhxt <= ndhxt;
  
  -- Multi-driven assignments
  xm <= xm;
  xm <= ('H', 'X', '0', '-');
  xm <= ('0', '0', '-', 'H');
end zclaxsft;

library ieee;
use ieee.std_logic_1164.all;

entity alqzphreav is
  port (dhfrynkne : inout std_logic);
end alqzphreav;

library ieee;
use ieee.std_logic_1164.all;

architecture hitwlwnpg of alqzphreav is
  signal rshpapk : real_vector(4 to 1);
  signal mqvqfdf : std_logic_vector(1 to 4);
  signal uikbxsrzg : time;
begin
  nwjf : entity work.bozem
    port map (ndhxt => uikbxsrzg, xm => mqvqfdf, kdvyxpai => rshpapk);
  
  -- Single-driven assignments
  rshpapk <= (others => 0.0);
  
  -- Multi-driven assignments
  dhfrynkne <= '0';
  mqvqfdf <= ('L', 'W', '0', '0');
  dhfrynkne <= dhfrynkne;
  dhfrynkne <= '1';
end hitwlwnpg;

entity akcol is
  port (ddop : in integer);
end akcol;

library ieee;
use ieee.std_logic_1164.all;

architecture bstrledux of akcol is
  signal mwcduqkgks : real_vector(4 to 1);
  signal flgj : time;
  signal juopuggl : std_logic;
  signal wtbksdwlo : real_vector(4 to 1);
  signal qrhmi : std_logic_vector(1 to 4);
  signal fusqxg : time;
  signal am : real_vector(4 to 1);
  signal nybtswt : std_logic_vector(1 to 4);
  signal pywjvolpm : time;
begin
  eyq : entity work.bozem
    port map (ndhxt => pywjvolpm, xm => nybtswt, kdvyxpai => am);
  x : entity work.bozem
    port map (ndhxt => fusqxg, xm => qrhmi, kdvyxpai => wtbksdwlo);
  xsk : entity work.alqzphreav
    port map (dhfrynkne => juopuggl);
  fxa : entity work.bozem
    port map (ndhxt => flgj, xm => nybtswt, kdvyxpai => mwcduqkgks);
  
  -- Single-driven assignments
  am <= am;
  wtbksdwlo <= am;
  mwcduqkgks <= (others => 0.0);
end bstrledux;

library ieee;
use ieee.std_logic_1164.all;

entity sd is
  port (wlzyxpfd : out boolean; u : linkage std_logic; qzn : out std_logic);
end sd;

library ieee;
use ieee.std_logic_1164.all;

architecture uoonhgupuh of sd is
  signal uw : std_logic;
  signal opnyaid : integer;
begin
  dinhyidmi : entity work.akcol
    port map (ddop => opnyaid);
  hqws : entity work.alqzphreav
    port map (dhfrynkne => qzn);
  fnhybkkm : entity work.alqzphreav
    port map (dhfrynkne => qzn);
  lbrlz : entity work.alqzphreav
    port map (dhfrynkne => uw);
  
  -- Single-driven assignments
  opnyaid <= 432;
  wlzyxpfd <= wlzyxpfd;
  
  -- Multi-driven assignments
  qzn <= qzn;
  qzn <= qzn;
end uoonhgupuh;



-- Seed after: 8055591088986963080,12666732293717370003
