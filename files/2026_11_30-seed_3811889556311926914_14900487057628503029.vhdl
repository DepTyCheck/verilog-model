-- Seed: 3811889556311926914,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity urhmvnndna is
  port (wnrljcmd : buffer real; j : inout integer; plnk : in real; ckxipna : inout std_logic);
end urhmvnndna;

architecture mmvt of urhmvnndna is
  
begin
  -- Single-driven assignments
  j <= 4_2;
  wnrljcmd <= plnk;
end mmvt;

library ieee;
use ieee.std_logic_1164.all;

entity bhhj is
  port (kisqiorqt : in std_logic_vector(4 to 0));
end bhhj;

architecture funwekpwp of bhhj is
  
begin
  
end funwekpwp;

library ieee;
use ieee.std_logic_1164.all;

entity jwoycg is
  port (hbyosalac : out std_logic);
end jwoycg;

library ieee;
use ieee.std_logic_1164.all;

architecture nzy of jwoycg is
  signal ieui : integer;
  signal mhz : std_logic;
  signal gdhvqiwkt : integer;
  signal vzr : std_logic;
  signal sxhybovk : real;
  signal bgwb : integer;
  signal ub : real;
  signal jaotzjkaz : real;
  signal xp : integer;
  signal rlndsytuss : real;
begin
  jhvhx : entity work.urhmvnndna
    port map (wnrljcmd => rlndsytuss, j => xp, plnk => jaotzjkaz, ckxipna => hbyosalac);
  isqu : entity work.urhmvnndna
    port map (wnrljcmd => ub, j => bgwb, plnk => sxhybovk, ckxipna => vzr);
  nf : entity work.urhmvnndna
    port map (wnrljcmd => jaotzjkaz, j => gdhvqiwkt, plnk => ub, ckxipna => mhz);
  aktrwkfb : entity work.urhmvnndna
    port map (wnrljcmd => sxhybovk, j => ieui, plnk => jaotzjkaz, ckxipna => hbyosalac);
  
  -- Multi-driven assignments
  hbyosalac <= hbyosalac;
  hbyosalac <= hbyosalac;
end nzy;

library ieee;
use ieee.std_logic_1164.all;

entity prchkui is
  port (shfarm : linkage bit; twpxqeulg : in time; eoovuq : out std_logic; l : inout integer);
end prchkui;

library ieee;
use ieee.std_logic_1164.all;

architecture vl of prchkui is
  signal ltugdjuwb : std_logic;
  signal n : std_logic_vector(4 to 0);
begin
  fnuujbk : entity work.bhhj
    port map (kisqiorqt => n);
  mh : entity work.jwoycg
    port map (hbyosalac => ltugdjuwb);
  sfzbcplova : entity work.jwoycg
    port map (hbyosalac => eoovuq);
  hgf : entity work.bhhj
    port map (kisqiorqt => n);
  
  -- Single-driven assignments
  l <= 21124;
  
  -- Multi-driven assignments
  n <= (others => '0');
  eoovuq <= eoovuq;
  eoovuq <= eoovuq;
  eoovuq <= eoovuq;
end vl;



-- Seed after: 10571818219648085770,14900487057628503029
