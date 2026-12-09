-- Seed: 17255314185797776931,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity rxuobac is
  port (cv : out integer; rke : in std_logic);
end rxuobac;

architecture kbntyt of rxuobac is
  
begin
  
end kbntyt;

entity dv is
  port (si : buffer real; qpuj : buffer real; arr : inout character; jvwg : buffer integer);
end dv;

architecture oanrkhnccw of dv is
  
begin
  -- Single-driven assignments
  si <= qpuj;
  qpuj <= qpuj;
  arr <= arr;
  jvwg <= jvwg;
end oanrkhnccw;

entity bsgmapme is
  port (xnvypcm : buffer integer);
end bsgmapme;

library ieee;
use ieee.std_logic_1164.all;

architecture vngi of bsgmapme is
  signal jhoqgecnw : integer;
  signal vyhciabpvt : std_logic;
  signal atxdbhzsg : integer;
begin
  phgib : entity work.rxuobac
    port map (cv => atxdbhzsg, rke => vyhciabpvt);
  fztlqq : entity work.rxuobac
    port map (cv => xnvypcm, rke => vyhciabpvt);
  pmcn : entity work.rxuobac
    port map (cv => jhoqgecnw, rke => vyhciabpvt);
  
  -- Multi-driven assignments
  vyhciabpvt <= 'X';
end vngi;

entity mccqo is
  port (df : in severity_level);
end mccqo;

library ieee;
use ieee.std_logic_1164.all;

architecture ayiysfucuj of mccqo is
  signal figjeo : std_logic;
  signal wnzokeax : integer;
begin
  s : entity work.rxuobac
    port map (cv => wnzokeax, rke => figjeo);
  
  -- Multi-driven assignments
  figjeo <= figjeo;
  figjeo <= '0';
end ayiysfucuj;



-- Seed after: 1831149466534158236,9418493097342925883
