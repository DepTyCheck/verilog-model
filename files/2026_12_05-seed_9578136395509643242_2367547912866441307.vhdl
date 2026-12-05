-- Seed: 9578136395509643242,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity ib is
  port (ivdydumiw : buffer integer; zwtkxs : linkage std_logic_vector(1 to 4); uydfjhco : buffer std_logic_vector(3 downto 3));
end ib;

architecture rqo of ib is
  
begin
  
end rqo;

library ieee;
use ieee.std_logic_1164.all;

entity xgout is
  port (lqbqqru : linkage time; kimdhfxf : buffer time; diaexox : buffer real; y : inout std_logic);
end xgout;

library ieee;
use ieee.std_logic_1164.all;

architecture o of xgout is
  signal dl : std_logic_vector(1 to 4);
  signal nllrenpanw : integer;
  signal n : std_logic_vector(3 downto 3);
  signal fsrd : integer;
  signal nloetfuwu : std_logic_vector(3 downto 3);
  signal rmsm : std_logic_vector(1 to 4);
  signal jjuxw : integer;
begin
  hf : entity work.ib
    port map (ivdydumiw => jjuxw, zwtkxs => rmsm, uydfjhco => nloetfuwu);
  puujcdzqqf : entity work.ib
    port map (ivdydumiw => fsrd, zwtkxs => rmsm, uydfjhco => n);
  oxi : entity work.ib
    port map (ivdydumiw => nllrenpanw, zwtkxs => dl, uydfjhco => nloetfuwu);
  
  -- Single-driven assignments
  diaexox <= diaexox;
  kimdhfxf <= kimdhfxf;
  
  -- Multi-driven assignments
  y <= 'U';
  n <= nloetfuwu;
  y <= 'X';
  dl <= rmsm;
end o;

library ieee;
use ieee.std_logic_1164.all;

entity lbnzlrs is
  port (sd : in bit_vector(0 downto 1); yco : out std_logic_vector(2 downto 2); jaawltk : buffer integer);
end lbnzlrs;

library ieee;
use ieee.std_logic_1164.all;

architecture eapufw of lbnzlrs is
  signal na : std_logic_vector(3 downto 3);
  signal fesk : std_logic_vector(1 to 4);
  signal qmu : std_logic_vector(3 downto 3);
  signal guxhbgdgrg : std_logic_vector(1 to 4);
  signal duzplfqoy : integer;
  signal dj : std_logic_vector(1 to 4);
  signal yaexfiitq : integer;
  signal oqojjrpf : std_logic_vector(3 downto 3);
  signal okds : std_logic_vector(1 to 4);
  signal dickjx : integer;
begin
  rryrggmqm : entity work.ib
    port map (ivdydumiw => dickjx, zwtkxs => okds, uydfjhco => oqojjrpf);
  ndv : entity work.ib
    port map (ivdydumiw => yaexfiitq, zwtkxs => dj, uydfjhco => yco);
  njvgaz : entity work.ib
    port map (ivdydumiw => duzplfqoy, zwtkxs => guxhbgdgrg, uydfjhco => qmu);
  ioqazfigsn : entity work.ib
    port map (ivdydumiw => jaawltk, zwtkxs => fesk, uydfjhco => na);
  
  -- Multi-driven assignments
  okds <= ('W', 'Z', '-', 'U');
  dj <= okds;
  guxhbgdgrg <= guxhbgdgrg;
  guxhbgdgrg <= okds;
end eapufw;

library ieee;
use ieee.std_logic_1164.all;

entity onlhyjcey is
  port (cv : out std_logic; qd : buffer time);
end onlhyjcey;

library ieee;
use ieee.std_logic_1164.all;

architecture msmdl of onlhyjcey is
  signal bco : integer;
  signal fy : real;
  signal jhr : time;
  signal rjpjqgt : time;
  signal kwmmfmc : integer;
  signal llv : std_logic_vector(3 downto 3);
  signal mouljso : std_logic_vector(1 to 4);
  signal v : integer;
begin
  bzme : entity work.ib
    port map (ivdydumiw => v, zwtkxs => mouljso, uydfjhco => llv);
  aznejp : entity work.ib
    port map (ivdydumiw => kwmmfmc, zwtkxs => mouljso, uydfjhco => llv);
  tbkze : entity work.xgout
    port map (lqbqqru => rjpjqgt, kimdhfxf => jhr, diaexox => fy, y => cv);
  urc : entity work.ib
    port map (ivdydumiw => bco, zwtkxs => mouljso, uydfjhco => llv);
  
  -- Single-driven assignments
  qd <= qd;
end msmdl;



-- Seed after: 16691414702346529805,2367547912866441307
