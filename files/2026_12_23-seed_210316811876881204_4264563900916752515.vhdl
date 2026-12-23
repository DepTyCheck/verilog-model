-- Seed: 210316811876881204,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity gpphdzwwl is
  port (f : linkage std_logic; cbmhk : in std_logic; bwmatwh : inout time; nwnjpcq : out time);
end gpphdzwwl;

architecture nmyafiilol of gpphdzwwl is
  
begin
  
end nmyafiilol;

entity txxtwurn is
  port (qjnkiefs : in character);
end txxtwurn;

library ieee;
use ieee.std_logic_1164.all;

architecture oflhxplqyb of txxtwurn is
  signal uicznhjym : time;
  signal kwia : time;
  signal hxdcjst : time;
  signal feat : time;
  signal zpwttb : time;
  signal lzbhymv : time;
  signal v : std_logic;
begin
  lvfslwqyg : entity work.gpphdzwwl
    port map (f => v, cbmhk => v, bwmatwh => lzbhymv, nwnjpcq => zpwttb);
  xetkw : entity work.gpphdzwwl
    port map (f => v, cbmhk => v, bwmatwh => feat, nwnjpcq => hxdcjst);
  mu : entity work.gpphdzwwl
    port map (f => v, cbmhk => v, bwmatwh => kwia, nwnjpcq => uicznhjym);
end oflhxplqyb;

entity edmrtfc is
  port (mpvqtdlo : out time; sw : in integer);
end edmrtfc;

library ieee;
use ieee.std_logic_1164.all;

architecture frwzvb of edmrtfc is
  signal ubvzmm : time;
  signal imtonr : std_logic;
  signal zzbkjfy : character;
  signal pqigwu : time;
  signal k : time;
  signal owyo : std_logic;
begin
  mskldobo : entity work.gpphdzwwl
    port map (f => owyo, cbmhk => owyo, bwmatwh => k, nwnjpcq => pqigwu);
  q : entity work.txxtwurn
    port map (qjnkiefs => zzbkjfy);
  aiboycyef : entity work.gpphdzwwl
    port map (f => owyo, cbmhk => imtonr, bwmatwh => ubvzmm, nwnjpcq => mpvqtdlo);
  
  -- Single-driven assignments
  zzbkjfy <= 'x';
  
  -- Multi-driven assignments
  imtonr <= imtonr;
end frwzvb;



-- Seed after: 15709971119048113189,4264563900916752515
