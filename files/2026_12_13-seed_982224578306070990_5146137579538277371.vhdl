-- Seed: 982224578306070990,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (ysd : linkage std_logic_vector(0 to 3); hgvalejgjy : inout integer; t : in time; ctuomtzgr : inout std_logic);
end p;

architecture pos of p is
  
begin
  -- Single-driven assignments
  hgvalejgjy <= 4_3_4_1_1;
end pos;

entity iomsw is
  port (gws : inout time; goewscu : in time);
end iomsw;

library ieee;
use ieee.std_logic_1164.all;

architecture pqhcse of iomsw is
  signal mzdpmsce : time;
  signal uiisbhtm : integer;
  signal kvzzsqnz : std_logic_vector(0 to 3);
  signal olsvuae : integer;
  signal bppnplduk : std_logic_vector(0 to 3);
  signal d : std_logic;
  signal x : time;
  signal fxkm : integer;
  signal wuptxaxzkn : std_logic_vector(0 to 3);
begin
  ze : entity work.p
    port map (ysd => wuptxaxzkn, hgvalejgjy => fxkm, t => x, ctuomtzgr => d);
  op : entity work.p
    port map (ysd => bppnplduk, hgvalejgjy => olsvuae, t => goewscu, ctuomtzgr => d);
  bglvzifgl : entity work.p
    port map (ysd => kvzzsqnz, hgvalejgjy => uiisbhtm, t => mzdpmsce, ctuomtzgr => d);
  
  -- Single-driven assignments
  gws <= 30120 fs;
  mzdpmsce <= goewscu;
  x <= goewscu;
  
  -- Multi-driven assignments
  wuptxaxzkn <= "-ZUH";
  bppnplduk <= ('0', 'Z', 'H', 'L');
end pqhcse;



-- Seed after: 17947911712113662945,5146137579538277371
