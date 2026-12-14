-- Seed: 14966418941699729155,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity ojc is
  port (q : in integer; bkkbbx : inout std_logic; eyvwwwse : linkage real_vector(1 to 4));
end ojc;

architecture rm of ojc is
  
begin
  -- Multi-driven assignments
  bkkbbx <= bkkbbx;
  bkkbbx <= bkkbbx;
  bkkbbx <= bkkbbx;
  bkkbbx <= bkkbbx;
end rm;

entity ql is
  port (mxrgves : inout integer_vector(2 to 3));
end ql;

architecture ur of ql is
  
begin
  
end ur;

entity wogatid is
  port (lrksrx : in real_vector(0 to 4));
end wogatid;

library ieee;
use ieee.std_logic_1164.all;

architecture zlsp of wogatid is
  signal umhen : integer_vector(2 to 3);
  signal gsypv : real_vector(1 to 4);
  signal tneehdk : std_logic;
  signal lfwvc : integer;
begin
  xorov : entity work.ojc
    port map (q => lfwvc, bkkbbx => tneehdk, eyvwwwse => gsypv);
  avgzq : entity work.ql
    port map (mxrgves => umhen);
end zlsp;

library ieee;
use ieee.std_logic_1164.all;

entity lwfpx is
  port (rapijosb : buffer std_logic_vector(4 downto 4); mhut : linkage string(5 downto 5); injy : buffer time);
end lwfpx;

library ieee;
use ieee.std_logic_1164.all;

architecture d of lwfpx is
  signal ujxvnzzjq : real_vector(0 to 4);
  signal svcof : real_vector(1 to 4);
  signal ohppzdjhj : real_vector(1 to 4);
  signal wuwwecg : real_vector(1 to 4);
  signal abmhbjpxpc : std_logic;
  signal wogpkc : integer;
begin
  oxugk : entity work.ojc
    port map (q => wogpkc, bkkbbx => abmhbjpxpc, eyvwwwse => wuwwecg);
  xnxysg : entity work.ojc
    port map (q => wogpkc, bkkbbx => abmhbjpxpc, eyvwwwse => ohppzdjhj);
  nos : entity work.ojc
    port map (q => wogpkc, bkkbbx => abmhbjpxpc, eyvwwwse => svcof);
  bniiz : entity work.wogatid
    port map (lrksrx => ujxvnzzjq);
  
  -- Single-driven assignments
  ujxvnzzjq <= ujxvnzzjq;
  injy <= 8#4# us;
end d;



-- Seed after: 15736906658739882198,6550258720498920545
