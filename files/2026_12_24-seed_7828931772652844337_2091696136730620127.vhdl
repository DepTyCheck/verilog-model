-- Seed: 7828931772652844337,2091696136730620127

entity ryurppbrpu is
  port (zvcmeiiwv : in time);
end ryurppbrpu;

architecture vptk of ryurppbrpu is
  
begin
  
end vptk;

library ieee;
use ieee.std_logic_1164.all;

entity lnncokayd is
  port (pqgepyc : out std_logic_vector(1 downto 2); gnjpztor : linkage integer; fco : in boolean);
end lnncokayd;

architecture rtzquwsvt of lnncokayd is
  
begin
  
end rtzquwsvt;

entity aff is
  port (dukuwnzzjx : out boolean; ps : buffer time);
end aff;

library ieee;
use ieee.std_logic_1164.all;

architecture kbkchrq of aff is
  signal fm : integer;
  signal efupobmnrk : integer;
  signal kf : std_logic_vector(1 downto 2);
  signal pfbirfyomh : time;
begin
  ajecqn : entity work.ryurppbrpu
    port map (zvcmeiiwv => pfbirfyomh);
  zstlocz : entity work.lnncokayd
    port map (pqgepyc => kf, gnjpztor => efupobmnrk, fco => dukuwnzzjx);
  hvrdcypfsd : entity work.ryurppbrpu
    port map (zvcmeiiwv => ps);
  xuiato : entity work.lnncokayd
    port map (pqgepyc => kf, gnjpztor => fm, fco => dukuwnzzjx);
  
  -- Single-driven assignments
  dukuwnzzjx <= dukuwnzzjx;
  pfbirfyomh <= ps;
  ps <= ps;
  
  -- Multi-driven assignments
  kf <= kf;
  kf <= (others => '0');
end kbkchrq;

entity wf is
  port (cdiwfkj : buffer time);
end wf;

library ieee;
use ieee.std_logic_1164.all;

architecture fditww of wf is
  signal ydvux : boolean;
  signal avzjpf : integer;
  signal nygldufdku : std_logic_vector(1 downto 2);
  signal tgsfzyo : time;
  signal uhtmljyxch : boolean;
  signal fylxxpcj : time;
begin
  pcivmn : entity work.ryurppbrpu
    port map (zvcmeiiwv => fylxxpcj);
  t : entity work.aff
    port map (dukuwnzzjx => uhtmljyxch, ps => tgsfzyo);
  dixapgbmil : entity work.lnncokayd
    port map (pqgepyc => nygldufdku, gnjpztor => avzjpf, fco => ydvux);
  pexxinwid : entity work.ryurppbrpu
    port map (zvcmeiiwv => cdiwfkj);
  
  -- Single-driven assignments
  cdiwfkj <= tgsfzyo;
  ydvux <= TRUE;
  fylxxpcj <= 0 hr;
  
  -- Multi-driven assignments
  nygldufdku <= nygldufdku;
  nygldufdku <= nygldufdku;
  nygldufdku <= nygldufdku;
end fditww;



-- Seed after: 1652440538611189160,2091696136730620127
