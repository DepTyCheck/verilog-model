-- Seed: 8565898540112167235,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity hf is
  port (ftg : in std_logic_vector(4 downto 3); eotm : linkage integer);
end hf;

architecture r of hf is
  
begin
  
end r;

entity rgns is
  port (haintjdxjd : linkage time; cmjiasyy : inout time);
end rgns;

library ieee;
use ieee.std_logic_1164.all;

architecture zcjdun of rgns is
  signal l : integer;
  signal amwqjtxuwe : integer;
  signal wlsowouwqh : integer;
  signal zj : integer;
  signal rbqftcvq : std_logic_vector(4 downto 3);
begin
  a : entity work.hf
    port map (ftg => rbqftcvq, eotm => zj);
  hoypy : entity work.hf
    port map (ftg => rbqftcvq, eotm => wlsowouwqh);
  lf : entity work.hf
    port map (ftg => rbqftcvq, eotm => amwqjtxuwe);
  mmjejh : entity work.hf
    port map (ftg => rbqftcvq, eotm => l);
  
  -- Multi-driven assignments
  rbqftcvq <= ('Z', 'W');
  rbqftcvq <= rbqftcvq;
end zcjdun;

entity ccyzq is
  port (xypa : out boolean; cmzfbqvuw : buffer boolean);
end ccyzq;

architecture cod of ccyzq is
  
begin
  -- Single-driven assignments
  cmzfbqvuw <= FALSE;
end cod;



-- Seed after: 4578934588258410685,413211961850910359
