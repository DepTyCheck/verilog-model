-- Seed: 10982685417009300571,4483133019030050441

entity mfe is
  port (rclwbjtmzi : in integer; cwrcluiibz : in integer; cow : inout time);
end mfe;

architecture go of mfe is
  
begin
  -- Single-driven assignments
  cow <= 16#AD6# us;
end go;

library ieee;
use ieee.std_logic_1164.all;

entity olyqrdg is
  port (shgrbkxkah : linkage boolean; ikpmns : linkage std_logic; ppeyn : buffer real; cjckezds : linkage severity_level);
end olyqrdg;

architecture yoceaiqos of olyqrdg is
  
begin
  -- Single-driven assignments
  ppeyn <= ppeyn;
end yoceaiqos;

entity oztbmz is
  port (pphrbjhc : buffer severity_level; ty : inout real; qdkzjb : out bit);
end oztbmz;

library ieee;
use ieee.std_logic_1164.all;

architecture keksrs of oztbmz is
  signal d : severity_level;
  signal xh : real;
  signal tw : std_logic;
  signal rxcuxlofun : boolean;
  signal gfzi : real;
  signal cx : std_logic;
  signal lpuucsn : boolean;
  signal bgy : time;
  signal pgywbhh : integer;
  signal zk : integer;
  signal iyhnrmjlwv : time;
  signal lauogcqx : integer;
begin
  tmucesal : entity work.mfe
    port map (rclwbjtmzi => lauogcqx, cwrcluiibz => lauogcqx, cow => iyhnrmjlwv);
  nolubc : entity work.mfe
    port map (rclwbjtmzi => zk, cwrcluiibz => pgywbhh, cow => bgy);
  nacc : entity work.olyqrdg
    port map (shgrbkxkah => lpuucsn, ikpmns => cx, ppeyn => gfzi, cjckezds => pphrbjhc);
  iqjfnz : entity work.olyqrdg
    port map (shgrbkxkah => rxcuxlofun, ikpmns => tw, ppeyn => xh, cjckezds => d);
  
  -- Multi-driven assignments
  tw <= 'W';
  cx <= cx;
end keksrs;



-- Seed after: 1168313871749673692,4483133019030050441
