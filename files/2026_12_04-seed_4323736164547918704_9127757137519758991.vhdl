-- Seed: 4323736164547918704,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity jiuhotc is
  port (phnoecsrjd : linkage real; zjndmhbbi : in integer; qptwphts : buffer std_logic);
end jiuhotc;

architecture yfxg of jiuhotc is
  
begin
  -- Multi-driven assignments
  qptwphts <= qptwphts;
  qptwphts <= 'L';
  qptwphts <= '-';
  qptwphts <= '-';
end yfxg;

entity i is
  port (x : buffer real; ltzgkcc : inout time; zouol : linkage time);
end i;

library ieee;
use ieee.std_logic_1164.all;

architecture qz of i is
  signal etllrsmndz : std_logic;
  signal tydysnvpdq : integer;
begin
  janydeje : entity work.jiuhotc
    port map (phnoecsrjd => x, zjndmhbbi => tydysnvpdq, qptwphts => etllrsmndz);
  
  -- Single-driven assignments
  ltzgkcc <= 232.2122 ps;
  tydysnvpdq <= 2#010#;
  
  -- Multi-driven assignments
  etllrsmndz <= etllrsmndz;
end qz;

library ieee;
use ieee.std_logic_1164.all;

entity dvybflay is
  port (xe : inout real; wttiskwnp : linkage real; imcx : linkage std_logic; vufmaqsom : out std_logic);
end dvybflay;

library ieee;
use ieee.std_logic_1164.all;

architecture l of dvybflay is
  signal lkhi : time;
  signal yuassk : time;
  signal uquadjuvq : time;
  signal pqrlijq : time;
  signal fluzzmdvqs : real;
  signal xqrxtnocft : std_logic;
  signal ykuag : std_logic;
  signal blztpvr : integer;
  signal mdnverg : real;
begin
  xcmq : entity work.jiuhotc
    port map (phnoecsrjd => mdnverg, zjndmhbbi => blztpvr, qptwphts => ykuag);
  fewdonj : entity work.jiuhotc
    port map (phnoecsrjd => wttiskwnp, zjndmhbbi => blztpvr, qptwphts => xqrxtnocft);
  qs : entity work.i
    port map (x => fluzzmdvqs, ltzgkcc => pqrlijq, zouol => uquadjuvq);
  uv : entity work.i
    port map (x => xe, ltzgkcc => yuassk, zouol => lkhi);
  
  -- Single-driven assignments
  blztpvr <= 3_3_2;
  
  -- Multi-driven assignments
  vufmaqsom <= '0';
end l;



-- Seed after: 16504139151947118574,9127757137519758991
