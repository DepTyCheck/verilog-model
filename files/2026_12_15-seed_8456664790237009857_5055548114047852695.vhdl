-- Seed: 8456664790237009857,5055548114047852695

entity ly is
  port (xwmbin : linkage time);
end ly;

architecture gtafd of ly is
  
begin
  
end gtafd;

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (hawlp : buffer integer; rdrh : out std_logic; viw : buffer integer; uypntqisbi : out std_logic_vector(3 to 3));
end s;

architecture r of s is
  signal buo : time;
  signal fopk : time;
begin
  qcp : entity work.ly
    port map (xwmbin => fopk);
  jyq : entity work.ly
    port map (xwmbin => buo);
  
  -- Single-driven assignments
  viw <= 16#26#;
  
  -- Multi-driven assignments
  uypntqisbi <= "-";
  uypntqisbi <= uypntqisbi;
  uypntqisbi <= uypntqisbi;
  uypntqisbi <= uypntqisbi;
end r;

entity we is
  port (r : out time);
end we;

library ieee;
use ieee.std_logic_1164.all;

architecture fyarwtyvt of we is
  signal jhc : time;
  signal rgrdosdyt : integer;
  signal n : std_logic;
  signal cu : integer;
  signal xjlnognlxi : std_logic_vector(3 to 3);
  signal vg : integer;
  signal nxna : std_logic;
  signal i : integer;
begin
  bfgct : entity work.s
    port map (hawlp => i, rdrh => nxna, viw => vg, uypntqisbi => xjlnognlxi);
  flpdx : entity work.s
    port map (hawlp => cu, rdrh => n, viw => rgrdosdyt, uypntqisbi => xjlnognlxi);
  mbufvmqnk : entity work.ly
    port map (xwmbin => jhc);
  okd : entity work.ly
    port map (xwmbin => r);
end fyarwtyvt;



-- Seed after: 17224206463427692699,5055548114047852695
