-- Seed: 6241630007043975855,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity wzzrwxldbj is
  port (klf : linkage std_logic; gzwpy : out boolean);
end wzzrwxldbj;

architecture dxupf of wzzrwxldbj is
  
begin
  -- Single-driven assignments
  gzwpy <= gzwpy;
end dxupf;

library ieee;
use ieee.std_logic_1164.all;

entity cblpvo is
  port (a : out bit; srhtwht : linkage integer; dp : buffer time; nbynqky : buffer std_logic);
end cblpvo;

library ieee;
use ieee.std_logic_1164.all;

architecture yspgnshx of cblpvo is
  signal voahtb : boolean;
  signal yhoqq : boolean;
  signal hunf : std_logic;
  signal aoctfemwcb : boolean;
begin
  jrwak : entity work.wzzrwxldbj
    port map (klf => nbynqky, gzwpy => aoctfemwcb);
  xcgdgwatjr : entity work.wzzrwxldbj
    port map (klf => hunf, gzwpy => yhoqq);
  bbhwzuefb : entity work.wzzrwxldbj
    port map (klf => nbynqky, gzwpy => voahtb);
  
  -- Single-driven assignments
  dp <= dp;
  a <= '1';
  
  -- Multi-driven assignments
  nbynqky <= nbynqky;
  nbynqky <= 'U';
  nbynqky <= 'Z';
  nbynqky <= 'U';
end yspgnshx;

entity mgufmpd is
  port (kzmbypd : out time);
end mgufmpd;

library ieee;
use ieee.std_logic_1164.all;

architecture xipkffc of mgufmpd is
  signal nlbmrru : integer;
  signal hehhzgzjh : bit;
  signal qalipa : boolean;
  signal alfrmt : std_logic;
begin
  rmeeywofgp : entity work.wzzrwxldbj
    port map (klf => alfrmt, gzwpy => qalipa);
  nbfwbvso : entity work.cblpvo
    port map (a => hehhzgzjh, srhtwht => nlbmrru, dp => kzmbypd, nbynqky => alfrmt);
  
  -- Multi-driven assignments
  alfrmt <= 'W';
  alfrmt <= alfrmt;
  alfrmt <= 'U';
  alfrmt <= alfrmt;
end xipkffc;

entity exuutobw is
  port (nxfem : buffer integer);
end exuutobw;

library ieee;
use ieee.std_logic_1164.all;

architecture n of exuutobw is
  signal wn : time;
  signal wkxgl : boolean;
  signal aagnxa : std_logic;
  signal mysofjqeri : time;
  signal nabqibmdx : integer;
  signal hqylrf : bit;
  signal kay : std_logic;
  signal xho : time;
  signal cs : bit;
begin
  qzo : entity work.cblpvo
    port map (a => cs, srhtwht => nxfem, dp => xho, nbynqky => kay);
  sepijegg : entity work.cblpvo
    port map (a => hqylrf, srhtwht => nabqibmdx, dp => mysofjqeri, nbynqky => aagnxa);
  j : entity work.wzzrwxldbj
    port map (klf => kay, gzwpy => wkxgl);
  etntb : entity work.mgufmpd
    port map (kzmbypd => wn);
end n;



-- Seed after: 9091990483273355493,6550258720498920545
