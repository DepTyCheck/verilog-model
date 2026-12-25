-- Seed: 7341925822007647300,15087613411792430773

entity kv is
  port (ffrwmhvtmp : inout time; lvonpqbb : linkage real; iytonqzjl : out time; ebb : inout bit_vector(4 downto 0));
end kv;

architecture nhhff of kv is
  
begin
  
end nhhff;

library ieee;
use ieee.std_logic_1164.all;

entity xw is
  port (sctipnkis : inout std_logic; kfxfgdt : in time; fo : out std_logic_vector(0 downto 0));
end xw;

architecture zaszxhujje of xw is
  signal avihrl : bit_vector(4 downto 0);
  signal uwjcztkuaq : time;
  signal ry : real;
  signal hib : time;
  signal zwutc : bit_vector(4 downto 0);
  signal qtmeypvz : time;
  signal fz : real;
  signal tucckiwefg : time;
  signal rx : bit_vector(4 downto 0);
  signal rhdptkfb : time;
  signal wrrby : real;
  signal wq : time;
begin
  xuu : entity work.kv
    port map (ffrwmhvtmp => wq, lvonpqbb => wrrby, iytonqzjl => rhdptkfb, ebb => rx);
  samfwhvj : entity work.kv
    port map (ffrwmhvtmp => tucckiwefg, lvonpqbb => fz, iytonqzjl => qtmeypvz, ebb => zwutc);
  myvkuss : entity work.kv
    port map (ffrwmhvtmp => hib, lvonpqbb => ry, iytonqzjl => uwjcztkuaq, ebb => avihrl);
  
  -- Multi-driven assignments
  sctipnkis <= 'U';
  fo <= (others => 'Z');
  fo <= fo;
  fo <= (others => '-');
end zaszxhujje;

library ieee;
use ieee.std_logic_1164.all;

entity vauc is
  port (j : buffer boolean; cwo : inout std_logic_vector(1 to 1); wlzqm : out character; e : buffer integer);
end vauc;

library ieee;
use ieee.std_logic_1164.all;

architecture wgoxczl of vauc is
  signal hyup : bit_vector(4 downto 0);
  signal amwoybrh : time;
  signal b : real;
  signal rvgmmteh : time;
  signal wjeienpe : std_logic_vector(0 downto 0);
  signal qmp : time;
  signal txgxxcr : std_logic;
  signal bgenbysbba : bit_vector(4 downto 0);
  signal dhvtlopucj : time;
  signal ztdabkf : real;
  signal qklt : time;
begin
  jmj : entity work.kv
    port map (ffrwmhvtmp => qklt, lvonpqbb => ztdabkf, iytonqzjl => dhvtlopucj, ebb => bgenbysbba);
  zzhn : entity work.xw
    port map (sctipnkis => txgxxcr, kfxfgdt => qmp, fo => wjeienpe);
  wjkpqnqdkv : entity work.kv
    port map (ffrwmhvtmp => rvgmmteh, lvonpqbb => b, iytonqzjl => amwoybrh, ebb => hyup);
  
  -- Single-driven assignments
  e <= 2#111#;
  qmp <= qklt;
  j <= j;
  wlzqm <= wlzqm;
  
  -- Multi-driven assignments
  cwo <= cwo;
  txgxxcr <= txgxxcr;
end wgoxczl;



-- Seed after: 3798924390574614694,15087613411792430773
