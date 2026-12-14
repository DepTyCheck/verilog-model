-- Seed: 14809284757223583824,6550258720498920545

entity vfehjk is
  port (o : out bit_vector(4 downto 4); ovnv : linkage time; n : linkage integer);
end vfehjk;

architecture sld of vfehjk is
  
begin
  -- Single-driven assignments
  o <= (others => '1');
end sld;

entity aiorovg is
  port (n : inout integer; wvckhz : in bit_vector(0 downto 2); go : linkage time; wvcsocpv : in bit);
end aiorovg;

architecture ksqdoxjc of aiorovg is
  signal eqlq : time;
  signal iujiaz : bit_vector(4 downto 4);
  signal smcap : integer;
  signal dwwaug : bit_vector(4 downto 4);
begin
  ulvzoieojx : entity work.vfehjk
    port map (o => dwwaug, ovnv => go, n => smcap);
  xujir : entity work.vfehjk
    port map (o => iujiaz, ovnv => eqlq, n => n);
end ksqdoxjc;

library ieee;
use ieee.std_logic_1164.all;

entity sojrcije is
  port (andj : linkage std_logic; qrqeonhlj : buffer std_logic_vector(0 to 3); cz : in std_logic_vector(3 downto 0));
end sojrcije;

architecture wobdqsmyrm of sojrcije is
  signal nxzyvybl : bit;
  signal udrawin : time;
  signal fjjsafqely : bit_vector(0 downto 2);
  signal knmu : integer;
  signal mfrcfzmncu : integer;
  signal cpngpqzipz : time;
  signal eyigbmhi : bit_vector(4 downto 4);
  signal bszdsy : integer;
  signal kyklhwglt : time;
  signal czytj : bit_vector(4 downto 4);
  signal j : integer;
  signal fskbqgqszc : time;
  signal nmnsfduzjq : bit_vector(4 downto 4);
begin
  typksbh : entity work.vfehjk
    port map (o => nmnsfduzjq, ovnv => fskbqgqszc, n => j);
  kvlskblayr : entity work.vfehjk
    port map (o => czytj, ovnv => kyklhwglt, n => bszdsy);
  t : entity work.vfehjk
    port map (o => eyigbmhi, ovnv => cpngpqzipz, n => mfrcfzmncu);
  xlh : entity work.aiorovg
    port map (n => knmu, wvckhz => fjjsafqely, go => udrawin, wvcsocpv => nxzyvybl);
  
  -- Single-driven assignments
  fjjsafqely <= (others => '0');
  nxzyvybl <= nxzyvybl;
  
  -- Multi-driven assignments
  qrqeonhlj <= cz;
  qrqeonhlj <= "WULW";
  qrqeonhlj <= cz;
end wobdqsmyrm;

library ieee;
use ieee.std_logic_1164.all;

entity ncgd is
  port (lucnsgav : inout integer; pp : linkage boolean; twxlhygrq : buffer time; efpchozgi : out std_logic);
end ncgd;

architecture relx of ncgd is
  signal ucdk : integer;
  signal mmtqmzap : bit_vector(4 downto 4);
  signal u : time;
  signal nogjgibavq : bit_vector(4 downto 4);
  signal usqfqfhlb : integer;
  signal ljtmwfwrt : time;
  signal x : bit_vector(4 downto 4);
begin
  uhoincsyv : entity work.vfehjk
    port map (o => x, ovnv => ljtmwfwrt, n => usqfqfhlb);
  yh : entity work.vfehjk
    port map (o => nogjgibavq, ovnv => u, n => lucnsgav);
  zgmmsqzrs : entity work.vfehjk
    port map (o => mmtqmzap, ovnv => twxlhygrq, n => ucdk);
  
  -- Multi-driven assignments
  efpchozgi <= 'X';
end relx;



-- Seed after: 16960704236857671752,6550258720498920545
