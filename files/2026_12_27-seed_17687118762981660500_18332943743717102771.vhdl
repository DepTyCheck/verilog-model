-- Seed: 17687118762981660500,18332943743717102771

entity lyaoje is
  port (plpwk : linkage integer);
end lyaoje;

architecture wv of lyaoje is
  
begin
  
end wv;

entity hc is
  port (yr : buffer real);
end hc;

architecture mytqry of hc is
  signal e : integer;
begin
  tfb : entity work.lyaoje
    port map (plpwk => e);
  
  -- Single-driven assignments
  yr <= yr;
end mytqry;

entity bkwyxmnxof is
  port (ghajqqjb : out real; oj : inout real; brbjpn : linkage integer);
end bkwyxmnxof;

architecture drkignbzz of bkwyxmnxof is
  signal nphdvcipm : integer;
  signal h : integer;
begin
  j : entity work.hc
    port map (yr => oj);
  xrdto : entity work.lyaoje
    port map (plpwk => h);
  f : entity work.lyaoje
    port map (plpwk => nphdvcipm);
  
  -- Single-driven assignments
  ghajqqjb <= oj;
end drkignbzz;

library ieee;
use ieee.std_logic_1164.all;

entity yibjfqx is
  port (nxoweihkbg : out std_logic; snjdnbc : inout real; go : buffer real_vector(2 downto 4));
end yibjfqx;

architecture vdiklt of yibjfqx is
  signal v : integer;
  signal wwbepg : real;
  signal eep : real;
begin
  fwru : entity work.hc
    port map (yr => eep);
  odyvqvubt : entity work.bkwyxmnxof
    port map (ghajqqjb => wwbepg, oj => snjdnbc, brbjpn => v);
  
  -- Single-driven assignments
  go <= go;
  
  -- Multi-driven assignments
  nxoweihkbg <= nxoweihkbg;
  nxoweihkbg <= nxoweihkbg;
end vdiklt;



-- Seed after: 10586163628271661978,18332943743717102771
