-- Seed: 7961091405300533362,9418493097342925883

entity zpqpbupd is
  port (vbsf : linkage severity_level; jjuobxp : out boolean; sqmb : buffer time);
end zpqpbupd;

architecture buns of zpqpbupd is
  
begin
  -- Single-driven assignments
  sqmb <= 1 hr;
  jjuobxp <= TRUE;
end buns;

entity otpmhsnpfu is
  port (okrgao : in real; ivcxti : out integer);
end otpmhsnpfu;

architecture pvn of otpmhsnpfu is
  
begin
  -- Single-driven assignments
  ivcxti <= 16#D_4_7_B#;
end pvn;

library ieee;
use ieee.std_logic_1164.all;

entity qhatcms is
  port (kgxdva : buffer real; jpmzt : inout std_logic_vector(1 to 2); uhdstsqsu : out real; tj : buffer std_logic_vector(0 to 3));
end qhatcms;

architecture cvvdon of qhatcms is
  signal yrzsnh : time;
  signal zuu : boolean;
  signal slvgk : severity_level;
  signal xewbqcm : integer;
  signal gfpmvfs : real;
  signal stszpv : integer;
begin
  ljlh : entity work.otpmhsnpfu
    port map (okrgao => uhdstsqsu, ivcxti => stszpv);
  uqmtn : entity work.otpmhsnpfu
    port map (okrgao => gfpmvfs, ivcxti => xewbqcm);
  sclfuks : entity work.zpqpbupd
    port map (vbsf => slvgk, jjuobxp => zuu, sqmb => yrzsnh);
  
  -- Single-driven assignments
  gfpmvfs <= uhdstsqsu;
  uhdstsqsu <= 4_0_1_4_0.0_0_1_0;
  kgxdva <= kgxdva;
  
  -- Multi-driven assignments
  jpmzt <= jpmzt;
  jpmzt <= ('H', '1');
end cvvdon;



-- Seed after: 10909423318224852381,9418493097342925883
