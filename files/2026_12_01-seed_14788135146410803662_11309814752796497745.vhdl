-- Seed: 14788135146410803662,11309814752796497745

entity ricj is
  port (reots : inout time);
end ricj;

architecture bm of ricj is
  
begin
  
end bm;

entity tkqu is
  port (zzjblvj : linkage time; jjnqlbx : buffer time; bzax : out time; jnatviju : buffer real);
end tkqu;

architecture doxsngki of tkqu is
  signal jxqevvmd : time;
  signal pymb : time;
  signal trxon : time;
begin
  nadzvosdo : entity work.ricj
    port map (reots => trxon);
  ilvoj : entity work.ricj
    port map (reots => bzax);
  glvrz : entity work.ricj
    port map (reots => pymb);
  jh : entity work.ricj
    port map (reots => jxqevvmd);
  
  -- Single-driven assignments
  jnatviju <= 2#0100.0001#;
  jjnqlbx <= 16#A3F8# ps;
end doxsngki;

library ieee;
use ieee.std_logic_1164.all;

entity wquagah is
  port (yqkicatnp : out integer; dnuhx : out std_logic_vector(4 downto 4); xgj : buffer integer);
end wquagah;

architecture edllgy of wquagah is
  signal gjrmwfztk : real;
  signal hnrykkk : time;
  signal bdsmgqjt : time;
  signal kgvdrx : time;
begin
  dckqlrftfw : entity work.tkqu
    port map (zzjblvj => kgvdrx, jjnqlbx => bdsmgqjt, bzax => hnrykkk, jnatviju => gjrmwfztk);
  
  -- Single-driven assignments
  xgj <= 0_1;
  yqkicatnp <= 2;
  
  -- Multi-driven assignments
  dnuhx <= (others => '1');
  dnuhx <= "-";
end edllgy;



-- Seed after: 5339161853619362471,11309814752796497745
