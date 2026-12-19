-- Seed: 14998956176146360405,1238525327552258959

entity pxdzri is
  port (v : buffer integer; x : out real);
end pxdzri;

architecture eih of pxdzri is
  
begin
  -- Single-driven assignments
  x <= 2#1_1_0_0.00101#;
end eih;

entity ic is
  port (rfdk : out integer);
end ic;

architecture s of ic is
  signal pd : real;
  signal v : real;
  signal qhijn : integer;
  signal ijdwnkz : real;
  signal ztbpqcwyvo : integer;
begin
  lliadpbeg : entity work.pxdzri
    port map (v => ztbpqcwyvo, x => ijdwnkz);
  fmzfhp : entity work.pxdzri
    port map (v => qhijn, x => v);
  ykfbczbk : entity work.pxdzri
    port map (v => rfdk, x => pd);
end s;

library ieee;
use ieee.std_logic_1164.all;

entity qisi is
  port (laetwprr : inout boolean_vector(2 to 0); foef : out bit_vector(0 downto 4); mjgaya : linkage std_logic);
end qisi;

architecture jdpipgfe of qisi is
  signal xodcsmmx : real;
  signal hgjzt : integer;
begin
  k : entity work.pxdzri
    port map (v => hgjzt, x => xodcsmmx);
  
  -- Single-driven assignments
  foef <= foef;
end jdpipgfe;

entity fbomjkqy is
  port (nxjywke : linkage real; p : out time_vector(4 downto 0); owjpg : linkage time; wbbx : linkage time_vector(3 downto 1));
end fbomjkqy;

architecture sfchd of fbomjkqy is
  signal cgewymh : integer;
begin
  eoktqp : entity work.ic
    port map (rfdk => cgewymh);
  
  -- Single-driven assignments
  p <= (1 hr, 2#1_1# ps, 16#50D.1# us, 413.3_0_0_1 fs, 04424.3_4_4_4_1 us);
end sfchd;



-- Seed after: 16410392392175913552,1238525327552258959
