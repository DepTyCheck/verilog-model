-- Seed: 8974446627568513997,15087613411792430773

entity bbrijukvpa is
  port (paxffn : linkage real_vector(0 downto 4); bi : in real; nbkz : buffer bit_vector(2 to 1));
end bbrijukvpa;

architecture amibxkv of bbrijukvpa is
  
begin
  -- Single-driven assignments
  nbkz <= (others => '0');
end amibxkv;

entity fpcvlpv is
  port (njzfwnzco : out real_vector(4 to 3); ky : buffer real; xxxkmfks : buffer integer; ljcblylqlf : in time);
end fpcvlpv;

architecture qzemw of fpcvlpv is
  signal c : bit_vector(2 to 1);
  signal scvo : bit_vector(2 to 1);
  signal bkhp : real_vector(0 downto 4);
  signal srlbtxlc : bit_vector(2 to 1);
  signal nswjdss : real_vector(0 downto 4);
begin
  zqryebxgc : entity work.bbrijukvpa
    port map (paxffn => nswjdss, bi => ky, nbkz => srlbtxlc);
  vixbdosj : entity work.bbrijukvpa
    port map (paxffn => bkhp, bi => ky, nbkz => scvo);
  cqa : entity work.bbrijukvpa
    port map (paxffn => njzfwnzco, bi => ky, nbkz => c);
  
  -- Single-driven assignments
  ky <= 3_1.444;
  xxxkmfks <= xxxkmfks;
end qzemw;

library ieee;
use ieee.std_logic_1164.all;

entity hnkjvfgqcc is
  port (shdsqaup : in time; zn : out time; qgs : linkage std_logic_vector(1 downto 2));
end hnkjvfgqcc;

architecture e of hnkjvfgqcc is
  signal qmqjf : bit_vector(2 to 1);
  signal lroouwbscu : real;
  signal wlrojyx : real_vector(0 downto 4);
  signal kbljjp : bit_vector(2 to 1);
  signal d : real;
  signal rx : real_vector(0 downto 4);
  signal goyftdfxyi : bit_vector(2 to 1);
  signal v : real;
  signal cqszqvkmtc : real_vector(0 downto 4);
  signal lbhj : bit_vector(2 to 1);
  signal xyzwubpro : real;
  signal arny : real_vector(0 downto 4);
begin
  rb : entity work.bbrijukvpa
    port map (paxffn => arny, bi => xyzwubpro, nbkz => lbhj);
  rbsfrsold : entity work.bbrijukvpa
    port map (paxffn => cqszqvkmtc, bi => v, nbkz => goyftdfxyi);
  yazvwzi : entity work.bbrijukvpa
    port map (paxffn => rx, bi => d, nbkz => kbljjp);
  hgicsrxx : entity work.bbrijukvpa
    port map (paxffn => wlrojyx, bi => lroouwbscu, nbkz => qmqjf);
  
  -- Single-driven assignments
  lroouwbscu <= xyzwubpro;
  zn <= 16#4_B_F_4_6# us;
  xyzwubpro <= xyzwubpro;
  d <= 16#A_7_1_1_C.2F25#;
end e;



-- Seed after: 10215172424350468835,15087613411792430773
