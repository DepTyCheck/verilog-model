-- Seed: 16506243373501014837,5375405236294463907

entity dbisummdl is
  port (ntrd : in integer);
end dbisummdl;

architecture xcnipyd of dbisummdl is
  
begin
  
end xcnipyd;

library ieee;
use ieee.std_logic_1164.all;

entity fe is
  port (sze : buffer time_vector(1 downto 0); hmxerf : out std_logic);
end fe;

architecture s of fe is
  signal blzax : integer;
  signal swq : integer;
  signal btfbqyfnni : integer;
begin
  byfrnxc : entity work.dbisummdl
    port map (ntrd => btfbqyfnni);
  vxivj : entity work.dbisummdl
    port map (ntrd => swq);
  cmvpughgb : entity work.dbisummdl
    port map (ntrd => blzax);
  
  -- Single-driven assignments
  btfbqyfnni <= 8#3_6_2_5#;
  swq <= 2#1#;
  sze <= (3_0_1_2 ms, 16#6_8_B_E.1_3# ms);
  
  -- Multi-driven assignments
  hmxerf <= 'H';
end s;

entity qmyiln is
  port (jib : out character; kvvjy : in real);
end qmyiln;

library ieee;
use ieee.std_logic_1164.all;

architecture oroktvolta of qmyiln is
  signal vwec : std_logic;
  signal tpp : time_vector(1 downto 0);
begin
  mdhhljr : entity work.fe
    port map (sze => tpp, hmxerf => vwec);
  
  -- Single-driven assignments
  jib <= jib;
  
  -- Multi-driven assignments
  vwec <= 'X';
end oroktvolta;

library ieee;
use ieee.std_logic_1164.all;

entity zumvta is
  port (ibvznr : linkage character; hsuoxqe : linkage real; hcjcmmv : linkage std_logic_vector(1 to 1));
end zumvta;

library ieee;
use ieee.std_logic_1164.all;

architecture uyouphfnia of zumvta is
  signal ndty : character;
  signal j : std_logic;
  signal qw : time_vector(1 downto 0);
  signal g : real;
  signal o : character;
begin
  bsyd : entity work.qmyiln
    port map (jib => o, kvvjy => g);
  hczjfcnyae : entity work.fe
    port map (sze => qw, hmxerf => j);
  yuhiemqog : entity work.qmyiln
    port map (jib => ndty, kvvjy => g);
  
  -- Single-driven assignments
  g <= 123.2_1;
  
  -- Multi-driven assignments
  j <= '1';
  j <= j;
  j <= '0';
end uyouphfnia;



-- Seed after: 6377465027860709484,5375405236294463907
