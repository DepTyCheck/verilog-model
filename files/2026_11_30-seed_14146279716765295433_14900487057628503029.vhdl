-- Seed: 14146279716765295433,14900487057628503029

entity ji is
  port (gepav : inout time_vector(0 downto 0); d : in integer; dvakyppo : in character);
end ji;

architecture p of ji is
  
begin
  -- Single-driven assignments
  gepav <= (others => 16#8_A_6_0_3# fs);
end p;

library ieee;
use ieee.std_logic_1164.all;

entity urdwhug is
  port (n : in std_logic; ju : in integer);
end urdwhug;

architecture ajlrbuklr of urdwhug is
  signal wmrpss : character;
  signal lb : integer;
  signal fyxkxar : time_vector(0 downto 0);
  signal nzuip : integer;
  signal hhahsdyew : time_vector(0 downto 0);
  signal owxauxbb : time_vector(0 downto 0);
  signal oyauqvyfka : character;
  signal orchxzspbg : integer;
  signal nxmxe : time_vector(0 downto 0);
begin
  clpcx : entity work.ji
    port map (gepav => nxmxe, d => orchxzspbg, dvakyppo => oyauqvyfka);
  ht : entity work.ji
    port map (gepav => owxauxbb, d => ju, dvakyppo => oyauqvyfka);
  bd : entity work.ji
    port map (gepav => hhahsdyew, d => nzuip, dvakyppo => oyauqvyfka);
  rrvyq : entity work.ji
    port map (gepav => fyxkxar, d => lb, dvakyppo => wmrpss);
  
  -- Single-driven assignments
  orchxzspbg <= 2_0;
end ajlrbuklr;

library ieee;
use ieee.std_logic_1164.all;

entity kikyuzmxr is
  port (wtqjfzxk : inout string(1 downto 4); mffngaq : in bit; rk : in boolean_vector(0 to 2); ortqwt : out std_logic);
end kikyuzmxr;

architecture r of kikyuzmxr is
  
begin
  -- Single-driven assignments
  wtqjfzxk <= wtqjfzxk;
end r;

entity ejtvbvaeb is
  port (hbj : out boolean_vector(1 downto 3); exzc : buffer bit; bbu : out bit);
end ejtvbvaeb;

library ieee;
use ieee.std_logic_1164.all;

architecture fc of ejtvbvaeb is
  signal klez : std_logic;
  signal wjbshd : boolean_vector(0 to 2);
  signal gzk : string(1 downto 4);
begin
  gqmuoao : entity work.kikyuzmxr
    port map (wtqjfzxk => gzk, mffngaq => exzc, rk => wjbshd, ortqwt => klez);
  
  -- Single-driven assignments
  exzc <= '0';
  hbj <= (others => TRUE);
  bbu <= '0';
  
  -- Multi-driven assignments
  klez <= klez;
  klez <= klez;
end fc;



-- Seed after: 5507527982252106305,14900487057628503029
