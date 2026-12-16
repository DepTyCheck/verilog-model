-- Seed: 12173638972256872482,10850445930471280403

entity lpbywqtvir is
  port (hvyjan : inout character; lkwybzg : linkage real_vector(3 downto 3); lv : in integer);
end lpbywqtvir;

architecture jlcyljcay of lpbywqtvir is
  
begin
  -- Single-driven assignments
  hvyjan <= 'p';
end jlcyljcay;

entity mjgntmnx is
  port (owsnrvcms : buffer integer; abeze : linkage boolean_vector(3 to 1); bvefw : linkage real);
end mjgntmnx;

architecture kezqxiti of mjgntmnx is
  
begin
  -- Single-driven assignments
  owsnrvcms <= 1;
end kezqxiti;

library ieee;
use ieee.std_logic_1164.all;

entity zhg is
  port (vlyahbvh : out std_logic_vector(2 downto 2); ixsqkjt : out std_logic_vector(4 downto 4); tkhsyr : inout real);
end zhg;

architecture wzqvyfeyst of zhg is
  signal nf : boolean_vector(3 to 1);
  signal lb : integer;
  signal fbclqxnw : integer;
  signal fayeqvv : real_vector(3 downto 3);
  signal xfb : character;
  signal bcunw : real;
  signal nzguh : boolean_vector(3 to 1);
  signal zigjnw : integer;
begin
  phg : entity work.mjgntmnx
    port map (owsnrvcms => zigjnw, abeze => nzguh, bvefw => bcunw);
  dlamrio : entity work.lpbywqtvir
    port map (hvyjan => xfb, lkwybzg => fayeqvv, lv => fbclqxnw);
  eczjmo : entity work.mjgntmnx
    port map (owsnrvcms => lb, abeze => nf, bvefw => tkhsyr);
  
  -- Single-driven assignments
  fbclqxnw <= 8#10#;
  
  -- Multi-driven assignments
  ixsqkjt <= "W";
  ixsqkjt <= "0";
end wzqvyfeyst;

entity hwrejns is
  port (d : buffer time);
end hwrejns;

library ieee;
use ieee.std_logic_1164.all;

architecture eqeb of hwrejns is
  signal olcnxuwdh : real;
  signal dsqnqt : std_logic_vector(4 downto 4);
  signal wpdmwgxw : integer;
  signal cexy : real_vector(3 downto 3);
  signal wfkcrcidqk : character;
  signal trsmmrjfyo : integer;
  signal g : real_vector(3 downto 3);
  signal jqzvb : character;
begin
  mqtm : entity work.lpbywqtvir
    port map (hvyjan => jqzvb, lkwybzg => g, lv => trsmmrjfyo);
  qzovhiw : entity work.lpbywqtvir
    port map (hvyjan => wfkcrcidqk, lkwybzg => cexy, lv => wpdmwgxw);
  urxxjrkmd : entity work.zhg
    port map (vlyahbvh => dsqnqt, ixsqkjt => dsqnqt, tkhsyr => olcnxuwdh);
  
  -- Single-driven assignments
  wpdmwgxw <= trsmmrjfyo;
end eqeb;



-- Seed after: 16016719414146485809,10850445930471280403
