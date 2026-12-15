-- Seed: 7141800118631580967,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity xhvu is
  port (klcbl : buffer std_logic; knklz : inout std_logic_vector(1 downto 2));
end xhvu;

architecture rxwxdrqltj of xhvu is
  
begin
  -- Multi-driven assignments
  knklz <= knklz;
  klcbl <= 'L';
end rxwxdrqltj;

library ieee;
use ieee.std_logic_1164.all;

entity u is
  port (rrdf : in real; ewuierpk : buffer real; prjkpnkbo : buffer std_logic; kizko : inout time);
end u;

library ieee;
use ieee.std_logic_1164.all;

architecture bifklwipew of u is
  signal driadwq : std_logic;
  signal oivfuy : std_logic_vector(1 downto 2);
begin
  sorrzshwma : entity work.xhvu
    port map (klcbl => prjkpnkbo, knklz => oivfuy);
  ybijks : entity work.xhvu
    port map (klcbl => driadwq, knklz => oivfuy);
  tv : entity work.xhvu
    port map (klcbl => prjkpnkbo, knklz => oivfuy);
  
  -- Single-driven assignments
  ewuierpk <= 16#A_0_A.D_5#;
  kizko <= kizko;
end bifklwipew;

entity ncrgiu is
  port (valdedixd : in bit);
end ncrgiu;

architecture pw of ncrgiu is
  
begin
  
end pw;

entity whceyjmc is
  port (hl : in string(3 downto 5); qbu : buffer real_vector(1 to 1); rzrexdbj : buffer time; lhsv : out integer_vector(4 to 0));
end whceyjmc;

library ieee;
use ieee.std_logic_1164.all;

architecture aaacq of whceyjmc is
  signal jqixpcf : std_logic_vector(1 downto 2);
  signal htj : std_logic_vector(1 downto 2);
  signal hknawzdq : std_logic;
  signal jpgd : real;
begin
  lkpjgcaom : entity work.u
    port map (rrdf => jpgd, ewuierpk => jpgd, prjkpnkbo => hknawzdq, kizko => rzrexdbj);
  zbvxo : entity work.xhvu
    port map (klcbl => hknawzdq, knklz => htj);
  krt : entity work.xhvu
    port map (klcbl => hknawzdq, knklz => jqixpcf);
  fub : entity work.xhvu
    port map (klcbl => hknawzdq, knklz => htj);
  
  -- Single-driven assignments
  lhsv <= lhsv;
  qbu <= qbu;
  
  -- Multi-driven assignments
  hknawzdq <= hknawzdq;
  htj <= "";
  hknawzdq <= hknawzdq;
end aaacq;



-- Seed after: 3719454345182709038,5055548114047852695
