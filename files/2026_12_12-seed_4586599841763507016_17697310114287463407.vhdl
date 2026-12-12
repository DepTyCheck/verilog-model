-- Seed: 4586599841763507016,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity vurpaln is
  port (lhvejio : inout boolean_vector(0 to 4); cosiiejesc : in time; ntyfhwhys : in std_logic);
end vurpaln;

architecture igaqlfg of vurpaln is
  
begin
  -- Single-driven assignments
  lhvejio <= (FALSE, TRUE, FALSE, FALSE, FALSE);
end igaqlfg;

library ieee;
use ieee.std_logic_1164.all;

entity sbujjh is
  port (gslfcxqhrx : out integer; jbty : linkage std_logic_vector(3 to 2); vqclx : in boolean_vector(2 downto 2));
end sbujjh;

architecture mdi of sbujjh is
  
begin
  -- Single-driven assignments
  gslfcxqhrx <= gslfcxqhrx;
end mdi;

entity fbpbke is
  port (tgutpuy : out character);
end fbpbke;

library ieee;
use ieee.std_logic_1164.all;

architecture fkxc of fbpbke is
  signal cqrzs : boolean_vector(2 downto 2);
  signal yodsy : std_logic_vector(3 to 2);
  signal amoaux : integer;
  signal lncewju : std_logic;
  signal owyy : time;
  signal ynno : boolean_vector(0 to 4);
  signal fiab : std_logic;
  signal iscckcfas : boolean_vector(0 to 4);
  signal je : std_logic;
  signal kufayjhgp : time;
  signal dchhz : boolean_vector(0 to 4);
begin
  zyma : entity work.vurpaln
    port map (lhvejio => dchhz, cosiiejesc => kufayjhgp, ntyfhwhys => je);
  lfs : entity work.vurpaln
    port map (lhvejio => iscckcfas, cosiiejesc => kufayjhgp, ntyfhwhys => fiab);
  zjtwserc : entity work.vurpaln
    port map (lhvejio => ynno, cosiiejesc => owyy, ntyfhwhys => lncewju);
  hphvhas : entity work.sbujjh
    port map (gslfcxqhrx => amoaux, jbty => yodsy, vqclx => cqrzs);
end fkxc;

library ieee;
use ieee.std_logic_1164.all;

entity cdj is
  port (rsj : buffer std_logic; xooa : linkage time; zlzq : in std_logic);
end cdj;

library ieee;
use ieee.std_logic_1164.all;

architecture qkf of cdj is
  signal jsogztoi : std_logic;
  signal ciu : time;
  signal gxcsfakn : boolean_vector(0 to 4);
begin
  ftievxkv : entity work.vurpaln
    port map (lhvejio => gxcsfakn, cosiiejesc => ciu, ntyfhwhys => jsogztoi);
  
  -- Single-driven assignments
  ciu <= ciu;
  
  -- Multi-driven assignments
  jsogztoi <= 'X';
  jsogztoi <= zlzq;
  rsj <= 'H';
  rsj <= '-';
end qkf;



-- Seed after: 8438515792032965744,17697310114287463407
