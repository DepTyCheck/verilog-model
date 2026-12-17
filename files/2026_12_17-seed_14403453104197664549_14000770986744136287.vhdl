-- Seed: 14403453104197664549,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity dmc is
  port (ahxd : buffer std_logic; wgfr : linkage std_logic);
end dmc;

architecture jh of dmc is
  
begin
  -- Multi-driven assignments
  ahxd <= 'X';
  ahxd <= '-';
  ahxd <= '1';
  ahxd <= 'H';
end jh;

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (dq : in std_logic);
end c;

architecture ovahnx of c is
  
begin
  
end ovahnx;

entity pmmlvut is
  port (zjv : inout boolean; doxssw : in real_vector(3 to 3); njclbbbiu : linkage time; hqabz : out boolean_vector(4 to 3));
end pmmlvut;

library ieee;
use ieee.std_logic_1164.all;

architecture jn of pmmlvut is
  signal dzhcf : std_logic;
begin
  vyalx : entity work.dmc
    port map (ahxd => dzhcf, wgfr => dzhcf);
  
  -- Single-driven assignments
  hqabz <= (others => TRUE);
  zjv <= TRUE;
  
  -- Multi-driven assignments
  dzhcf <= '0';
  dzhcf <= dzhcf;
  dzhcf <= dzhcf;
  dzhcf <= dzhcf;
end jn;

library ieee;
use ieee.std_logic_1164.all;

entity jkrsqt is
  port (heqsyl : out std_logic; vxjd : out std_logic_vector(1 to 0); tumjct : buffer integer_vector(1 to 2));
end jkrsqt;

library ieee;
use ieee.std_logic_1164.all;

architecture ci of jkrsqt is
  signal lzj : std_logic;
  signal xz : std_logic;
begin
  elkrwygwcj : entity work.c
    port map (dq => heqsyl);
  jjk : entity work.dmc
    port map (ahxd => xz, wgfr => lzj);
  odfbghslyo : entity work.dmc
    port map (ahxd => heqsyl, wgfr => heqsyl);
  
  -- Single-driven assignments
  tumjct <= (16#2_C_F_7_9#, 8#3_7_4#);
  
  -- Multi-driven assignments
  lzj <= heqsyl;
  lzj <= 'Z';
  heqsyl <= heqsyl;
end ci;



-- Seed after: 9307714236075945368,14000770986744136287
