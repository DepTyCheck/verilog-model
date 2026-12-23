-- Seed: 10527691791245634905,4264563900916752515

entity gfbldlneun is
  port (lqhrrvkxqu : buffer real);
end gfbldlneun;

architecture qikww of gfbldlneun is
  
begin
  -- Single-driven assignments
  lqhrrvkxqu <= 2#1_1_0_1.1_0_1_0_0#;
end qikww;

entity brhkw is
  port (ytlh : out time; vbsxccmzh : inout bit_vector(0 to 1));
end brhkw;

architecture gpcapujv of brhkw is
  
begin
  -- Single-driven assignments
  vbsxccmzh <= ('0', '0');
  ytlh <= 2_3.0_2_2_4 ps;
end gpcapujv;

library ieee;
use ieee.std_logic_1164.all;

entity ojwujxwnh is
  port (ksoz : linkage integer; npwya : in std_logic_vector(1 downto 1));
end ojwujxwnh;

architecture btqconkx of ojwujxwnh is
  signal eyxf : real;
  signal iepwjsuj : real;
  signal f : bit_vector(0 to 1);
  signal vhaianhlf : time;
begin
  jnpq : entity work.brhkw
    port map (ytlh => vhaianhlf, vbsxccmzh => f);
  d : entity work.gfbldlneun
    port map (lqhrrvkxqu => iepwjsuj);
  kssxpuy : entity work.gfbldlneun
    port map (lqhrrvkxqu => eyxf);
end btqconkx;



-- Seed after: 11478731135325852247,4264563900916752515
