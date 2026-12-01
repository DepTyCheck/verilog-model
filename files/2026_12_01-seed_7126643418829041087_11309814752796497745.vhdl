-- Seed: 7126643418829041087,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity elpv is
  port (fvaepcei : linkage integer; rnmwto : buffer time; yxvko : buffer std_logic_vector(2 to 0); vqc : inout bit);
end elpv;

architecture ylqw of elpv is
  
begin
  -- Single-driven assignments
  vqc <= vqc;
  rnmwto <= 2 min;
  
  -- Multi-driven assignments
  yxvko <= yxvko;
  yxvko <= yxvko;
end ylqw;

library ieee;
use ieee.std_logic_1164.all;

entity mcskbxf is
  port (s : inout bit; v : buffer time; ux : out std_logic_vector(3 downto 0); qvgcgi : linkage real);
end mcskbxf;

library ieee;
use ieee.std_logic_1164.all;

architecture qazbi of mcskbxf is
  signal h : bit;
  signal tfn : time;
  signal zkurqosgq : integer;
  signal xjhs : std_logic_vector(2 to 0);
  signal iwjcpzswh : time;
  signal mirn : integer;
begin
  xyyii : entity work.elpv
    port map (fvaepcei => mirn, rnmwto => iwjcpzswh, yxvko => xjhs, vqc => s);
  wtjtfcagpy : entity work.elpv
    port map (fvaepcei => zkurqosgq, rnmwto => tfn, yxvko => xjhs, vqc => h);
  
  -- Single-driven assignments
  v <= 2 sec;
  
  -- Multi-driven assignments
  ux <= ('X', 'U', '1', 'Z');
  ux <= ('Z', 'X', 'Z', '0');
end qazbi;



-- Seed after: 13514701150699190741,11309814752796497745
