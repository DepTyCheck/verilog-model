-- Seed: 12706528175920751822,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity ubvpgpx is
  port (kq : inout std_logic_vector(0 to 4); dx : buffer boolean_vector(0 downto 2));
end ubvpgpx;

architecture sklu of ubvpgpx is
  
begin
  -- Single-driven assignments
  dx <= dx;
  
  -- Multi-driven assignments
  kq <= ('1', '1', '-', '0', '1');
  kq <= ('-', 'Z', 'U', 'L', 'X');
  kq <= ('-', '0', 'H', '-', 'L');
end sklu;

entity otqonkce is
  port (ikpmfgxfq : inout integer; qfthj : buffer time; efptnicq : in integer; qh : inout integer);
end otqonkce;

library ieee;
use ieee.std_logic_1164.all;

architecture qnxygjrn of otqonkce is
  signal tgvvtl : boolean_vector(0 downto 2);
  signal hoharurasn : std_logic_vector(0 to 4);
  signal t : boolean_vector(0 downto 2);
  signal bavggujjs : boolean_vector(0 downto 2);
  signal aqlxmexjcl : boolean_vector(0 downto 2);
  signal rh : std_logic_vector(0 to 4);
begin
  ebq : entity work.ubvpgpx
    port map (kq => rh, dx => aqlxmexjcl);
  ndromlgmls : entity work.ubvpgpx
    port map (kq => rh, dx => bavggujjs);
  opz : entity work.ubvpgpx
    port map (kq => rh, dx => t);
  x : entity work.ubvpgpx
    port map (kq => hoharurasn, dx => tgvvtl);
  
  -- Single-driven assignments
  qh <= ikpmfgxfq;
  ikpmfgxfq <= 212;
  qfthj <= 0200 us;
  
  -- Multi-driven assignments
  rh <= rh;
  rh <= rh;
  rh <= rh;
end qnxygjrn;

library ieee;
use ieee.std_logic_1164.all;

entity gcx is
  port (ibkrxpus : in std_logic_vector(0 downto 3); similmbpdt : out integer; ysj : linkage real; w : in std_logic_vector(0 downto 4));
end gcx;

library ieee;
use ieee.std_logic_1164.all;

architecture h of gcx is
  signal ggl : boolean_vector(0 downto 2);
  signal taagvmpq : std_logic_vector(0 to 4);
begin
  tufzp : entity work.ubvpgpx
    port map (kq => taagvmpq, dx => ggl);
  
  -- Single-driven assignments
  similmbpdt <= similmbpdt;
end h;



-- Seed after: 741566645696381968,15087613411792430773
