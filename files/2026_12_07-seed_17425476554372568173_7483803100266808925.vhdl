-- Seed: 17425476554372568173,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity zwwholvus is
  port (gg : in std_logic_vector(3 downto 1); hrk : inout std_logic_vector(1 to 2); antpfhsmts : out real; oropatxjp : out std_logic);
end zwwholvus;

architecture oezwetyynn of zwwholvus is
  
begin
  -- Multi-driven assignments
  oropatxjp <= oropatxjp;
  oropatxjp <= 'U';
end oezwetyynn;

library ieee;
use ieee.std_logic_1164.all;

entity refiik is
  port (rdmxx : inout std_logic_vector(3 downto 4); dxw : inout boolean; iryuuq : out real; afcpwzhbrk : inout time);
end refiik;

library ieee;
use ieee.std_logic_1164.all;

architecture rzw of refiik is
  signal fn : real;
  signal nvczj : std_logic_vector(1 to 2);
  signal mjbcyecz : std_logic_vector(3 downto 1);
  signal o : real;
  signal uvdmyt : std_logic_vector(3 downto 1);
  signal tqxfl : std_logic;
  signal v : real;
  signal tyf : std_logic_vector(1 to 2);
  signal befbfgqf : std_logic_vector(3 downto 1);
begin
  yvgnq : entity work.zwwholvus
    port map (gg => befbfgqf, hrk => tyf, antpfhsmts => v, oropatxjp => tqxfl);
  hvehk : entity work.zwwholvus
    port map (gg => uvdmyt, hrk => tyf, antpfhsmts => o, oropatxjp => tqxfl);
  gpkbt : entity work.zwwholvus
    port map (gg => mjbcyecz, hrk => nvczj, antpfhsmts => fn, oropatxjp => tqxfl);
  m : entity work.zwwholvus
    port map (gg => mjbcyecz, hrk => tyf, antpfhsmts => iryuuq, oropatxjp => tqxfl);
  
  -- Single-driven assignments
  afcpwzhbrk <= 2 fs;
  dxw <= dxw;
end rzw;



-- Seed after: 12053032478745604379,7483803100266808925
