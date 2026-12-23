-- Seed: 12897019498252356346,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity izcicoddy is
  port (ezmu : inout integer_vector(4 to 4); a : out std_logic; byxgdjuxu : in time_vector(0 downto 3); xrrp : buffer std_logic_vector(4 downto 2));
end izcicoddy;

architecture g of izcicoddy is
  
begin
  -- Single-driven assignments
  ezmu <= (others => 3_2_3_0_3);
  
  -- Multi-driven assignments
  xrrp <= "ULL";
  xrrp <= "XUX";
  xrrp <= xrrp;
end g;

library ieee;
use ieee.std_logic_1164.all;

entity aqlp is
  port (nu : out severity_level; mn : in std_logic_vector(0 to 2));
end aqlp;

library ieee;
use ieee.std_logic_1164.all;

architecture qpluomrcv of aqlp is
  signal hxilsvf : std_logic_vector(4 downto 2);
  signal gvkkndormj : time_vector(0 downto 3);
  signal tbeoospbkh : std_logic;
  signal hdbfyokg : integer_vector(4 to 4);
  signal a : std_logic_vector(4 downto 2);
  signal zlgiemtw : time_vector(0 downto 3);
  signal ltemfy : std_logic;
  signal qxwevalttx : integer_vector(4 to 4);
  signal b : time_vector(0 downto 3);
  signal tqwbmsdkca : integer_vector(4 to 4);
  signal wvkzebj : std_logic_vector(4 downto 2);
  signal bb : time_vector(0 downto 3);
  signal yltkbrem : std_logic;
  signal u : integer_vector(4 to 4);
begin
  sc : entity work.izcicoddy
    port map (ezmu => u, a => yltkbrem, byxgdjuxu => bb, xrrp => wvkzebj);
  s : entity work.izcicoddy
    port map (ezmu => tqwbmsdkca, a => yltkbrem, byxgdjuxu => b, xrrp => wvkzebj);
  achy : entity work.izcicoddy
    port map (ezmu => qxwevalttx, a => ltemfy, byxgdjuxu => zlgiemtw, xrrp => a);
  lgutcpval : entity work.izcicoddy
    port map (ezmu => hdbfyokg, a => tbeoospbkh, byxgdjuxu => gvkkndormj, xrrp => hxilsvf);
  
  -- Multi-driven assignments
  ltemfy <= 'X';
  a <= wvkzebj;
end qpluomrcv;



-- Seed after: 17126076231337054525,4264563900916752515
