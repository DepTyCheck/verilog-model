-- Seed: 4792055294146503062,2259663154338362583

entity yccjdrtg is
  port (yjfrs : linkage bit_vector(4 downto 3); wsqzhypk : linkage severity_level);
end yccjdrtg;

architecture faoxaaojj of yccjdrtg is
  
begin
  
end faoxaaojj;

library ieee;
use ieee.std_logic_1164.all;

entity vhurym is
  port (fdviuc : in std_logic_vector(4 to 0); tciiljied : inout integer; i : in real);
end vhurym;

architecture pyytvh of vhurym is
  
begin
  -- Single-driven assignments
  tciiljied <= 0_0_2_1_3;
end pyytvh;

entity mkzy is
  port (zgtou : out integer_vector(2 downto 3); lqp : in boolean_vector(1 downto 3));
end mkzy;

architecture tusj of mkzy is
  
begin
  -- Single-driven assignments
  zgtou <= (others => 0);
end tusj;

library ieee;
use ieee.std_logic_1164.all;

entity qgfnsarqd is
  port (zmnolmxkcx : linkage severity_level; cnbsr : in std_logic; pumqoson : buffer character; fwpbmloh : out boolean);
end qgfnsarqd;

architecture psjns of qgfnsarqd is
  signal wywxdy : bit_vector(4 downto 3);
  signal gtw : integer_vector(2 downto 3);
  signal snovhw : boolean_vector(1 downto 3);
  signal huwnc : integer_vector(2 downto 3);
begin
  offknttua : entity work.mkzy
    port map (zgtou => huwnc, lqp => snovhw);
  l : entity work.mkzy
    port map (zgtou => gtw, lqp => snovhw);
  ltouug : entity work.yccjdrtg
    port map (yjfrs => wywxdy, wsqzhypk => zmnolmxkcx);
  
  -- Single-driven assignments
  pumqoson <= 'd';
  snovhw <= snovhw;
  fwpbmloh <= FALSE;
end psjns;



-- Seed after: 6046130741202533707,2259663154338362583
