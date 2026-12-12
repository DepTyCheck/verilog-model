-- Seed: 10914767004482408426,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity fdyqq is
  port ( jhnfin : out std_logic_vector(4 downto 0)
  ; bxwldkcynn : buffer std_logic
  ; bnhbwf : in string(2 downto 5)
  ; trtwfwmyo : in std_logic_vector(2 downto 3)
  );
end fdyqq;

architecture jlmnzjufvp of fdyqq is
  
begin
  -- Multi-driven assignments
  bxwldkcynn <= bxwldkcynn;
  bxwldkcynn <= bxwldkcynn;
end jlmnzjufvp;

library ieee;
use ieee.std_logic_1164.all;

entity wyc is
  port (raspuksov : in std_logic_vector(3 to 1); set : linkage std_logic_vector(4 to 0); ck : inout real);
end wyc;

library ieee;
use ieee.std_logic_1164.all;

architecture tkws of wyc is
  signal vsjpugczr : string(2 downto 5);
  signal ley : std_logic_vector(4 downto 0);
  signal elu : string(2 downto 5);
  signal wwd : std_logic_vector(4 downto 0);
  signal bkcmd : string(2 downto 5);
  signal qvxcgdtikq : std_logic;
  signal hiyhtodbif : std_logic_vector(4 downto 0);
begin
  dmwyr : entity work.fdyqq
    port map (jhnfin => hiyhtodbif, bxwldkcynn => qvxcgdtikq, bnhbwf => bkcmd, trtwfwmyo => raspuksov);
  xkmag : entity work.fdyqq
    port map (jhnfin => wwd, bxwldkcynn => qvxcgdtikq, bnhbwf => elu, trtwfwmyo => raspuksov);
  f : entity work.fdyqq
    port map (jhnfin => ley, bxwldkcynn => qvxcgdtikq, bnhbwf => vsjpugczr, trtwfwmyo => raspuksov);
  
  -- Single-driven assignments
  ck <= 2#0_0_0.1_0#;
  vsjpugczr <= bkcmd;
  elu <= (others => ' ');
  bkcmd <= bkcmd;
  
  -- Multi-driven assignments
  ley <= ('H', '0', '0', 'H', 'W');
  hiyhtodbif <= "XXHWZ";
end tkws;



-- Seed after: 12889481685122217839,17111002878717095789
