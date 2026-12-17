-- Seed: 9804187414611369214,14000770986744136287

entity yxsmnu is
  port (kekeaxpgmn : in time; yyfwsnfnb : inout integer);
end yxsmnu;

architecture ftlnpjopb of yxsmnu is
  
begin
  
end ftlnpjopb;

entity jf is
  port (wpohcao : inout boolean_vector(1 downto 3); kxsks : in time; ebgrrzzp : out string(5 downto 4); ggccgzs : in bit_vector(2 to 4));
end jf;

architecture z of jf is
  signal d : integer;
  signal kqm : time;
  signal ude : integer;
begin
  yj : entity work.yxsmnu
    port map (kekeaxpgmn => kxsks, yyfwsnfnb => ude);
  uepypdoqc : entity work.yxsmnu
    port map (kekeaxpgmn => kqm, yyfwsnfnb => d);
  
  -- Single-driven assignments
  wpohcao <= wpohcao;
end z;

entity drsy is
  port (wvgxye : inout bit; vrjwnb : linkage boolean_vector(4 to 0); smih : inout severity_level; hdzeq : out real);
end drsy;

architecture gubsb of drsy is
  signal qubbewh : integer;
  signal qfdfzypt : bit_vector(2 to 4);
  signal lszirbc : string(5 downto 4);
  signal qr : time;
  signal yjt : boolean_vector(1 downto 3);
  signal jwjumxuhe : integer;
  signal gu : time;
begin
  dbciac : entity work.yxsmnu
    port map (kekeaxpgmn => gu, yyfwsnfnb => jwjumxuhe);
  nstxibj : entity work.jf
    port map (wpohcao => yjt, kxsks => qr, ebgrrzzp => lszirbc, ggccgzs => qfdfzypt);
  gemdqonr : entity work.yxsmnu
    port map (kekeaxpgmn => gu, yyfwsnfnb => qubbewh);
  
  -- Single-driven assignments
  hdzeq <= 2#1_0_1_1.0#;
  wvgxye <= '1';
  smih <= ERROR;
end gubsb;



-- Seed after: 18142354368252510422,14000770986744136287
