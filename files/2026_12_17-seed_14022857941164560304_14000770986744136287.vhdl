-- Seed: 14022857941164560304,14000770986744136287

entity dpil is
  port (hykg : in time; eqsiuzzqim : in boolean_vector(1 to 0); jpabpkfm : buffer bit; syhegbpix : out integer_vector(4 downto 1));
end dpil;

architecture gjjfxxs of dpil is
  
begin
  
end gjjfxxs;

entity lweojvxe is
  port (si : out bit);
end lweojvxe;

architecture bztbfalku of lweojvxe is
  signal zwdh : integer_vector(4 downto 1);
  signal oysoq : bit;
  signal jpgcw : integer_vector(4 downto 1);
  signal rcxhp : bit;
  signal ajsudtjh : integer_vector(4 downto 1);
  signal hzfjeknly : bit;
  signal svbgmhed : boolean_vector(1 to 0);
  signal ldss : time;
begin
  eeihocwgz : entity work.dpil
    port map (hykg => ldss, eqsiuzzqim => svbgmhed, jpabpkfm => hzfjeknly, syhegbpix => ajsudtjh);
  c : entity work.dpil
    port map (hykg => ldss, eqsiuzzqim => svbgmhed, jpabpkfm => rcxhp, syhegbpix => jpgcw);
  dyqmsejzih : entity work.dpil
    port map (hykg => ldss, eqsiuzzqim => svbgmhed, jpabpkfm => oysoq, syhegbpix => zwdh);
  
  -- Single-driven assignments
  si <= '0';
  svbgmhed <= svbgmhed;
  ldss <= 8#1_1_7_3_5# ns;
end bztbfalku;



-- Seed after: 15976505782966510451,14000770986744136287
