---------------------------------------------------------------------------
-- NOM DU CSU (corps)               : tp7-printer.adb
-- AUTEUR DU CSU                    : Pascal Pignard
-- VERSION DU CSU                   : 20.0
-- DATE DE LA DERNIERE MISE A JOUR  : Décembre 2026
-- ROLE DU CSU                      : Unité d'émulation Turbo Pascal 7.0.
--
--
-- FONCTIONS EXPORTEES DU CSU       :
--
-- FONCTIONS LOCALES DU CSU         :
--
--
-- NOTES                            : Ada 2005, GNOGA 2.2
--
-- COPYRIGHT                        : (c) Pascal Pignard 2002-2026
-- LICENCE                          : CeCILL V2 (http://www.cecill.info)
-- CONTACT                          : https://blady.genesix.org
-------------------------------------------------------------------------------

with UXStrings.Text_IO;

package body TP7.Printer is
begin
   Lst.Device := File_System;
   UXStrings.Text_IO.Create (Lst.File, UXStrings.Text_IO.Out_File, "LPT1.txt");
end TP7.Printer;
