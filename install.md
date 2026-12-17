# Notice d’Installation de Cartino2D
*26 Novembre 2026*
**Compatibilité** : Windows uniquement
**Langue** : Français

---

### 1. Prérequis
Avant de commencer, assurez-vous :
- D’avoir les **droits d’administration** sur votre machine.
- D’utiliser un **système d’exploitation Windows**.
- De prendre en main **Telemac 2D** avant de vous lancer dans Cartino2D ([http://www.opentelemac.org/](http://www.opentelemac.org/)).
- *(Recommandé sous Windows)* Activer les chemins longs si nécessaire :
  ```cmd
  reg add "HKLM\SYSTEM\CurrentControlSet\Control\FileSystem" /v LongPathsEnabled /t REG_DWORD /d 1 /f
  ```

> **Note :** **GMSH**, **Python** (fourni par TELEMAC) et les scripts de manipulation de maillage/Serafin (`C2D/scripts_py/`) sont désormais **directement intégrés** à Cartino2D. Vous n'avez plus besoin d'installer ni `GMSH`, ni `Python`, ni `pputils` séparément.

---

### 2. Installation de QGIS
- Téléchargez et installez **QGIS** depuis : [https://qgis.org/](https://qgis.org/)
  **Chemin d’installation recommandé** : `C:\QGIS`
- **Attention** : Si le fichier `grassxxx.bat` appelé dans Cartino2D ne fonctionne pas correctement, installez **GRASS GIS** depuis : [https://grass.osgeo.org/](https://grass.osgeo.org/).
- Il peut être utile d'installer [ffmpeg](https://www.ffmpeg.org/) par l'intermédiaire du plugin [crayfish](https://plugins.qgis.org/plugins/crayfish/) (production de vidéo)

---

### 3. Installation de R et RStudio
- Téléchargez et installez **R** (dernière version) depuis : [https://cran.r-project.org/bin/windows/base/](https://cran.r-project.org/bin/windows/base/)
  **Chemin d’installation** : `C:\R\R-x.x.x`
- Téléchargez et installez **RStudio** depuis : [https://posit.co/download/rstudio-desktop/](https://posit.co/download/rstudio-desktop/)
  **Chemin d’installation** : `C:\RStudio`
- Installez **Rtools** depuis : [https://cran.r-project.org/bin/windows/Rtools/](https://cran.r-project.org/bin/windows/Rtools/). Attention, à chaque mise à jour de **R**, vous devrez mettre à jour **Rtools**
- Copiez les sources de ce dépôt GitHub dans un dossier **Cerema** (contenant les codes R) dans `C:\R\R-x.x.x`, puis :
  - Extrayez son contenu.
  - Renommez le dossier extrait en **Cerema**.
 Quelques astuces RStudio :
	- si vous voulez arrêter votre calcul : `Ctrl-C`
	- si vous voulez savoir où une variable est utilisée dans des fichiers : `Ctrl-Shift-F`

---

### 4. Installation de TauDEM
- Téléchargez **TauDEM** (version complète) depuis : [https://github.com/dtarb/TauDEM/releases/download/v5.3.7/TauDEM537_setup.exe](https://github.com/dtarb/TauDEM/releases/download/v5.3.7/TauDEM537_setup.exe)
- Installez-le dans le répertoire suivant :
  **Chemin d’installation** : `C:\TauDEM`
- Lors de l’installation, choisissez l’option :
  **Type de configuration** : *Typical*
- L’**antivirus bloque l’exécutable TauDEM** de manière fréquente sous Windows. Sur les essais Cerema, `TauDEM537_setup.exe` fonctionne, `TauDEM540_setup_x64.exe` est bloqué.

---

### 5. Téléchargement de pscp.exe (facultatif)
- Téléchargez **pscp.exe** depuis : [https://the.earth.li/~sgtatham/putty/latest/w64/pscp.exe](https://the.earth.li/~sgtatham/putty/latest/w64/pscp.exe)
- Copiez le fichier dans :
  **Chemin de destination** : `C:\Cartino2D`
  *(Ne lancez pas l’exécutable.)*

---

### 6. Installation de Telemac (v8p4 ou v9.1)
- Téléchargez **Telemac v8p4r0** depuis : [https://open-simulation-center.org/downloads/opentelemac/openTELEMAC/v8p4](https://open-simulation-center.org/downloads/opentelemac/openTELEMAC/v8p4) (ou openTELEMAC v9.1).
- Installez-le, par exemple, dans le répertoire : `C:\TELEMAC\V8P4` (ou `C:\openTELEMAC\9.1.0`).
- Le **Python embarqué de TELEMAC** (`numpy`, `scipy`, `matplotlib`, `data_manip`) est utilisé automatiquement par Cartino2D.
- Mettez à jour **MPI** en téléchargeant et en exécutant `msmpisetup.exe` depuis : [https://www.microsoft.com/en-us/download/details.aspx?id=105289](https://www.microsoft.com/en-us/download/details.aspx?id=105289)
  *(Cochez `msmpisetup.exe`)*
- Testez si Telemac fonctionne en exécutant un exemple comme `t2d_pluie.cas`.
  **Conseil** : Prenez en main Telemac avant de vous lancer dans Cartino2D.

---

### 7. Vérification finale
- **Redémarrez votre machine** pour appliquer toutes les modifications.
- Vérifiez que tous les logiciels sont accessibles depuis leurs chemins respectifs.

---

### 8. Création du répertoire Cartino2D
- Créez un dossier vide nommé **Cartino2D** à la racine du disque `C:` où seront effectués vos traitements.
  **Chemin recommandé** : `C:\Cartino2D`

---

### 9. Lancement de Cartino2D
- Allez dans `C:\R\R-x.x.x\Cerema` et lancez **C2D_Run**.
- **RStudio** s’ouvrira automatiquement.
- Dans l’interface, installez les librairies demandées.
- Cliquez sur **Source** pour commencer à utiliser Cartino2D de manière autonome.
- Des exemples sont fournis en cliquant sur l'étape 0 de C2D.
- Les fichiers utilisateurs sont à modifier manuellement dans le dossier `C2D_ParamUser/` :
	- `C2D_CodeCalcuDistant.R`
	- `C2D_LienOutilsPC.R` (GMSH pointe déjà par défaut vers le binaire intégré dans `C2D/_Cartino2D_PreRequis/gmsh`)
	- `C2D_00_Secteur_xxx.R` - seul le `xxx` peut être modifié, plusieurs fichiers peuvent co-exister
	- `C2D_ParamUtilisateur_xxx.R` - seul le `xxx` peut être modifié, plusieurs fichiers peuvent co-exister

---

**Remarque** :
Les utilisateurs sont invités à suivre ces instructions avec attention pour une installation réussie. **Aucune hotline n’est fournie.**
Les auteurs ne s’engagent pas à prendre en compte les demandes externes et ne sont pas responsables des données produites par les utilisateurs.

Bonne utilisation !
